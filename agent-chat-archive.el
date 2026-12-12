;;; agent-chat-archive.el --- Local history for Agent Chat -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Save conversation events in immutable batches.  A handoff manifest names
;; the batches available at the time of the handoff and any earlier manifest.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defcustom agent-chat-record-history t
  "Whether to record new local Agent Chat sessions for handoff by default."
  :type 'boolean :group 'agent-chat)

(cl-defstruct (agent-chat-archive (:constructor agent-chat-archive--create))
  directory recording pending parent delivered replay gaps dirty error)

(defvar agent-chat-archive--image-directories (make-hash-table :test #'eq :weakness 'key)
  "Recorded image origins keyed by archive, including archives kept on reload.")

(defun agent-chat-archive-image-directories (archive)
  "Return the recorded image origins for ARCHIVE."
  (gethash archive agent-chat-archive--image-directories))

(defun agent-chat-archive--private-directory (directory)
  "Create DIRECTORY if necessary and require it to be private."
  (unless (file-exists-p directory)
    (let ((modes (default-file-modes)))
      (unwind-protect
          (progn (set-default-file-modes #o700)
                 (condition-case nil (make-directory directory)
                   (file-already-exists nil)))
        (set-default-file-modes modes))))
  (unless (and (not (file-symlink-p directory))
               (file-directory-p directory)
               (equal (file-attribute-user-id (file-attributes directory)) (user-uid))
               (zerop (logand #o077 (file-modes directory))))
    (signal 'file-error (list "Archive directory must be private" directory))))

(defun agent-chat-archive--write (file contents &optional replace coding)
  "Write CONTENTS atomically to FILE with optional REPLACE and CODING."
  (let ((temp (make-temp-file (expand-file-name ".write-" (file-name-directory file))))
        (coding-system-for-write (or coding 'utf-8-unix)))
    (unwind-protect
        (progn (write-region contents nil temp nil 'silent)
               (rename-file temp file replace))
      (when (file-exists-p temp) (delete-file temp)))))

(defun agent-chat-archive--read (file)
  "Read a JSON document from FILE inside an archive."
  (unless (and (file-regular-p file) (not (file-symlink-p file)))
    (signal 'file-error (list "Invalid archive file" file)))
  (with-temp-buffer
    (insert-file-contents file)
    (let ((value (json-parse-buffer :object-type 'alist :null-object nil)))
      (unless (and (listp value) (equal (alist-get 'version value) 1))
        (signal 'file-error (list "Unsupported archive document" file)))
      value)))

(defun agent-chat-archive--state-file (archive)
  "Return the persistent settings path for ARCHIVE."
  (expand-file-name "state.json" (agent-chat-archive-directory archive)))

(defun agent-chat-archive--ensure (archive)
  "Create ARCHIVE's workspace storage on first write."
  (let* ((directory (agent-chat-archive-directory archive))
         (root (file-name-directory (directory-file-name directory)))
         (ignore (expand-file-name ".gitignore" root)))
    (agent-chat-archive--private-directory (directory-file-name root))
    (unless (file-exists-p ignore)
      (condition-case nil (agent-chat-archive--write ignore "*\n")
        (file-already-exists nil)))
    (agent-chat-archive--private-directory (directory-file-name directory))))

(defun agent-chat-archive--save (archive)
  "Commit ARCHIVE's settings and parent reference."
  (agent-chat-archive--ensure archive)
  (agent-chat-archive--write
   (agent-chat-archive--state-file archive)
   (json-serialize
    `((version . 1)
      (recording . ,(if (agent-chat-archive-recording archive) t :false))
      (parent . ,(or (agent-chat-archive-parent archive) :null))
      (delivered . ,(if (agent-chat-archive-delivered archive) t :false))
      (imageDirectories . ,(vconcat
                             (mapcar (lambda (entry) (vector (car entry) (or (cdr entry) :null)))
                                     (agent-chat-archive-image-directories archive))))
      (gaps . ,(vconcat (agent-chat-archive-gaps archive)))))
   t)
  (setf (agent-chat-archive-dirty archive) nil))

(defun agent-chat-archive--batches (archive)
  "Return ARCHIVE's ordered, finalized batches."
  (let ((directory (agent-chat-archive-directory archive)))
    (when (file-directory-p directory)
      (directory-files directory t "\\`events-[[:digit:]]+-[^/]+\\.jsonl\\'"))))

(defun agent-chat-archive--payload-file (archive prefix suffix contents &optional coding)
  "Save CONTENTS to a content-addressed file in ARCHIVE.
Use PREFIX and SUFFIX for its name and CODING when supplied."
  (let ((file (expand-file-name (concat prefix (secure-hash 'sha256 contents) suffix)
                                (agent-chat-archive-directory archive))))
    (unless (file-exists-p file)
      (condition-case nil (agent-chat-archive--write file contents nil coding)
        (file-already-exists nil)))
    file))

(defun agent-chat-archive--payload (archive value)
  "Make structured VALUE readable through bounded file reads in ARCHIVE."
  (cond
   ((memq value '(:false :json-false)) json-false)
   ((eq value :null) nil)
   ((and (stringp value) (> (length value) 4096))
    (let ((chunks (cl-loop for start from 0 below (length value) by 1024
                           collect (json-encode (substring value start (min (+ start 1024) (length value)))))))
      `((textFile . ,(agent-chat-archive--payload-file archive "text-" ".jsonl"
                                                     (concat (string-join chunks "\n") "\n")))
        (format . "Concatenate the decoded JSON strings in line order"))))
   ((vectorp value) (vconcat (mapcar (lambda (item) (agent-chat-archive--payload archive item)) value)))
   ((consp value)
    (if-let* (((proper-list-p value))
              ((consp (car value)))
              (type (alist-get 'type value))
              ((member type '("image" "audio")))
              (data (alist-get 'data value))
              ((stringp data))
              ;; Keep malformed content in the normal serialized representation.
              (bytes (condition-case nil (base64-decode-string data) (error nil))))
        (let* ((suffix (or (cdr (assoc (alist-get 'mimeType value)
                                      '(("image/png" . ".png") ("image/jpeg" . ".jpg")
                                        ("image/webp" . ".webp") ("image/gif" . ".gif")
                                        ("audio/wav" . ".wav") ("audio/mpeg" . ".mp3"))))
                           ".bin"))
               (file (agent-chat-archive--payload-file archive "attachment-" suffix bytes 'no-conversion)))
          (cons (cons 'dataFile file) (assq-delete-all 'data (copy-sequence value))))
      (if (proper-list-p value)
          (mapcar (lambda (item) (agent-chat-archive--payload archive item)) value)
        (cons (car value) (agent-chat-archive--payload archive (cdr value))))))
   (t value)))

(defun agent-chat-archive-open (cwd agent scope id origin)
  "Open the local archive for CWD, AGENT, SCOPE and ID.
ORIGIN is `new', `load' or `resume'.  Return nil for remote workspaces."
  (unless (file-remote-p cwd)
    (let* ((key (secure-hash 'sha256 (prin1-to-string (list agent scope id))))
           (archive (agent-chat-archive--create
                     :directory (expand-file-name (concat ".agent-chat-history/" key "/")
                                                  (file-truename cwd))
                     :recording agent-chat-record-history))
           (file (agent-chat-archive--state-file archive)))
      (if (file-exists-p file)
          (let* ((state (progn (agent-chat-archive--check-path file cwd)
                               (agent-chat-archive--read file)))
                 (image-directories (alist-get 'imageDirectories state)))
            (setf (agent-chat-archive-recording archive) (eq (alist-get 'recording state) t)
                  (agent-chat-archive-parent archive) (alist-get 'parent state)
                  (agent-chat-archive-delivered archive) (eq (alist-get 'delivered state) t)
                  (agent-chat-archive-gaps archive) (append (alist-get 'gaps state) nil))
            (when (vectorp image-directories)
              (puthash archive
                       (cl-loop for entry across image-directories
                                when (and (vectorp entry) (= (length entry) 2)
                                          (stringp (aref entry 0))
                                          (or (null (aref entry 1))
                                              (and (stringp (aref entry 1))
                                                   (file-name-absolute-p (aref entry 1))
                                                   (not (file-remote-p (aref entry 1))))))
                                collect (cons (aref entry 0) (aref entry 1)))
                       agent-chat-archive--image-directories))
            ;; A resumed session may have progressed in a different frontend.
            (when (memq origin '(load resume))
              (agent-chat-archive--gap archive "Reopened; intervening history may be unavailable")))
        (cond
         ((not (agent-chat-archive-recording archive)) nil)
         ((eq origin 'resume)
          (agent-chat-archive--gap archive "History before resume is unavailable"))
         ((eq origin 'load)
          (setf (agent-chat-archive-replay archive) t)
          (agent-chat-archive--event archive "coverage" "Recording starts with history returned by the backend"))
         (t (agent-chat-archive--event archive "coverage" "Recording starts at session creation"))))
      archive)))

(defun agent-chat-archive--event (archive kind payload)
  "Queue an event of KIND and PAYLOAD for ARCHIVE."
  (push `((time . ,(format-time-string "%FT%T.%3NZ" nil t))
          (kind . ,kind) (payload . ,payload))
        (agent-chat-archive-pending archive)))

(defun agent-chat-archive--gap (archive reason)
  "Mark a known or possible gap in ARCHIVE with REASON."
  (push (format "%s: %s" (format-time-string "%F %R") reason)
        (agent-chat-archive-gaps archive))
  (setf (agent-chat-archive-dirty archive) t)
  (agent-chat-archive--event archive "coverage" reason))

(defun agent-chat-archive-record (archive kind payload)
  "Record KIND and a copy of PAYLOAD when ARCHIVE has recording enabled."
  (when (and archive (agent-chat-archive-recording archive))
    (agent-chat-archive--event archive kind (copy-tree payload t))))

(defun agent-chat-archive-record-image-directory (archive key directory)
  "Remember the origin DIRECTORY of message KEY for a later replay."
  (when (and archive (agent-chat-archive-recording archive))
    (let* ((directories (agent-chat-archive-image-directories archive))
           (entry (assoc key directories)))
      (cond ((not entry)
             (puthash archive (cons (cons key directory) directories)
                      agent-chat-archive--image-directories)
             (setf (agent-chat-archive-dirty archive) t))
            ((and (cdr entry) (not (equal (cdr entry) directory)))
             ;; The backend reused a message identifier with identical text.
             (setcdr entry nil)
             (setf (agent-chat-archive-dirty archive) t))))))

(defun agent-chat-archive-flush (archive)
  "Commit the pending events in ARCHIVE as one immutable batch."
  (when (and archive (agent-chat-archive-pending archive))
    (agent-chat-archive--ensure archive)
    (when (or (agent-chat-archive-dirty archive)
              (not (file-exists-p (agent-chat-archive--state-file archive))))
      (agent-chat-archive--save archive))
    (let* ((prefix (expand-file-name (format-time-string "events-%s%N-")
                                     (agent-chat-archive-directory archive)))
           (path (make-temp-name prefix))
           (json-encoding-pretty-print nil))
      (agent-chat-archive--write
       (concat path ".jsonl")
       (mapconcat (lambda (entry) (concat (json-encode (agent-chat-archive--payload archive entry)) "\n"))
                  (reverse (agent-chat-archive-pending archive)) ""))
      (setf (agent-chat-archive-pending archive) nil))))

(defun agent-chat-archive-set-recording (archive enabled)
  "Set ARCHIVE recording to ENABLED for subsequent messages."
  (unless (eq enabled (agent-chat-archive-recording archive))
    (agent-chat-archive-flush archive)
    (setf (agent-chat-archive-recording archive) enabled)
    (condition-case err
        (agent-chat-archive--save archive)
      (file-error
       (setf (agent-chat-archive-recording archive) (not enabled))
       (signal (car err) (cdr err))))
    (if enabled
        (agent-chat-archive--event archive "coverage" "Recording enabled")
      (agent-chat-archive--gap archive "Recording paused"))
    (agent-chat-archive-flush archive)))

(defun agent-chat-archive--check-path (file cwd)
  "Require FILE to be a readable, regular archive file within CWD."
  (let ((root (expand-file-name ".agent-chat-history" cwd)))
    (unless (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file))
                 (not (file-symlink-p root)) (not (file-symlink-p file))
                 (file-regular-p file) (file-readable-p file)
                 (file-in-directory-p file root))
      (signal 'file-error (list "Archive is unavailable inside the target workspace" file)))))

(defun agent-chat-archive--handoff-manifests (file cwd)
  "Return the validated handoff chain ending at FILE, oldest first, in CWD."
  (let ((seen (make-hash-table :test #'equal)) manifests)
    (while file
      (agent-chat-archive--check-path file cwd)
      (when (gethash file seen)
        (signal 'file-error (list "Circular handoff archive" file)))
      (puthash file t seen)
      (let ((manifest (agent-chat-archive--read file)))
        (dolist (field '(batches payloadFiles))
          (mapc (lambda (batch) (agent-chat-archive--check-path batch cwd))
                (alist-get field manifest)))
        (push manifest manifests)
        (setq file (alist-get 'parent manifest))))
    manifests))

(defun agent-chat-archive-check-handoff (file cwd)
  "Check that FILE and its referenced batches are available inside CWD."
  (agent-chat-archive--handoff-manifests file cwd)
  t)

(defun agent-chat-archive-handoff-batches (file cwd)
  "Return the batch files in the handoff chain ending at FILE inside CWD."
  (mapcan (lambda (manifest) (append (alist-get 'batches manifest) nil))
          (agent-chat-archive--handoff-manifests file cwd)))

(defun agent-chat-archive--read-lines (file cwd)
  "Read JSON lines from the validated archive FILE inside CWD."
  (agent-chat-archive--check-path file cwd)
  (with-temp-buffer
    (insert-file-contents file)
    (let (records)
      (while (not (eobp))
        (unless (eolp)
          (push (json-parse-string (buffer-substring-no-properties (point) (line-end-position))
                                   :object-type 'alist :null-object nil)
                records))
        (forward-line 1))
      (nreverse records))))

(defun agent-chat-archive-read-batch (file cwd)
  "Read the recorded events in handoff batch FILE inside CWD."
  (agent-chat-archive--read-lines file cwd))

(defun agent-chat-archive-display-payload (value cwd &optional reference-only)
  "Restore VALUE's archived text in CWD for the message view.
With REFERENCE-ONLY, leave long tool output on disk and show its path."
  (cond
   ((vectorp value)
    (vconcat (mapcar (lambda (item) (agent-chat-archive-display-payload item cwd reference-only)) value)))
   ((consp value)
    (if-let* ((file (alist-get 'textFile value))
              ((equal (alist-get 'format value) "Concatenate the decoded JSON strings in line order")))
        (if reference-only
            (format "[Archived text: %s]" file)
          (mapconcat #'identity (agent-chat-archive--read-lines file cwd) ""))
      (mapcar (lambda (field)
                (cons (car field)
                      (agent-chat-archive-display-payload (cdr field) cwd reference-only)))
              value)))
   (t value)))

(defun agent-chat-archive-coverage (archive)
  "Summarize the readable coverage of ARCHIVE before starting a handoff."
  (when archive
    (agent-chat-archive-flush archive)
    (let ((batches (agent-chat-archive--batches archive))
          (gaps (agent-chat-archive-gaps archive)))
      (concat (if batches
                  (format "%d saved batch(es), %s through %s"
                          (length batches)
                          (format-time-string "%F %R" (file-attribute-modification-time
                                                        (file-attributes (car batches))))
                          (format-time-string "%F %R" (file-attribute-modification-time
                                                        (file-attributes (car (last batches))))))
                "No local messages recorded")
              (if (agent-chat-archive-parent archive) "; includes an earlier handoff" "")
              (if (agent-chat-archive-recording archive) "" "; recording is off")
              (if gaps (format "; %d gap marker(s), latest %s" (length gaps) (car gaps)) "")))))

(defun agent-chat-archive-snapshot (archive cwd coverage)
  "Freeze ARCHIVE's current history for CWD with a COVERAGE description."
  (agent-chat-archive--ensure archive)
  (let* ((data (json-serialize
                `((version . 1) (coverage . ,coverage)
                  (gaps . ,(vconcat (agent-chat-archive-gaps archive)))
                  (batches . ,(vconcat (agent-chat-archive--batches archive)))
                  (payloadFiles . ,(vconcat (directory-files (agent-chat-archive-directory archive) t
                                                             "\\`\\(?:text\\|attachment\\)-[[:xdigit:]]+\\.")))
                  (parent . ,(or (agent-chat-archive-parent archive) :null)))))
         (file (expand-file-name (concat "handoff-" (secure-hash 'sha256 data) ".json")
                                 (agent-chat-archive-directory archive))))
    (unless (file-exists-p file)
      (condition-case nil (agent-chat-archive--write file data)
        (file-already-exists nil)))
    (agent-chat-archive-check-handoff file cwd)
    file))

(defun agent-chat-archive-set-parent (archive parent)
  "Associate ARCHIVE with the immutable handoff manifest PARENT."
  (setf (agent-chat-archive-parent archive) parent)
  (agent-chat-archive--save archive))

(defun agent-chat-archive-mark-delivered (archive)
  "Persist that ARCHIVE's agent has received its handoff reference."
  (setf (agent-chat-archive-delivered archive) t)
  (agent-chat-archive--save archive))

(provide 'agent-chat-archive)
;;; agent-chat-archive.el ends here
