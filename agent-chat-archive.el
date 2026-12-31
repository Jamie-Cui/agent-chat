;;; agent-chat-archive.el --- Local history for Agent Chat -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Save conversation events in immutable batches.  A handoff manifest names
;; the batches available at the time of the handoff and any earlier manifest.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defcustom agent-chat-record-history t
  "Whether to record new local Agent Chat sessions for handoff by default."
  :type 'boolean :group 'agent-chat)

(cl-defstruct (agent-chat-archive (:constructor agent-chat-archive--create))
  directory recording pending parent delivered replay gaps dirty error visits)

(defvar agent-chat-archive--image-directories (make-hash-table :test #'eq :weakness 'key)
  "Recorded image origins keyed by archive, including archives kept on reload.")

(defun agent-chat-archive-image-directories (archive)
  "Return the recorded image origins for ARCHIVE."
  (gethash archive agent-chat-archive--image-directories))

(defun agent-chat-archive--roots (cwd)
  "Return the history roots in CWD in lookup order, without trailing slashes."
  (list (expand-file-name ".agents/history/agent-chat" cwd)
        (expand-file-name ".agent/history/agent-chat" cwd)
        (expand-file-name ".agent-chat-history" cwd)
        ;; The intermediate layout is only for reopening existing sessions.
        (expand-file-name ".agent-chat/history" cwd)))

(defun agent-chat-archive--parents (root)
  "Return directories between the workspace and ROOT, outermost first."
  (let ((parent (directory-file-name (file-name-parent-directory root))))
    (pcase (file-name-nondirectory root)
      ("agent-chat" (list (directory-file-name (file-name-parent-directory parent)) parent))
      ("history" (list parent))
      (".agent-chat-history" nil))))

(defun agent-chat-archive--root (archive)
  "Return ARCHIVE's history root without a trailing slash."
  (directory-file-name (file-name-parent-directory (agent-chat-archive-directory archive))))

(defun agent-chat-archive--session-directory (cwd key)
  "Choose a directory for session KEY in CWD without creating it.
Keep existing sessions in place and legacy workspaces together."
  (pcase-let* ((roots (agent-chat-archive--roots cwd))
               (`(,current ,singular ,legacy . ,_) roots)
               (root (or (seq-find (lambda (dir) (file-directory-p (expand-file-name key dir)))
                                   roots)
                         (and (file-directory-p legacy)
                              (not (file-exists-p current))
                              (not (file-exists-p singular))
                              legacy)
                         current)))
    (file-name-as-directory (expand-file-name key root))))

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
         (root (agent-chat-archive--root archive))
         (ignore (expand-file-name ".gitignore" root)))
    ;; Other agents can share these parents.  Leave their modes and Git
    ;; rules alone and check each component before creating its children.
    (dolist (parent (agent-chat-archive--parents root))
      (unless (file-exists-p parent)
        (condition-case nil (make-directory parent)
          (file-already-exists nil)))
      (unless (and (not (file-symlink-p parent)) (file-directory-p parent))
        (signal 'file-error (list "Invalid archive parent directory" parent))))
    (agent-chat-archive--private-directory root)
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
      (visits . ,(vconcat (agent-chat-archive-visits archive)))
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
ORIGIN is `new', `load', `resume' or `move'.  Return nil for remote workspaces."
  (unless (file-remote-p cwd)
    (let* ((key (secure-hash 'sha256 (prin1-to-string (list agent scope id))))
           (archive (agent-chat-archive--create
                     :directory (agent-chat-archive--session-directory (file-truename cwd) key)
                     :recording agent-chat-record-history))
           (file (agent-chat-archive--state-file archive)))
      (if (file-exists-p file)
          (let* ((state (progn (agent-chat-archive--check-path file cwd)
                               (agent-chat-archive--read file)))
                 (image-directories (alist-get 'imageDirectories state)))
            (setf (agent-chat-archive-recording archive) (eq (alist-get 'recording state) t)
                  (agent-chat-archive-parent archive) (alist-get 'parent state)
                  (agent-chat-archive-delivered archive) (eq (alist-get 'delivered state) t)
                  (agent-chat-archive-visits archive) (append (alist-get 'visits state) nil)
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
         ((or (eq origin 'move) (not (agent-chat-archive-recording archive))) nil)
         ((eq origin 'resume)
          (agent-chat-archive--gap archive "History before resume is unavailable"))
         ((eq origin 'load)
          (setf (agent-chat-archive-replay archive) t)
          (agent-chat-archive--event archive "coverage" "Recording starts with history returned by the backend"))
         (t (agent-chat-archive--event archive "coverage" "Recording starts at session creation"))))
      archive)))

(defun agent-chat-archive-undelivered-handoff (archive)
  "Return ARCHIVE's handoff manifest while it awaits the first prompt."
  (and archive (not (agent-chat-archive-delivered archive)) (agent-chat-archive-parent archive)))

(defun agent-chat-archive--cwd (archive)
  "Return the canonical local workspace containing ARCHIVE."
  (let ((root (agent-chat-archive--root archive)))
    (file-name-parent-directory (or (car (agent-chat-archive--parents root)) root))))

(defun agent-chat-archive--visit (archive)
  "Freeze the batch names added during the current visit to ARCHIVE.
Never enumerate a previous workspace.  On returning to the same archive
its older batches already have a position in the conversation."
  (let ((seen (make-hash-table :test #'equal))
        (parent (agent-chat-archive-parent archive)))
    (dolist (visit (agent-chat-archive-visits archive))
      (seq-doseq (file (alist-get 'batches visit)) (puthash file t seen))
      (when (equal (alist-get 'parent visit) parent) (setq parent nil)))
    `((workspace . ,(agent-chat-archive--cwd archive))
      (batches . ,(vconcat (seq-remove (lambda (file) (gethash file seen))
                                      (agent-chat-archive--batches archive))))
      (gaps . ,(length (agent-chat-archive-gaps archive)))
      ,@(when parent (list (cons 'parent parent))))))

(defun agent-chat-archive--timeline (archive)
  "Return ARCHIVE's known visits in conversation order, including this one."
  (append (agent-chat-archive-visits archive) (list (agent-chat-archive--visit archive))))

(defun agent-chat-archive-for-workspace (old cwd agent scope id)
  "Prepare an independent archive for CWD before moving AGENT, SCOPE and ID.
Commit OLD's pending writes first.  Do not create files in the destination
until the backend has accepted the move.  Preserve the recording preference."
  (when old
    (when (agent-chat-archive-undelivered-handoff old)
      (user-error "Send the pending handoff before changing workspace"))
    (agent-chat-archive-flush old)
    (when-let* ((archive (agent-chat-archive-open cwd agent scope id 'move)))
      (when (agent-chat-archive-undelivered-handoff archive)
        (user-error "The destination already has a pending handoff"))
      (setf (agent-chat-archive-visits archive) (agent-chat-archive--timeline old)
            (agent-chat-archive-recording archive) (agent-chat-archive-recording old)
            (agent-chat-archive-dirty archive) t)
      (if (agent-chat-archive-recording archive)
          (agent-chat-archive--event archive "coverage" "Workspace changed")
        (agent-chat-archive--gap archive "Recording paused"))
      archive)))

(defun agent-chat-archive--event (archive kind payload &optional sent-at)
  "Queue an event of KIND and PAYLOAD for ARCHIVE.
Keep SENT-AT when a prompt is recorded only after acknowledgement."
  (push `((time . ,(format-time-string "%FT%T.%3NZ" nil t))
          ,@(when sent-at `((sentAt . ,(format-time-string "%FT%T.%3NZ" sent-at t))))
          (kind . ,kind) (payload . ,payload))
        (agent-chat-archive-pending archive)))

(defun agent-chat-archive--gap (archive reason)
  "Mark a known or possible gap in ARCHIVE with REASON."
  (push (format "%s: %s" (format-time-string "%F %R") reason)
        (agent-chat-archive-gaps archive))
  (setf (agent-chat-archive-dirty archive) t)
  (agent-chat-archive--event archive "coverage" reason))

(defun agent-chat-archive-record (archive kind payload &optional sent-at)
  "Record KIND, a copy of PAYLOAD and optional SENT-AT in active ARCHIVE."
  (when (and archive (agent-chat-archive-recording archive))
    (agent-chat-archive--event archive kind (copy-tree payload t) sent-at)))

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
  (unless (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file))
               (not (file-remote-p cwd))
               ;; Check both the recorded path and its destination.  A link
               ;; from one layout to the other must not pass as the latter.
               (seq-some (lambda (root)
                           (and (string-prefix-p (file-name-as-directory root) file)
                                (not (seq-some #'file-symlink-p (agent-chat-archive--parents root)))
                                (not (file-symlink-p root))
                                (file-in-directory-p file root)))
                         (agent-chat-archive--roots (file-truename cwd)))
               (not (file-symlink-p file)) (file-regular-p file) (file-readable-p file))
    (signal 'file-error (list "Archive is unavailable inside the target workspace" file))))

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

(defun agent-chat-archive--read-lines (file cwd &optional pattern)
  "Read JSON lines from validated FILE inside CWD, optionally matching PATTERN."
  (agent-chat-archive--check-path file cwd)
  (with-temp-buffer
    (insert-file-contents file)
    (let (records)
      (while (not (eobp))
        (when (and (not (eolp))
                   (or (not pattern)
                       (save-excursion (re-search-forward pattern (line-end-position) t))))
          (push (json-parse-string (buffer-substring-no-properties (point) (line-end-position))
                                   :object-type 'alist :null-object nil)
                records))
        (forward-line 1))
      (nreverse records))))

(defun agent-chat-archive-read-batch (file cwd)
  "Read the recorded events in handoff batch FILE inside CWD."
  (agent-chat-archive--read-lines file cwd))

(defun agent-chat-archive-prompt-events (archive cwd)
  "Return dispatch records for ARCHIVE in CWD, in order.
Skip decoding unrelated output and replay notifications."
  (let (prompts)
    (dolist (file (agent-chat-archive--batches archive))
      (dolist (event (agent-chat-archive--read-lines
                      file cwd (rx (or "\"user prompt\"" "\"steered prompt\""))))
        (when (member (alist-get 'kind event) '("user prompt" "steered prompt"))
          (push event prompts))))
    (nreverse prompts)))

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

(defun agent-chat-archive-workspaces (archive)
  "Group ARCHIVE's recorded batch counts and gaps by workspace.
Use only the local index.  Do not probe other directories for the picker."
  (let (rows)
    (dolist (visit (agent-chat-archive--timeline archive) (nreverse rows))
      (let* ((cwd (alist-get 'workspace visit))
             (row (assoc cwd rows)))
        (unless (and (stringp cwd) (string-prefix-p "/" cwd) (not (file-remote-p cwd)))
          (signal 'file-error '("Invalid local workspace in archive")))
        (unless row
          (setq row (list cwd :batches 0 :gaps 0 :parent nil))
          (push row rows))
        (cl-incf (plist-get (cdr row) :batches) (length (alist-get 'batches visit)))
        (setf (plist-get (cdr row) :gaps)
              (max (plist-get (cdr row) :gaps) (alist-get 'gaps visit)))
        (when (alist-get 'parent visit) (setf (plist-get (cdr row) :parent) t))))))

(defun agent-chat-archive-workspace-label (row)
  "Describe one workspace ROW in a handoff picker."
  (let ((print-escape-newlines t)
        (count (plist-get (cdr row) :batches)))
    (format "%S (%d %s%s%s)" (car row) count (if (= count 1) "batch" "batches")
            (if (plist-get (cdr row) :parent) ", inherited history" "")
            (if (> (plist-get (cdr row) :gaps) 0) ", gaps" ""))))

(defun agent-chat-archive-coverage (archive &optional extra)
  "Summarize ARCHIVE's current workspace and explicitly selected EXTRA roots."
  (when archive
    (agent-chat-archive-flush archive)
    (if (agent-chat-archive-visits archive)
        (let* ((rows (agent-chat-archive-workspaces archive))
               (selected (cons (agent-chat-archive--cwd archive) extra))
               (included (seq-filter (lambda (row) (member (car row) selected)) rows))
               (omitted (- (length rows) (length included))))
          (format "Included %s%s%s"
                  (mapconcat #'agent-chat-archive-workspace-label included ", ")
                  (cond ((zerop omitted) "")
                        ((= 1 omitted) ". Omitted 1 other workspace")
                        (t (format ". Omitted %d other workspaces" omitted)))
                  (if (agent-chat-archive-recording archive) "" ". Recording is off")))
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
                (if (agent-chat-archive-parent archive) ". Includes an earlier handoff" "")
                (if (agent-chat-archive-recording archive) "" ". Recording is off")
                (if gaps (format ". %d gap marker(s), latest %s" (length gaps) (car gaps)) ""))))))

(defun agent-chat-archive--export-batch (file cwd imports payloads)
  "Validate FILE in CWD and collect its referenced files in PAYLOADS.
For a foreign batch, copy only referenced content into IMPORTS and rewrite
the structured references.  Never extend the receiving agent's file roots."
  (agent-chat-archive--check-path file cwd)
  (unless (string-match-p "\\`events-[[:digit:]]+-[^/]+\\.jsonl\\'" (file-name-nondirectory file))
    (signal 'file-error (list "Invalid archived batch" file)))
  (cl-labels
      ((payload (path)
         (agent-chat-archive--check-path path cwd)
         (unless (and (equal (file-name-directory file) (file-name-directory path))
                      (string-match-p "\\`\\(?:text\\|attachment\\)-[[:xdigit:]]\\{64\\}\\.[a-z0-9]+\\'"
                                      (file-name-nondirectory path)))
           (signal 'file-error (list "Invalid archived payload" path)))
         (or (gethash path payloads)
             (puthash path
                      (if (not imports) path
                        (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally path)
                          (agent-chat-archive--payload-file
                           imports (if (string-prefix-p "text-" (file-name-nondirectory path))
                                       "text-" "attachment-")
                           (file-name-extension path t) (buffer-string) 'no-conversion)))
                      payloads)))
       (rewrite (value)
         (cond
          ((vectorp value) (mapc #'rewrite value))
          ((hash-table-p value)
           (maphash (lambda (key item)
                      (if (or (and (equal key "dataFile")
                                   (member (gethash "type" value) '("image" "audio")))
                              (and (equal key "textFile")
                                   (equal (gethash "format" value)
                                          "Concatenate the decoded JSON strings in line order")))
                          (puthash key (payload item) value)
                        (rewrite item)))
                    value)))))
    (with-temp-buffer
      (insert-file-contents file)
      (while (re-search-forward "\"\\(?:text\\|data\\)File\"" nil t)
        (let* ((begin (line-beginning-position)) (end (line-end-position))
               (event (json-parse-string (buffer-substring-no-properties begin end))))
          (rewrite event)
          (when imports
            (delete-region begin end)
            (insert (json-serialize event)))
          (forward-line 1)))
      (if imports
          (agent-chat-archive--payload-file imports "events-0-" ".jsonl" (buffer-string))
        file))))

(defun agent-chat-archive--export-visits (archive extra)
  "Collect ARCHIVE's ordered batches from its workspace and EXTRA roots.
Flatten inherited manifests in place, deduplicating by the original path.
Imported files are outside the live batch list, so later handoffs must
select the same workspaces again to include their data."
  (let* ((local (agent-chat-archive--cwd archive))
         (seen (make-hash-table :test #'equal))
         (payloads (make-hash-table :test #'equal))
         (directory (expand-file-name "imports" (agent-chat-archive-directory archive)))
         (imports (agent-chat-archive--create :directory (file-name-as-directory directory)))
         batches)
    (dolist (visit (agent-chat-archive--timeline archive))
      (let* ((cwd (alist-get 'workspace visit))
             (foreign (not (equal cwd local)))
             (parent (alist-get 'parent visit)))
        (when (or (not foreign) (member cwd extra))
          (when foreign
            (unless (and (stringp cwd) (string-prefix-p "/" cwd) (not (file-remote-p cwd))
                         (equal (file-name-as-directory (file-truename cwd)) cwd))
              (signal 'file-error (list "Invalid or moved workspace" cwd)))
            (agent-chat-archive--private-directory directory))
          (dolist (file (append (when parent (agent-chat-archive-handoff-batches parent cwd))
                                (alist-get 'batches visit) nil))
            (unless (gethash file seen)
              (push (agent-chat-archive--export-batch file cwd (and foreign imports) payloads)
                    batches)
              (puthash file t seen))))))
    (list (vconcat (nreverse batches))
          (vconcat (sort (delete-dups (hash-table-values payloads)) #'string<)))))

(defun agent-chat-archive-snapshot (archive cwd coverage &optional extra)
  "Freeze ARCHIVE in CWD with COVERAGE, optionally including EXTRA workspaces."
  (agent-chat-archive-flush archive)
  (agent-chat-archive--ensure archive)
  (let* ((merged (and (agent-chat-archive-visits archive)
                      (agent-chat-archive--export-visits archive extra)))
         (data (json-serialize
                `((version . 1) (coverage . ,coverage)
                  (gaps . ,(vconcat (agent-chat-archive-gaps archive)))
                  (batches . ,(or (car merged) (vconcat (agent-chat-archive--batches archive))))
                  (payloadFiles . ,(or (cadr merged)
                                       (vconcat (directory-files
                                                 (agent-chat-archive-directory archive) t
                                                 "\\`\\(?:text\\|attachment\\)-[[:xdigit:]]+\\."))))
                  (parent . ,(or (and (not merged) (agent-chat-archive-parent archive)) :null)))))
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
