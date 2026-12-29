;;; agent-chat-package-test.el --- Minimal installation regression -*- lexical-binding: t; no-byte-compile: t; -*-
;;; Commentary:
;; Compile in a fresh Emacs with runtime dependencies and no optional UI packages.
;;; Code:
(require 'ert)
(require 'ert-x)
(require 'cl-lib)
(require 'agent-chat-vc)

(defconst agent-chat-package-test--root
  (expand-file-name "../" (file-name-directory load-file-name)))

(ert-deftest agent-chat-package-detects-stale-codex-dependency ()
  (let* ((current (agent-chat-vc--requirements))
         (old (cl-subst 'codex-acp 'acp-collection current))
         (desc (package-desc-create :name 'agent-chat :kind 'vc :reqs old
                                    :dir agent-chat-package-test--root))
         (package-alist `((agent-chat ,desc))))
    (should (assq 'acp-collection current))
    (should-not (assq 'codex-acp current))
    (should-error (agent-chat-vc-check) :type 'user-error)
    (setf (package-desc-reqs desc) (reverse current))
    (should-not (agent-chat-vc-check))))

(ert-deftest agent-chat-package-recognizes-only-its-own-vc-checkout ()
  (ert-with-temp-directory other
    (let* ((desc (package-desc-create :name 'agent-chat :kind 'vc :dir other))
           (package-alist `((agent-chat ,desc))))
      (should-not (agent-chat-vc--descriptor))
      (should-not (agent-chat-vc-check))
      (setf (package-desc-extras desc) `((:vc-dir . ,agent-chat-package-test--root)))
      (should (eq desc (agent-chat-vc--descriptor)))
      (setf (package-desc-kind desc) 'single)
      (should-not (agent-chat-vc--descriptor)))))

(ert-deftest agent-chat-package-loads-and-compiles-without-optional-integrations ()
  (ert-with-temp-directory output
    (let* ((script (expand-file-name "check.el" output))
           ;; Archive versions of Transient can need these macro libraries.
           (libraries '("acp-collection" "acp" "async" "ebox" "ecss"
                        "transient" "compat" "cond-let" "llama" "seq"))
           (paths (delq nil (mapcar #'locate-library libraries)))
           (directories
            (cons agent-chat-package-test--root
                  (delete-dups (mapcar #'file-name-directory paths)))))
      (with-temp-file script
        (insert ";;; -*- lexical-binding: t; -*-\n")
        (prin1
         `(progn
            (setq load-prefer-newer t)
            (require 'bytecomp)
            (require 'agent-chat)
            (let ((byte-compile-error-on-warn t)
                  (byte-compile-dest-file-function
                   (lambda (file)
                     (expand-file-name (concat (file-name-nondirectory file) "c")
                                       ,output))))
              (dolist (library '("agent-chat-view" "agent-chat-request" "agent-chat-selection"
                                 "agent-chat" "agent-chat-mode-line"
                                 "agent-chat-prompt-suggestions" "agent-chat-quota"
                                 "consult-agent-chat" "editor-context"))
                (unless (byte-compile-file (expand-file-name (concat library ".el")
                                                             ,agent-chat-package-test--root))
                  (error "Compilation failed: %s" library))
                (require (intern library))))
            (dolist (feature '(consult perspective popwin org-latex-preview))
              (when (featurep feature) (error "Optional dependency loaded: %s" feature))))
         (current-buffer)))
      (with-temp-buffer
        (let ((status
               (apply #'call-process
                      (expand-file-name invocation-name invocation-directory) nil t nil
                      "-Q" "--batch"
                      (append (cl-mapcan (lambda (directory) (list "-L" directory)) directories)
                              (list "-l" script)))))
          (ert-info ((buffer-string)) (should (zerop status))))))))

(provide 'agent-chat-package-test)
;;; agent-chat-package-test.el ends here
