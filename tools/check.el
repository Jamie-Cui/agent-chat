;;; check.el --- Offline package checks -*- lexical-binding: t; no-byte-compile: t; -*-
;;; Commentary:
;; Use installed dependencies, without loading the user's initialization.
;; EXTRA_LOAD_PATH accepts path-separated dependency checkout directories.
;;; Code:
(require 'package)
(when-let* ((directory (getenv "ELPA_DIR")))
  (setq package-user-dir (expand-file-name directory)))
(package-initialize)
(require 'cl-lib)
(require 'bytecomp)
(require 'ert)
(defconst package-check-root
  (expand-file-name "../" (file-name-directory load-file-name)))
(require 'agent-chat-vc (expand-file-name "tools/agent-chat-vc" package-check-root))
(agent-chat-vc-check)
;; Include checkout roots even if older package-vc autoloads failed to load.
(dolist (name '(ecss ebox acp-collection))
  (when-let* ((descriptor (cadr (assq name package-alist))))
    (add-to-list 'load-path (package-desc-dir descriptor))))
(dolist (directory (split-string (or (getenv "EXTRA_LOAD_PATH") "") path-separator t))
  (add-to-list 'load-path (expand-file-name directory)))
(dolist (directory '("tools" "test" "."))
  (add-to-list 'load-path (expand-file-name directory package-check-root)))
(setq load-prefer-newer t)
(defun package-check-files ()
  "Return library sources, excluding generated package files."
  (seq-remove (lambda (file) (string-match-p "-\\(?:autoloads\\|pkg\\)[.]el\\'" file))
              (directory-files package-check-root t "[.]el$")))
(defun package-check-compile ()
  "Byte-compile libraries to a temporary directory."
  (let* ((output (make-temp-file "package-compile-" t))
         (byte-compile-dest-file-function
          (lambda (file) (expand-file-name (concat (file-name-nondirectory file) "c") output)))
         (byte-compile-error-on-warn t))
    (unwind-protect
        (dolist (file (package-check-files))
          (unless (byte-compile-file file) (error "Compilation failed: %s" file)))
      (delete-directory output t))))
(defun package-check-lint ()
  "Check library metadata with package-lint."
  (require 'package-lint)
  (let (failed)
    (dolist (file (package-check-files))
      (with-temp-buffer
        (insert-file-contents file)
        (setq buffer-file-name file)
        (emacs-lisp-mode)
        (let ((package-lint-main-file
               (unless (package-lint-looks-like-a-package-p)
                 (expand-file-name "agent-chat.el" package-check-root))))
          (when-let* ((issues (package-lint-buffer)))
            (message "%s: %S" file issues)
            (when (seq-some (lambda (issue) (eq (nth 2 issue) 'error)) issues)
              (setq failed t))))))
    (when failed (error "Package lint reported diagnostics"))))
(defun package-check-run-tests (runner)
  "Load the checkout's suites once and invoke RUNNER with the ERT selector."
  (dolist (file (directory-files (expand-file-name "test" package-check-root) t "-test[.]el$"))
    (unless (featurep (intern (file-name-base file)))
      (load file nil t t)))
  ;; The archive suite opts in with separate temporary workspaces.
  (cl-progv '(agent-chat-record-history) '(nil)
    (funcall runner t)))
(defun package-check-test ()
  "Run the checkout's ERT suites and exit."
  (package-check-run-tests #'ert-run-tests-batch-and-exit))
;;; check.el ends here
