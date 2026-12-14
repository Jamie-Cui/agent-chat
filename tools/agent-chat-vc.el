;;; agent-chat-vc.el --- Check and rebuild installed VC metadata -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; A direct Git update can leave package.el unable to activate Agent Chat.
;; Run these checks before adding the source checkout to the test load path.

;;; Code:

(require 'cl-lib)
(require 'package)
(require 'package-vc)

(defconst agent-chat-vc--root
  (expand-file-name "../" (file-name-directory load-file-name)))

(defun agent-chat-vc--descriptor ()
  "Return the installed VC descriptor only if it uses this checkout."
  (when-let* ((desc (cadr (assq 'agent-chat package-alist)))
              ((package-vc-p desc))
              (root (or (alist-get :vc-dir (package-desc-extras desc))
                        (package-desc-dir desc)))
              ((file-equal-p root agent-chat-vc--root)))
    desc))

(defun agent-chat-vc--requirements ()
  "Read the current dependencies from the main library."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "agent-chat.el" agent-chat-vc--root))
    (package-desc-reqs (package-buffer-info))))

(defun agent-chat-vc-check ()
  "Report stale dependencies for this installed VC checkout."
  (when-let* ((desc (agent-chat-vc--descriptor))
              (missing (cl-set-difference (agent-chat-vc--requirements)
                                          (package-desc-reqs desc) :test #'equal)))
    (user-error "Stale agent-chat-pkg.el for %s. Run make rebuild"
                (mapconcat #'symbol-name (mapcar #'car missing) ", "))))

(defun agent-chat-vc-rebuild ()
  "Rebuild this installed VC checkout in a fresh batch Emacs."
  (unless noninteractive
    (user-error "Run make rebuild from the installed Agent Chat checkout"))
  (when-let* ((directory (getenv "ELPA_DIR")))
    (setq package-user-dir (expand-file-name directory)))
  (package-initialize)
  (let ((desc (or (agent-chat-vc--descriptor)
                  (user-error "This checkout is not the installed Agent Chat VC package")))
        ;; Keep the batch process from saving a new selection to Customize.
        (package-selected-packages '(agent-chat))
        (package-native-compile nil))
    (dolist (req (agent-chat-vc--requirements))
      (unless (package-installed-p (car req) (cadr req))
        (user-error "Install %s %s or newer before rebuilding"
                    (car req) (package-version-join (cadr req)))))
    (package-vc-rebuild desc)
    (agent-chat-vc-check)
    (unless (memq 'agent-chat package-activated-list)
      (error "Agent Chat failed to activate after rebuilding"))
    (require 'agent-chat)))

(provide 'agent-chat-vc)
;;; agent-chat-vc.el ends here
