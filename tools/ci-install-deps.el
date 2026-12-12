;;; ci-install-deps.el --- Install dependencies for CI -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Run explicitly with emacs -Q --batch -l tools/ci-install-deps.el.
;; This downloads packages into ELPA_DIR, or .build/ci-elpa in this checkout.
;; Runtime minimum versions come from agent-chat.el.  Source dependencies use
;; their upstream default branches, matching the README's installation steps.

;;; Code:

(require 'package)
(require 'package-vc)

(let* ((root (expand-file-name "../" (file-name-directory load-file-name)))
       (requirements
        (with-temp-buffer
          (insert-file-contents (expand-file-name "agent-chat.el" root))
          (package-desc-reqs (package-buffer-info))))
       (sources
        '((ecss :url "https://github.com/emacs-taf/ecss" :lisp-dir ".")
          (ebox :url "https://github.com/emacs-taf/ebox" :lisp-dir ".")
          (acp-collection :url "https://github.com/Jamie-Cui/acp-collection.el"
                          :lisp-dir "."))))
  (unless (package-built-in-p 'emacs (cadr (assq 'emacs requirements)))
    (error "CI requires Emacs %s or newer"
           (package-version-join (cadr (assq 'emacs requirements)))))
  (setq package-user-dir
        (expand-file-name (or (getenv "ELPA_DIR") ".build/ci-elpa") root)
        package-archives
        '(("gnu" . "https://elpa.gnu.org/packages/")
          ("nongnu" . "https://elpa.nongnu.org/nongnu/")
          ("melpa" . "https://melpa.org/packages/")))
  (package-initialize)
  (package-refresh-contents)

  ;; Activate Transient's macro providers before compiling its dependents.
  (dolist (name '(compat cond-let llama))
    (unless (package-installed-p name)
      (package-install name)))
  (dolist (requirement requirements)
    (let ((name (car requirement))
          (version (cadr requirement)))
      (unless (or (assq name sources) (package-installed-p name version))
        (package-install name))))

  ;; These dependencies are not all available from package archives yet.
  (dolist (source sources)
    (unless (package-installed-p (car source)
                                 (cadr (assq (car source) requirements)))
      (package-vc-install source)))

  ;; Optional integrations exercised by the full ERT suite.
  (dolist (name '(package-lint evil consult vertico perspective marginalia corfu embark))
    (unless (package-installed-p name)
      (package-install name)))

  (dolist (requirement requirements)
    (unless (package-installed-p (car requirement) (cadr requirement))
      (error "Unsatisfied runtime dependency: %s %s"
             (car requirement) (package-version-join (cadr requirement))))))

;;; ci-install-deps.el ends here
