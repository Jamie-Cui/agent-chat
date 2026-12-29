;;; agent-chat-new-test.el --- Explicit conversation creation -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'agent-chat)

(defun agent-chat-new-test--buffer (directory &optional scope)
  "Return an inert conversation in DIRECTORY with SCOPE."
  (let ((buffer (generate-new-buffer " *agent-chat-new-test*")))
    (with-current-buffer buffer
      (setq-local major-mode 'agent-chat-prompt-mode
                  default-directory directory
                  agent-chat--scope (or scope 'directory)))
    buffer))

(ert-deftest agent-chat-new-requests-session-choice-for-each-backend ()
  (dolist (agent '(codex agy magent))
    (with-temp-buffer
      (let ((noninteractive nil)
            (default-directory temporary-file-directory)
            (origin (current-buffer))
            prompts started)
        (cl-letf (((symbol-function 'project-current)
                   (lambda (&rest _) (cons 'transient temporary-file-directory)))
                  ((symbol-function 'agent-chat--workspace-buffer) #'ignore)
                  ((symbol-function 'agent-chat--source-context) #'ignore)
                  ((symbol-function 'agent-chat--redraw) #'ignore)
                  ((symbol-function 'completing-read)
                   (lambda (prompt _choices &rest _)
                     (push prompt prompts)
                     (should (equal prompt "Agent: "))
                     (symbol-name agent)))
                  ((symbol-function 'agent-chat--start)
                   (lambda (agent directory scope &optional startup)
                     (should (eq (current-buffer) origin))
                     (should (equal directory (agent-chat--normalize-directory temporary-file-directory)))
                     (should (eq scope 'directory))
                     (setq started (list agent startup))
                     origin)))
          (funcall-interactively #'agent-chat nil nil 'select)
          (should (equal prompts '("Agent: ")))
          (should (equal started (list agent '(:action select)))))))))

(ert-deftest agent-chat-new-never-reuses-an-existing-session ()
  (dolist (scope '(directory host))
    (save-window-excursion
      (with-temp-buffer
        (let* ((noninteractive nil)
               (default-directory temporary-file-directory)
               (foreign (agent-chat-new-test--buffer default-directory scope))
               (foreign-session (agent-chat--session-create
                                 :buffer foreign :agent 'codex :cwd default-directory
                                 :id "foreign" :phase 'ready :busy t))
               created started)
          (unwind-protect
              (progn
                (with-current-buffer foreign
                  (setq agent-chat--session foreign-session)
                  (insert "Keep the existing session's draft"))
                (cl-letf (((symbol-function 'project-current)
                           (lambda (&rest _)
                             (and (eq scope 'directory) (cons 'transient default-directory))))
                          ((symbol-function 'agent-chat--source-context)
                           (lambda (&rest _) "New source context"))
                          ((symbol-function 'agent-chat--redraw) #'ignore)
                          ((symbol-function 'completing-read)
                           (lambda (prompt &rest _)
                             (should (equal prompt "Agent: ")) "codex"))
                          ((symbol-function 'agent-chat--begin-connection)
                           (lambda (agent &optional startup)
                             (setq created (current-buffer) started startup)
                             (should (eq agent 'codex)))))
                  ;; Prove the existing session would otherwise be reusable.
                  (should (eq (agent-chat--workspace-buffer default-directory 'codex scope) foreign))
                  (funcall-interactively #'agent-chat nil nil 'select)
                  (should (buffer-live-p created))
                  (should-not (eq created foreign))
                  (should (equal started '(:action select)))
                  (should (eq (buffer-local-value 'agent-chat--scope created) scope))
                  (should (string-match-p "New source context" (with-current-buffer created (buffer-string))))
                  (should (equal (with-current-buffer foreign (buffer-string))
                                 "Keep the existing session's draft"))
                  (should (eq foreign-session (buffer-local-value 'agent-chat--session foreign)))
                  (should (agent-chat--session-busy foreign-session))
                  (should-not (agent-chat--session-stopped foreign-session))))
            (when (buffer-live-p created) (kill-buffer created))
            (kill-buffer foreign)))))))

(provide 'agent-chat-new-test)
;;; agent-chat-new-test.el ends here
