;;; consult-agent-chat-preview-test.el --- Native conversation previews -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'consult-agent-chat)

(defmacro consult-agent-chat-preview-test--with-buffers (&rest body)
  "Run BODY with offline conversations and a caller-selected display window."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (let* ((first (generate-new-buffer " *consult-preview-first*"))
            (second (generate-new-buffer " *consult-preview-second*"))
            (source (generate-new-buffer " *consult-preview-source*"))
            (target (selected-window))
            ;; Use the chosen window, without assuming a right-hand layout.
            (display-buffer-alist
             (list (list '(derived-mode . agent-chat-mode)
                         (lambda (buffer _alist)
                           (agent-chat-view-show buffer target t)))))
            (agent-chat-render-math nil)
            (agent-chat-render-mermaid nil)
            (agent-chat-stream-refresh-interval 0))
       (unwind-protect
           (progn
             (switch-to-buffer source)
             (delete-other-windows)
             (set-window-configuration (current-window-configuration))
             (dolist (buffer (list first second))
               (with-current-buffer buffer
                 (agent-chat-mode)
                 (agent-chat--attach (agent-chat--state-create) nil "Preview test")
                 (insert (if (eq buffer first) "First draft" "Second draft"))))
             ,@body)
         (dolist (buffer (list first second source))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))))))

(ert-deftest consult-agent-chat-preview-cancel-restores-source-layout ()
  (consult-agent-chat-preview-test--with-buffers
    (let ((configuration (current-window-configuration))
          (state (funcall (plist-get consult-agent-chat-source :state))))
      (funcall state 'preview first)
      (should (= (length (window-list)) 2))
      (funcall state 'preview second)
      (should (= (length (window-list)) 2))
      (funcall state 'exit nil)
      (funcall state 'return nil)
      (should (compare-window-configurations configuration (current-window-configuration)))
      (should (buffer-live-p first))
      (should (buffer-live-p second)))))

(ert-deftest consult-agent-chat-preview-cancel-restores-either-pane-and-draft ()
  (consult-agent-chat-preview-test--with-buffers
    (let* ((prompt (display-buffer first))
           (history (get-buffer-window (buffer-local-value 'agent-chat--history-buffer first))))
      (dolist (from (list prompt history))
        (select-window from)
        (set-window-point prompt 4)
        (let ((configuration (current-window-configuration))
              (previous (copy-tree (window-prev-buffers prompt)))
              (state (funcall (plist-get consult-agent-chat-source :state))))
          (funcall state 'preview second)
          (funcall state 'preview nil)
          (funcall state 'exit nil)
          (should (eq (selected-window) from))
          (should (eq (window-buffer prompt) first))
          (should (eq (agent-chat-owner (window-buffer history)) first))
          (should (= (window-point prompt) 4))
          (should (equal (window-prev-buffers prompt) previous))
          (should (compare-window-configurations configuration (current-window-configuration))))))))

(ert-deftest consult-agent-chat-preview-return-focuses-chosen-draft ()
  (consult-agent-chat-preview-test--with-buffers
    (let ((state (funcall (plist-get consult-agent-chat-source :state))))
      (funcall state 'preview first)
      (funcall state 'exit second)
      (funcall state 'return second)
      (should (eq (window-buffer) second))
      (should (= (length (window-list)) 2))
      (should-not (get-buffer-window first)))))

(ert-deftest consult-agent-chat-preview-rejects-a-deleted-candidate ()
  (consult-agent-chat-preview-test--with-buffers
    (let ((state (funcall (plist-get consult-agent-chat-source :state))))
      (kill-buffer second)
      (should-error (funcall state 'return second) :type 'user-error)
      (should (eq (window-buffer) source)))))

(ert-deftest consult-agent-chat-preview-default-reuses-one-view-and-cancels ()
  (consult-agent-chat-preview-test--with-buffers
    (let ((display-buffer-alist nil)
          (origin (selected-window))
          (configuration (current-window-configuration))
          (state (consult-agent-chat-buffer--state))
          prompt history)
      (dolist (candidate (list first second first second first second))
        (funcall state 'preview candidate)
        ;; Include the normal window-change boundary in this regression.
        (agent-chat-view-maintain-frame (selected-frame))
        (unless prompt
          (setq prompt (get-buffer-window candidate)
                history (window-parameter prompt 'agent-chat-history-window)))
        (should (eq (get-buffer-window candidate) prompt))
        (should (eq (agent-chat-owner (window-buffer history)) candidate))
        (should-not (get-buffer-window (if (eq candidate first) second first)))
        (should (= (length (window-list)) 3))
        (should (eq (selected-window) origin))
        (should (eq (window-buffer origin) source)))
      (should (equal (with-current-buffer first (buffer-string)) "First draft"))
      (should (equal (with-current-buffer second (buffer-string)) "Second draft"))
      (funcall state 'exit nil)
      (funcall state 'return nil)
      (should (compare-window-configurations configuration (current-window-configuration))))))

(ert-deftest consult-agent-chat-preview-default-return-selects-draft ()
  (dolist (preview '(nil t))
    (consult-agent-chat-preview-test--with-buffers
      (let ((display-buffer-alist nil)
            (origin (selected-window))
            (state (consult-agent-chat-buffer--state)))
        (when preview
          (funcall state 'preview first)
          (agent-chat-view-maintain-frame (selected-frame))
          (funcall state 'preview second)
          (agent-chat-view-maintain-frame (selected-frame)))
        (funcall state 'exit second)
        (funcall state 'return second)
        (should (eq (current-buffer) second))
        (should (eq (selected-window) (get-buffer-window second)))
        (should (eq (window-buffer origin) source))
        (should (= (length (window-list)) 3))
        (should (window-live-p
                 (window-parameter (selected-window) 'agent-chat-history-window)))
        (should-not (get-buffer-window first))))))

(provide 'consult-agent-chat-preview-test)
;;; consult-agent-chat-preview-test.el ends here
