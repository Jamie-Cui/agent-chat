;;; agent-chat-kill-test.el --- Keep window slots when killing conversations -*- lexical-binding: t; -*-

(require 'agent-chat-view-test)

(defun agent-chat-kill-test--history (window &rest buffers)
  "Set WINDOW's previous BUFFERS using native position markers."
  (set-window-prev-buffers
   window
   (mapcar (lambda (buffer)
             (with-current-buffer buffer
               (list buffer (copy-marker (point-min)) (copy-marker (point)))))
           buffers))
  (set-window-next-buffers window nil))

(ert-deftest agent-chat-kill-from-either-pane-keeps-window-slot ()
  (dolist (maximized '(nil t))
    (dolist (side '(prompt history))
      (agent-chat-native-with-view
        (let ((editing (get-buffer-window source)))
          (when maximized (delete-other-windows prompt))
          (with-current-buffer source
            (insert "First line\nSecond line\nThird line\n")
            (goto-char 15))
          (agent-chat-kill-test--history prompt owner messages source)
          (agent-chat-kill-test--history history owner)
          (let* ((target (if (eq side 'prompt) prompt history))
                 (edges (window-edges (window-parent prompt))))
            (select-window target)
            (kill-current-buffer)
            (should-not (buffer-live-p owner))
            (should-not (buffer-live-p messages))
            (should (eq (selected-window) target))
            (should (eq (window-buffer target) source))
            (should (equal edges (window-edges target)))
            (should (= (window-point target) 15))
            (should (= (length (window-list)) (if maximized 1 2)))
            (should-not (window-dedicated-p target))
            (should-not (window-atom-root target))
            (dolist (parameter '(delete-window agent-chat-prompt-window
                                               agent-chat-history-window))
              (should-not (window-parameter target parameter)))
            (unless maximized
              (should (window-live-p editing))
              (should (eq (window-buffer editing) source)))))))))

(ert-deftest agent-chat-kill-skips-other-conversations-in-history ()
  (agent-chat-native-with-view
    (agent-chat-view-test--with-second
      (let ((second-messages (with-current-buffer second (agent-chat--message-buffer))))
        (agent-chat-kill-test--history prompt second second-messages source)
        (select-window history)
        (kill-current-buffer)
        (should (eq (window-buffer history) source))
        (should (buffer-live-p second))
        (should (buffer-live-p second-messages))
        (should-not (get-buffer-window second))))))

(ert-deftest agent-chat-kill-without-ordinary-history-uses-scratch ()
  (agent-chat-native-with-view
    (agent-chat-view-test--with-second
      (agent-chat-kill-test--history prompt owner messages second)
      (kill-current-buffer)
      (should (window-live-p prompt))
      (should (eq (window-buffer prompt) (get-buffer "*scratch*")))
      (should-not (agent-chat-owner (window-buffer prompt)))
      (should (buffer-live-p second))
      (should-not (get-buffer-window second)))))

(ert-deftest agent-chat-kill-refused-close-preserves-view-and-queue ()
  (dolist (side '(prompt history))
    (agent-chat-native-with-view
      (let ((queue (list (list :draft "Keep queued"))))
        (setq agent-chat--queue queue)
        (select-window (if (eq side 'prompt) prompt history))
        (let ((before (window-state-get nil t)))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
            (should-not (kill-buffer (current-buffer))))
          (should (equal before (window-state-get nil t)))
          (should (buffer-live-p owner))
          (should (buffer-live-p messages))
          (should (eq queue (buffer-local-value 'agent-chat--queue owner))))))))

(ert-deftest agent-chat-kill-replacement-failure-keeps-session-and-view ()
  (agent-chat-native-with-view
    (insert "Keep draft")
    (agent-chat-kill-test--history prompt source)
    (select-window history)
    (let ((before (window-state-get nil t))
          (state (buffer-local-value 'agent-chat--state owner))
          (switch (symbol-function 'switch-to-buffer))
          disconnected)
      (cl-letf (((symbol-function 'switch-to-buffer)
                 (lambda (&rest args)
                   (apply switch args)
                   (error "Injected kill replacement failure")))
                ((symbol-function 'agent-chat--disconnect)
                 (lambda (&rest _) (setq disconnected t))))
        (should (equal '(error "Injected kill replacement failure")
                       (should-error (kill-buffer owner)))))
      (should-not disconnected)
      (should (buffer-live-p owner))
      (should (buffer-live-p messages))
      (should (equal before (window-state-get nil t)))
      (should (eq state (buffer-local-value 'agent-chat--state owner)))
      (should (equal "Keep draft" (with-current-buffer owner (buffer-string)))))))

(ert-deftest agent-chat-kill-hidden-conversation-does-not-change-layout ()
  (agent-chat-native-with-view
    (agent-chat-view-hide prompt)
    (let ((selected (selected-window))
          (windows (mapcar (lambda (window) (cons window (window-buffer window)))
                           (window-list))))
      (should (kill-buffer owner))
      (should-not (buffer-live-p messages))
      (should (eq selected (selected-window)))
      (should (equal windows
                     (mapcar (lambda (window) (cons window (window-buffer window)))
                             (window-list)))))))

(ert-deftest agent-chat-kill-background-conversation-keeps-focus ()
  (agent-chat-native-with-view
    (agent-chat-kill-test--history prompt source)
    (let ((editing (get-buffer-window source)))
      (select-window editing)
      (kill-buffer owner)
      (should (eq (selected-window) editing))
      (should (window-live-p prompt))
      (should (eq (window-buffer prompt) source))
      (should (= 2 (length (window-list)))))))

(ert-deftest agent-chat-kill-releases-every-view-of-the-conversation ()
  (agent-chat-native-with-view
    (let ((other (generate-new-buffer "*agent-chat-kill-other*")))
      (unwind-protect
          (let* ((left (get-buffer-window source))
                 (right prompt))
            (agent-chat-view-show owner left)
            (agent-chat-kill-test--history left other)
            (agent-chat-kill-test--history right source)
            (select-window history)
            (kill-current-buffer)
            (should (= 2 (length (window-list))))
            (should (eq (window-buffer left) other))
            (should (eq (window-buffer history) source))
            (dolist (window (window-list))
              (should-not (window-dedicated-p window))
              (should-not (window-atom-root window))))
        (kill-buffer other)))))

(ert-deftest agent-chat-kill-keeps-other-frame-and-its-window ()
  (skip-unless (display-graphic-p))
  (agent-chat-native-with-view
    (let ((frame (make-frame '((visibility . nil) (width . 100) (height . 40))))
          remote-prompt)
      (unwind-protect
          (progn
            (with-selected-frame frame
              (setq remote-prompt (agent-chat-view-show owner))
              (agent-chat-kill-test--history remote-prompt source))
            (agent-chat-kill-test--history prompt source)
            (select-window history)
            (kill-current-buffer)
            (should (frame-live-p frame))
            (should (= 1 (length (window-list frame 'no-minibuffer))))
            (should (window-live-p remote-prompt))
            (should (eq (window-buffer remote-prompt) source))
            (should (eq (selected-window) history)))
        (when (frame-live-p frame) (delete-frame frame t))))))

(provide 'agent-chat-kill-test)
;;; agent-chat-kill-test.el ends here
