;;; agent-chat-view-swap-test.el --- Complete view exchange -*- lexical-binding: t; -*-

(require 'agent-chat-view-test)

(ert-deftest agent-chat-view-swap-preserves-reading-and-session-state ()
  (dolist (side '(prompt history))
    (agent-chat-native-with-view
      (agent-chat-native-fill owner)
      (insert "Draft to preserve")
      (let ((state agent-chat--state)
            (queue (list (list :draft "Queued")))
            (editing (get-buffer-window source)))
        (setq agent-chat--queue queue)
        (with-current-buffer messages (setq agent-chat--history-follow nil))
        (with-current-buffer source
          (insert (make-string 100 ?x)))
        (set-window-point editing 7)
        (set-window-start editing 3 t)
        (set-window-point prompt 4)
        (set-window-point history 20)
        (set-window-start history 10 t)
        (set-window-hscroll history 2)
        (select-window (if (eq side 'prompt) prompt history))
        (agent-chat-view-swap (selected-window) editing t)
        (agent-chat-view-maintain-frame (selected-frame))
        (should (eq (window-buffer prompt) source))
        (should (= 7 (window-point prompt)))
        (should (= 3 (window-start prompt)))
        (should (eq (window-buffer editing) owner))
        (should (= 4 (window-point editing)))
        (let ((reading (get-buffer-window messages)))
          (should (= 20 (window-point reading)))
          (should (= 10 (window-start reading)))
          (should (= 2 (window-hscroll reading)))
          (should (eq (selected-window)
                      (if (eq side 'prompt) editing reading))))
        (with-current-buffer owner
          (should (eq state agent-chat--state))
          (should (eq queue agent-chat--queue))
          (should (equal (buffer-string) "Draft to preserve")))))))

(ert-deftest agent-chat-view-swap-two-conversations ()
  (agent-chat-native-with-view
    (agent-chat-view-test--with-second
      (let* ((left (agent-chat-view-show second (get-buffer-window source)))
             (other-history (window-parameter left 'agent-chat-history-window)))
        (select-window history)
        (agent-chat-view-swap history other-history t)
        (agent-chat-view-maintain-frame (selected-frame))
        (should (= 4 (length (window-list))))
        (should (eq (window-buffer left) owner))
        (should (eq (window-buffer prompt) second))
        (should (eq (window-buffer (selected-window)) messages))
        (dolist (draft (list left prompt))
          (let ((reading (window-parameter draft 'agent-chat-history-window)))
            (should (eq (agent-chat-owner (window-buffer reading)) (window-buffer draft)))
            (should (eq (window-atom-root reading) (window-parent draft)))))))))

(ert-deftest agent-chat-view-swap-failure-restores-both-views ()
  (agent-chat-native-with-view
    ;; The initial batch frame reserves its minibuffer on the first restore.
    (set-window-configuration (current-window-configuration))
    (agent-chat-view-test--with-second
      (let ((left (agent-chat-view-show second (get-buffer-window source))))
        (select-window history)
        (let ((before (window-state-get nil t))
              (selected (selected-window)))
          (cl-letf (((symbol-function 'agent-chat--redraw)
                     (lambda () (error "Injected exchange failure"))))
            (should (equal '(error "Injected exchange failure")
                           (should-error (agent-chat-view-swap history left t)))))
          (should (equal before (window-state-get nil t)))
          (should (eq selected (selected-window)))
          (should (eq (window-parameter prompt 'agent-chat-history-window) history))
          (should (eq (window-parameter history 'agent-chat-prompt-window) prompt)))))))

(ert-deftest agent-chat-view-swap-respects-other-dedication ()
  (agent-chat-native-with-view
    (let ((editing (get-buffer-window source)))
      (set-window-dedicated-p editing t)
      (let ((before (window-state-get nil t)))
        (should-error (agent-chat-view-swap prompt editing t) :type 'user-error)
        (should (equal before (window-state-get nil t)))))))

(provide 'agent-chat-view-swap-test)
;;; agent-chat-view-swap-test.el ends here
