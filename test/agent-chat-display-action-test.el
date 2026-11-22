;;; agent-chat-display-action-test.el --- Optional native display action -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'agent-chat)

(defmacro agent-chat-display-action-test--with-buffers (&rest body)
  "Run BODY with two offline conversations and an ordinary source buffer."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (let ((first (generate-new-buffer " *display-action-first*"))
           (second (generate-new-buffer " *display-action-second*"))
           (source (generate-new-buffer " *display-action-source*"))
           (display-buffer-alist
            '(((derived-mode . agent-chat-mode) agent-chat-display-buffer
               (direction . right) (window . root) (window-width . 0.5))))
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
                 (agent-chat--attach (agent-chat--state-create) nil "Display test")
                 (insert (if (eq buffer first) "First draft" "Second draft"))))
             ,@body)
         (dolist (buffer (list first second source))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))))))

(ert-deftest agent-chat-display-action-reuses-pair-from-source-and-either-pane ()
  (agent-chat-display-action-test--with-buffers
    (let* ((origin (selected-window))
           (prompt (display-buffer first))
           (history (get-buffer-window (buffer-local-value 'agent-chat--history-buffer first))))
      (dolist (from (list origin prompt history))
        (select-window from)
        (should (eq (display-buffer second) prompt))
        (should (eq (selected-window) from))
        (should (= (length (window-list)) 3))
        (should (eq (agent-chat-owner (window-buffer history)) second))
        (display-buffer first))
      (should (equal (with-current-buffer first (buffer-string)) "First draft"))
      (should (equal (with-current-buffer second (buffer-string)) "Second draft")))))

(ert-deftest agent-chat-display-action-prefers-the-target-conversation ()
  (agent-chat-display-action-test--with-buffers
    (let* ((origin (selected-window))
           (target (display-buffer first))
           (other (agent-chat-view-show second origin)))
      (select-window other)
      (should (eq (display-buffer first) target))
      (should (eq (selected-window) other))
      (should (eq (window-buffer other) second))
      (should (= (length (window-list)) 4)))))

(ert-deftest agent-chat-display-action-obeys-left-placement ()
  (agent-chat-display-action-test--with-buffers
    (let* ((display-buffer-alist
            '(((derived-mode . agent-chat-mode) agent-chat-display-buffer
               (direction . left) (window . root) (window-width . 0.4))))
           (origin (selected-window))
           (prompt (display-buffer first))
           (history (get-buffer-window (buffer-local-value 'agent-chat--history-buffer first)))
           (edges (window-edges prompt)))
      (should (eq (selected-window) origin))
      (should (eq (window-buffer origin) source))
      (should (= (nth 2 edges) (car (window-edges origin))))
      (should (<= (abs (- (window-total-width prompt) (* 0.4 (frame-width)))) 1))
      (should (eq (window-atom-root prompt) (window-parent history)))
      ;; Changing the requested placement must not move an existing view.
      (let ((display-buffer-alist
             '(((derived-mode . agent-chat-mode) agent-chat-display-buffer
                (direction . right) (window . root) (window-width . 0.5)))))
        (should (eq (display-buffer second) prompt))
        (should (equal (window-edges prompt) edges))))))

(provide 'agent-chat-display-action-test)
;;; agent-chat-display-action-test.el ends here
