;;; agent-chat-display-action-test.el --- Native display actions -*- lexical-binding: t; no-byte-compile: t; -*-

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
            '(((derived-mode . agent-chat-prompt-mode) display-buffer-in-direction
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
                 (agent-chat-prompt-mode)
                 (agent-chat--attach (agent-chat--state-create) nil "Display test")
                 (insert (if (eq buffer first) "First draft" "Second draft"))))
             ,@body)
         (dolist (buffer (list first second source))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))))))

(ert-deftest agent-chat-display-action-obeys-left-placement ()
  (agent-chat-display-action-test--with-buffers
    (let* ((display-buffer-alist
            '(((derived-mode . agent-chat-prompt-mode) display-buffer-in-direction
               (direction . left) (window . root) (window-width . 0.4))))
           (origin (selected-window))
           (prompt (display-buffer first))
           (edges (window-edges prompt)))
      (with-current-buffer first (agent-chat--redraw))
      (should (eq (selected-window) origin))
      (should (eq (window-buffer origin) source))
      (should (= (nth 2 edges) (car (window-edges origin))))
      (should (<= (abs (- (window-total-width prompt) (* 0.4 (frame-width)))) 1))
      (should (eq (agent-chat-owner (window-buffer (window-prev-sibling prompt))) first)))))

(provide 'agent-chat-display-action-test)
;;; agent-chat-display-action-test.el ends here
