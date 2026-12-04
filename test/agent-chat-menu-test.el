;;; agent-chat-menu-test.el --- Conversation menu state -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Exercise real Transient suffix state in synthetic conversations.
;;; Code:
(require 'agent-chat-conversation-test)

(defun agent-chat-menu-test-suffix (key)
  "Return the active suffix for KEY, including disabled suffixes."
  (or (seq-find (lambda (suffix) (equal (oref suffix key) key)) transient--suffixes)
      (ert-fail (format "Missing menu key: %s" key))))

(defmacro agent-chat-menu-test-with-menu (&rest body)
  "Open the conversation menu, run BODY, and release Transient state."
  (declare (indent 0) (debug t))
  `(let ((transient-show-menu t))
     (unwind-protect
         (progn (agent-chat-help) ,@body)
       (when (transient-active-prefix 'agent-chat-help)
         (transient--emergency-exit :menu-test-finished)))))

(ert-deftest agent-chat-menu-state-from-either-pane ()
  (dolist (pane '(prompt history))
    (dolist (busy '(nil t))
      (agent-chat-native-with-view
        (let ((session (agent-chat-conversation-test-session owner)))
          (setf (agent-chat--session-busy session) busy
                (agent-chat--session-config-options session)
                '(((id . "model") (category . "model") (type . "select")
                   (currentValue . "test-model")
                   (options . [((value . "test-model") (name . "Test model"))]))
                  ((id . "mode") (category . "mode") (type . "select")
                   (currentValue . "ask")
                   (options . [((value . "ask") (name . "Ask"))])))
                (agent-chat--session-permissions session) '((1 . pending)))
          (setq agent-chat--permission-bypass-session session
                agent-chat--queue (list (list :id 1 :draft "Queued draft"))
                agent-chat--queue-paused "Interrupted")
          (insert "Unsent draft")
          (select-window (if (eq pane 'prompt) prompt history))
          (let ((origin (selected-window)))
            (agent-chat-menu-test-with-menu
              (should (eq origin (selected-window)))
              (should (equal (transient-scope 'agent-chat-help) (cons owner session)))
              (dolist (key '("m" "o" "p"))
                (should (eq (not (null (oref (agent-chat-menu-test-suffix key) inapt))) busy)))
              (dolist (key '("P" "!" "f"))
                (should-not (oref (agent-chat-menu-test-suffix key) inapt)))
              (should (eq (not (null (oref (agent-chat-menu-test-suffix "s") inapt))) busy))
              (transient--show)
              (with-current-buffer transient--buffer-name
                (dolist (label '("Model: Test model" "Mode: Ask" "Bypass: ON"
                                 "Pending approvals: 1" "Queued: 1 (paused)"))
                  (should (string-search label (buffer-string)))))
              (should (equal (with-current-buffer owner (buffer-string)) "Unsent draft")))))))))

(ert-deftest agent-chat-menu-disabled-controls-and-bypass-recovery ()
  (agent-chat-native-with-view
    (let ((session (agent-chat-conversation-test-session owner)))
      (agent-chat-menu-test-with-menu
        (dolist (key '("c" "m" "o" "p" "P" "w" "$" "z" "u"))
          (should (oref (agent-chat-menu-test-suffix key) inapt))))
      (setq agent-chat--queue (list (list :id 1 :draft "Pending")))
      ;; An idle queue can send its head explicitly, until cancellation starts.
      (agent-chat-menu-test-with-menu
        (should-not (oref (agent-chat-menu-test-suffix "s") inapt)))
      (setq agent-chat--queue-paused "Interrupted")
      (setf (agent-chat--session-cancelling session) t)
      (agent-chat-menu-test-with-menu
        (should (oref (agent-chat-menu-test-suffix "s") inapt))
        (should (oref (agent-chat-menu-test-suffix "!") inapt)))
      ;; Once enabled, bypass must remain switchable off even during recovery.
      (setq agent-chat--permission-bypass-session session)
      (setf (agent-chat--session-phase session) 'failed)
      (agent-chat-menu-test-with-menu
        (should-not (oref (agent-chat-menu-test-suffix "!") inapt))
        (should (oref (agent-chat-menu-test-suffix "s") inapt))))))

(ert-deftest agent-chat-menu-continue-available-after-cancellation-with-empty-queue ()
  (agent-chat-native-with-view
    (let ((session (agent-chat-conversation-test-session owner)))
      (setf (agent-chat--state-status agent-chat--state) 'cancelled
            (agent-chat--session-busy session) t
            (agent-chat--session-cancelling session) t)
      (select-window history)
      (agent-chat-menu-test-with-menu
        (should (oref (agent-chat-menu-test-suffix "c") inapt)))
      (agent-chat--finish-turn session '(:type done :stop-reason "cancelled"))
      (agent-chat-menu-test-with-menu
        (should-not (oref (agent-chat-menu-test-suffix "c") inapt))
        (should (oref (agent-chat-menu-test-suffix "s") inactive))
        (transient--show)
        (with-current-buffer transient--buffer-name
          (should-not (string-search "Steer / send next" (buffer-string))))))))

(ert-deftest agent-chat-menu-legacy-mode-stays-distinct-from-bypass ()
  (agent-chat-native-with-view
    (let ((session (agent-chat-conversation-test-session owner)))
      (setf (agent-chat--session-model session)
            '((currentModelId . "legacy-model")
              (availableModels . [((modelId . "legacy-model") (name . "Legacy model"))]))
            (agent-chat--session-mode session)
            '((currentModeId . "ask")
              (availableModes . [((id . "ask") (name . "Ask first"))])))
      (setq agent-chat--permission-bypass-session session)
      (should (equal (agent-chat--permission-mode-label session) "Bypass (session)"))
      (should (equal (agent-chat--permission-mode-label session t) "Ask first"))
      (agent-chat-menu-test-with-menu
        (should-not (oref (agent-chat-menu-test-suffix "m") inapt))
        (should-not (oref (agent-chat-menu-test-suffix "p") inapt))
        (transient--show)
        (with-current-buffer transient--buffer-name
          (should (string-search "Mode: Ask first" (buffer-string))))))))

(provide 'agent-chat-menu-test)
;;; agent-chat-menu-test.el ends here
