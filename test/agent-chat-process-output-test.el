;;; agent-chat-process-output-test.el --- Process logs are not RPC failures -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Exercise acp.el's raw-stderr envelope separately from request failures.
;;; Code:
(require 'agent-chat-core-test)

(ert-deftest agent-chat-process-output-raw-stderr-is-a-notice ()
  (dolist (text '("[llm-deepseek-api-key] model listing loaded 2 model(s)\n"
                  "warning: catalog fallback\n" "fatal: connection refused\n"))
    (agent-chat--with-test-session
     (insert "Unsent draft")
     (agent-chat--process-diagnostic session (acp-make-error :code -32603 :message text))
     (let ((entry (car (last (agent-chat--state-history agent-chat--state)))))
       (should (eq (plist-get entry :role) 'notice))
       (should (equal (plist-get entry :text) (string-trim-right text))))
     (should (eq (agent-chat--session-phase session) 'ready))
     (should (equal (buffer-string) "Unsent draft")))))

(ert-deftest agent-chat-process-output-structured-errors-remain-errors ()
  (dolist (error-data '(((code . 401) (message . "Authentication failed"))
                         ((code . -32603) (message . "Internal failure") (data . nil))
                         ((code . -32603) (message . "API failure") (type . "api_error"))
                         ((message . "Adapter failed"))
                         "Transport failed"))
    (agent-chat--with-test-session
     (agent-chat--process-diagnostic session error-data)
     (should (eq (plist-get (car (last (agent-chat--state-history agent-chat--state))) :role)
                 'error)))))

(ert-deftest agent-chat-process-output-empty-and-stale-events-are-inert ()
  (agent-chat--with-test-session
   (agent-chat--process-diagnostic session (acp-make-error :code -32603 :message " \n\t"))
   (should-not (agent-chat--state-history agent-chat--state))
   (setf (agent-chat--session-stopped session) t)
   (agent-chat--process-diagnostic session (acp-make-error :code -32603 :message "late log"))
   (agent-chat--process-diagnostic session '((code . 401) (message . "late error")))
   (should-not (agent-chat--state-history agent-chat--state))))

(ert-deftest agent-chat-process-output-request-internal-error-still-fails ()
  (agent-chat--with-test-session
   (let ((error-data (acp-make-error :code -32603 :message "Protocol request failed")))
     (cl-letf (((symbol-function 'acp-send-request)
                (lambda (&rest args)
                  (funcall (plist-get args :on-failure) error-data))))
       (agent-chat--request session '((:method . "session/new")) #'ignore))
     (should (eq (agent-chat--session-phase session) 'failed))
     (should (eq (plist-get (car (last (agent-chat--state-history agent-chat--state))) :role)
                 'error)))))

(ert-deftest agent-chat-process-output-subscription-uses-diagnostic-handler ()
  (agent-chat--with-test-session
   (let (handler)
     (cl-letf (((symbol-function 'acp-subscribe-to-errors)
                (lambda (&rest args) (setq handler (plist-get args :on-error))))
               ((symbol-function 'agent-chat--request) #'ignore))
       (agent-chat--connect session))
     (funcall handler (acp-make-error :code -32603 :message "Catalog loaded\n"))
     (should (eq (plist-get (car (last (agent-chat--state-history agent-chat--state))) :role)
                 'notice)))))

(provide 'agent-chat-process-output-test)
;;; agent-chat-process-output-test.el ends here
