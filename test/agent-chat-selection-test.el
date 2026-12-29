;;; agent-chat-selection-test.el --- Choice question regressions -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Exercise the actual Transient keymap against offline ACP requests.

;;; Code:
(require 'agent-chat-core-test)
(require 'agent-chat-mode-line)
(require 'codex-acp)

(defun agent-chat-selection-test-form (&optional id)
  "Build a fresh request with ID and distinct display and wire values."
  (copy-tree
   `((id . ,(or id 42)) (method . "elicitation/create")
     (params (sessionId . "test") (mode . "form") (message . "选择哪种方式？")
             (requestedSchema
              (type . "object") (required . ["strategy"])
              (properties
               (strategy (type . "string") (title . "Strategy")
                         (oneOf . [((const . "conservative") (title . "Small")
                                    (description . "Keep the diff short"))
                                   ((const . "wide") (title . "Broad"))])))))) t))

(defmacro agent-chat-selection-test-with-turn (&rest body)
  "Run BODY in a busy conversation and capture its responses."
  (declare (indent 0) (debug t))
  `(agent-chat--with-test-session
    (let ((transient-show-menu t) (agent-chat-request--auto-queue nil)
          (agent-chat-request--auto-timer nil) responses)
      (setf (agent-chat--session-busy session) t)
      (cl-letf (((symbol-function 'acp-send-response)
                 (lambda (&rest args) (push (plist-get args :response) responses)))
                ((symbol-function 'acp-send-notification) #'ignore)
                ((symbol-function 'input-pending-p) #'ignore))
        (unwind-protect
            (progn ,@body)
          (when (transient-active-prefix 'agent-chat-request--menu)
            (transient--emergency-exit :test-cleanup))
          (agent-chat-request-forget session))))))

(ert-deftest agent-chat-selection-form-negotiate-and-answer-once ()
  (agent-chat-selection-test-with-turn
    (let ((caps (map-nested-elt (agent-chat--initialize-request session)
                                '(:params clientCapabilities elicitation))))
      (should (equal (json-serialize caps) "{\"form\":{}}")))
    (insert "Unfinished draft") (goto-char 3) (undo-boundary)
    (let ((undo buffer-undo-list))
      (agent-chat--incoming-request session (agent-chat-selection-test-form 0))
      (agent-chat--incoming-request session (agent-chat-selection-test-form 0))
      (should (equal "? Question 1" (agent-chat--conversation-status)))
      (should (eq 'waiting (agent-chat-mode-line--status)))
      (agent-chat-request--auto-show)
      (should (transient-active-prefix 'agent-chat-request--menu))
      (transient--show)
      (with-current-buffer transient--buffer-name
        (should (string-search "选择哪种方式？" (buffer-string)))
        (should (string-search "Keep the diff short" (buffer-string))))
      (execute-kbd-macro (kbd "1 q"))
      (should-not responses)
      (should-not (transient-active-prefix))
      (should-not agent-chat-request--auto-timer)
      (execute-kbd-macro (kbd "C-c C-p"))
      (let* ((menu (transient-scope 'agent-chat-request--menu))
             (submit (key-binding (kbd "RET"))))
        (should-not (assoc "!" (plist-get menu :respond)))
        (transient--show)
        (with-current-buffer transient--buffer-name
          (should (string-search "[x] Small" (buffer-string))))
        (execute-kbd-macro (kbd "2 RET"))
        (should (equal responses '(((:request-id . 0)
                                    (:result (action . "accept") (content (strategy . "wide")))))))
        (should-not (agent-chat--session-requests session))
        (should-error (call-interactively submit) :type 'user-error)
        (should (length= responses 1)))
      (should (equal (buffer-string) "Unfinished draft"))
      (should (= (point) 3))
      (should (eq undo buffer-undo-list)))))

(ert-deftest agent-chat-selection-mixed-navigation-bypass-and-decline ()
  (agent-chat-selection-test-with-turn
    (agent-chat--incoming-request session (agent-chat--test-permission 7))
    (agent-chat-requests)
    (should-not (lookup-key transient--transient-map [return]))
    ;; The question arrives after the first popup has installed its keymap.
    (agent-chat--incoming-request session (agent-chat-selection-test-form))
    (execute-kbd-macro (kbd "C-n"))
    (should (agent-chat-selection-p (plist-get (transient-scope) :request)))
    (execute-kbd-macro (kbd "C-p"))
    (should (equal (map-elt (plist-get (transient-scope) :request) 'id) 7))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      (execute-kbd-macro (kbd "!")))
    (should (agent-chat--permission-bypass-p session))
    (should (equal (map-elt (car responses) :request-id) 7))
    (should (length= responses 1))
    (agent-chat--test-update session "_codex/permission_resolved" '(requestId . 42))
    (agent-chat-permissions)
    (execute-kbd-macro (kbd "d"))
    (should (equal (car responses) '((:request-id . 42) (:result (action . "decline")))))
    (agent-chat--incoming-request session (agent-chat-selection-test-form 43))
    (should (length= responses 2))
    (agent-chat-request--auto-show)
    (execute-kbd-macro (kbd "x"))
    (should (equal (car responses) '((:request-id . 43) (:result (action . "cancel")))))))

(ert-deftest agent-chat-selection-multiple-fields-validate-before-sending ()
  (agent-chat-selection-test-with-turn
    (let ((request (agent-chat-selection-test-form)))
      (setf (alist-get 'requestedSchema (alist-get 'params request))
            '((type . "object") (required . ["color" "include" "keep"])
              (properties (color (type . "string") (enum . ["red" "blue"]))
                          (include (type . "array") (minItems . 2) (maxItems . 2)
                                   (items (type . "string") (enum . ["a" "b" "c"])))
                          (keep (type . "boolean")))))
      (agent-chat--incoming-request session request))
    (agent-chat-requests)
    (execute-kbd-macro (kbd "1 3 7"))
    (should-error (agent-chat--respond session 42 'accept) :type 'user-error)
    (should-not responses)
    (execute-kbd-macro (kbd "5 RET"))
    (should (equal (json-serialize (map-elt (car responses) :result))
                   "{\"action\":\"accept\",\"content\":{\"color\":\"red\",\"include\":[\"a\",\"c\"],\"keep\":false}}"))))

(ert-deftest agent-chat-selection-reject-unsupported-and-cancel-stale ()
  (agent-chat-selection-test-with-turn
    (dolist (change '((mode . "url") (requestedSchema . nil)
                      (requestedSchema (type . "object") (properties (text (type . "string"))))
                      (requestedSchema (type . "object") (required . ["missing"])
                                       (properties (flag (type . "boolean"))))))
      (let ((request (agent-chat-selection-test-form)))
        (setf (alist-get (car change) (alist-get 'params request)) (cdr change))
        (agent-chat--incoming-request session request)
        (should (eq -32602 (map-nested-elt (pop responses) '(:error code))))))
    (let ((request (agent-chat-selection-test-form)))
      (setf (alist-get 'sessionId (alist-get 'params request)) "somewhere-else")
      (agent-chat--incoming-request session request)
      (should (equal "cancel" (map-nested-elt (pop responses) '(:result action)))))
    (should-not (agent-chat--session-requests session))
    (agent-chat--incoming-request session (agent-chat-selection-test-form))
    (agent-chat-requests)
    (agent-chat--cancel-turn session)
    (should-not (transient-active-prefix))
    (should-not (agent-chat--session-requests session))
    (should (equal responses '(((:request-id . 42) (:result (action . "cancel"))))))))

(ert-deftest agent-chat-selection-expiry-cleans-up-after-transport-failure ()
  (agent-chat-selection-test-with-turn
    (agent-chat--incoming-request session (agent-chat-selection-test-form))
    (agent-chat-requests)
    (let ((submit (key-binding (kbd "RET"))))
      (cl-letf (((symbol-function 'acp-send-response) (lambda (&rest _) (error "Disconnected"))))
        (agent-chat--process-exited session 'exit 1))
      (should-not (transient-active-prefix))
      (should-not (agent-chat--session-requests session))
      (should-not agent-chat-request--auto-timer)
      (should-error (call-interactively submit) :type 'user-error)
      (should-not responses))))

(ert-deftest agent-chat-selection-optional-arrays-keep-their-minimum ()
  (agent-chat-selection-test-with-turn
    (let ((request (agent-chat-selection-test-form)))
      (setf (alist-get 'requestedSchema (alist-get 'params request))
            '((type . "object") (required . ["yes"])
              (properties (yes (type . "boolean"))
                          (extras (type . "array") (minItems . 2)
                                  (items (anyOf . [((title . "Red") (const . "r"))
                                                   ((title . "Blue") (const . "b"))]))))))
      (agent-chat--incoming-request session request))
    (agent-chat-requests)
    (execute-kbd-macro (kbd "1 3"))
    (should-not (agent-chat-selection-ready-p (plist-get (transient-scope) :request)))
    (execute-kbd-macro (kbd "3 RET"))
    (should (equal '((yes . t)) (map-nested-elt (car responses) '(:result content))))))

(ert-deftest agent-chat-selection-detect-only-explicit-text-options ()
  (dolist (text '("你更喜欢哪一种？\n\n1. 小改\n2. 重写\n"
                  "请选择：\nA、第一项\nB、第二项"
                  "A: 原样保留\nB: 改成表格\n你想选哪个？"
                  "Choose an option:\n1) First\n2) Second"))
    (should (agent-chat-selection-from-text text))
    (let* ((context "  **Details**\r\n\r\n  Some context.")
           (reply (concat context "\r\n \t\r\n" text "\r\n")))
      (should (equal context (agent-chat-selection-context
                              (agent-chat-selection-from-text reply)))))
    (let ((agent-chat-selection-detect-text nil))
      (should-not (agent-chat-selection-from-text text))))
  (dolist (text '("Summary:\n1. First\n2. Second" "Which?\n1.0\n2.0" "Which?\n1. First"
                  "Which?\n1. First\n3. Third" "Which?\nA. First\n2. Second"
                  "Which?\n1. First\n2. Second\nDone." "> Which?\n1. First\n2. Second"
                  "```\nWhich?\n1. First\n2. Second"))
    (should-not (agent-chat-selection-from-text text))))

(ert-deftest agent-chat-selection-text-menu-shows-question-only-once ()
  (agent-chat--with-test-queue
   (let ((transient-show-menu t)
         (text "保留 **说明**。\n\n  另一段。\n\n你更喜欢哪种交互？\nA. 直接复制\nB. 先预览\n"))
     (insert "Start") (agent-chat-submit)
     (agent-chat--test-update session "agent_message_chunk"
                              `(content (type . "text") (text . ,text)))
     (funcall finish '((stopReason . "end_turn")))
     (let ((original (agent-chat--test-history-string))
           (entry (car (last (agent-chat--state-history agent-chat--state)))))
       (should (string-search "你更喜欢哪种交互？" original))
       (unwind-protect
           (progn
             (agent-chat-requests)
             (transient--show)
             (with-current-buffer transient--buffer-name
               (should (string-search "你更喜欢哪种交互？" (buffer-string)))
               (should (string-search "直接复制" (buffer-string)))
               (should (string-search "先预览" (buffer-string))))
             (let ((visible (agent-chat--test-history-string)))
               (should (string-suffix-p "保留 说明。\n\n  另一段。\n" visible))
               (should (equal text (plist-get entry :text)))
               (execute-kbd-macro (kbd "1 q"))
               (should (equal original (agent-chat--test-history-string)))
               (execute-kbd-macro (kbd "C-c C-p"))
               (transient--show)
               (agent-chat--flush-render)
               (should (equal visible (agent-chat--test-history-string))))
             (execute-kbd-macro (kbd "x"))
             (should (equal original (agent-chat--test-history-string)))
             (should (equal sent '("Start"))))
         (when (transient-active-prefix) (transient--emergency-exit :test-cleanup)))))))

(ert-deftest agent-chat-selection-text-visible-until-popup-and-after-window-switch ()
  (agent-chat--with-test-queue
   (let ((transient-show-menu nil))
     (insert "Start") (agent-chat-submit)
     (agent-chat--test-update session "agent_message_chunk"
                              '(content (type . "text") (text . "1. PDF\n2. HTML\nWhich?")))
     (funcall finish '((stopReason . "end_turn")))
     (let ((original (agent-chat--test-history-string)))
       (unwind-protect
           (progn
             (agent-chat-requests)
             (should (equal original (agent-chat--test-history-string)))
             (transient--show)
             (should-not (string-search "PDF" (agent-chat--test-history-string)))
             (with-selected-window (get-buffer-window agent-chat--history-buffer)
               (agent-chat-request--check-window))
             (should-not (transient-active-prefix))
             (should (equal original (agent-chat--test-history-string)))
             (should (assq 'text-choice (agent-chat--session-requests session))))
         (when (transient-active-prefix) (transient--emergency-exit :test-cleanup)))))))

(ert-deftest agent-chat-selection-text-uses-only-marker-and-preserves-draft ()
  (agent-chat--with-test-queue
   ;; Reproduce the explicit GUI Return binding in Evil normal state.
   (use-local-map (copy-keymap (current-local-map)))
   (local-set-key [return] #'agent-chat-submit)
   (insert "Ask me") (agent-chat-submit)
   (insert "Untouched")
   (agent-chat--test-update session "agent_message_chunk"
                            '(content (type . "text") (text . "怎么做？\nA. 小改\nB. /rename ")))
   (should-not (agent-chat--session-requests session))
   (agent-chat--test-update session "agent_message_chunk"
                            '(content (type . "text") (text . "example")))
   (funcall finish '((stopReason . "end_turn")))
   (should (equal "Question 1" (agent-chat--conversation-status t)))
   (unwind-protect
       (progn
         (agent-chat-requests)
         (execute-kbd-macro (kbd "2"))
         (transient--show)
         ;; Only the user's prompt remains, with no empty assistant block.
         (should (string-match-p (rx bos "› Ask me" (* nonl) "\n" eos)
                                 (agent-chat--test-history-string)))
         (with-current-buffer transient--buffer-name
           (should (string-search "Send “B”" (buffer-string))))
         (execute-kbd-macro [return])
         (should (eq (key-binding [return]) #'agent-chat-submit))
         (should (equal sent '("B" "Ask me")))
         (should (string-search "怎么做？" (agent-chat--test-history-string)))
         (should (equal "Untouched" (buffer-string)))
         (should-not (agent-chat--session-requests session)))
     (when (transient-active-prefix) (transient--emergency-exit :test-cleanup)))))

(ert-deftest agent-chat-selection-codex-round-trip-and-withdrawal ()
  "Drive the installed Codex adapter through real ACP handlers and keys."
  (skip-unless (fboundp 'codex-acp--request-user-input))
  (agent-chat--with-test-session
   (let* ((backend (codex-acp--state-create :thread "test" :turn "active" :prompt t))
          (client (agent-chat--session-client session))
          (message '((method . "item/tool/requestUserInput") (id . 70)
                     (params (threadId . "test") (turnId . "active") (itemId . "tool-42")
                             (questions . (((id . "approach") (header . "Approach")
                                            (question . "Choose a format") (isSecret . :false)
                                            (options . (((label . "A")) ((label . "B"))))))))))
          (transient-show-menu t)
          wire)
     (setf (agent-chat--session-busy session) t
           (map-elt client :response-sender) #'codex-acp--response
           (map-elt client :codex-acp-state) backend
           (codex-acp--state-client backend) client
           (agent-chat--session-client session) client)
     (agent-chat--subscribe session)
     (codex-acp--initialize-result backend (map-elt (agent-chat--initialize-request session) :params))
     (unwind-protect
         (cl-letf (((symbol-function 'codex-acp--write)
                    (lambda (_state msg) (push (json-serialize msg) wire))))
           (codex-acp--dispatch backend message)
           (agent-chat-requests)
           (execute-kbd-macro (kbd "2 RET"))
           (should (equal wire '("{\"id\":70,\"result\":{\"answers\":{\"approach\":{\"answers\":[\"B\"]}}}}")))
           (should-not (agent-chat--session-requests session))
           (codex-acp--dispatch backend message)
           (agent-chat-requests)
           (execute-kbd-macro (kbd "1"))
           (codex-acp--notification backend "serverRequest/resolved"
                                    '((threadId . "test") (requestId . 70)))
           (should-not (transient-active-prefix))
           (should-not (agent-chat--session-requests session))
           (should (length= wire 1)))
       (when (transient-active-prefix) (transient--emergency-exit :test-cleanup))
       (setf (agent-chat--session-busy session) nil)))))

(ert-deftest agent-chat-selection-text-dismissal-and-next-turn ()
  (agent-chat--with-test-queue
   (insert "Start") (agent-chat-submit)
   (agent-chat--test-update session "agent_message_chunk"
                            '(content (type . "text") (text . "选哪个？\n1. 甲\n2. 乙")))
   (funcall finish '((stopReason . "end_turn")))
   (should (assq 'text-choice (agent-chat--session-requests session)))
   (insert "My own alternative") (agent-chat-submit)
   (should (equal sent '("My own alternative" "Start")))
   (should-not (agent-chat--session-requests session))
   (should-not agent-chat-request--auto-queue)
   (insert "Queued") (agent-chat-submit)
   (agent-chat--test-update session "agent_message_chunk"
                            '(content (type . "text") (text . "选哪个？\n1. 甲\n2. 乙")))
   (funcall finish '((stopReason . "end_turn")))
   (should-not (agent-chat--session-requests session))))

(ert-deftest agent-chat-selection-delivery-retry-and-synchronous-completion ()
  (agent-chat-selection-test-with-turn
    (agent-chat--incoming-request session (agent-chat-selection-test-form))
    (agent-chat-requests)
    (execute-kbd-macro (kbd "1 q"))
    (cl-letf (((symbol-function 'acp-send-response) (lambda (&rest _) (error "Send failed"))))
      (should-error (agent-chat--respond session 42 'accept)))
    (should (agent-chat--session-requests session))
    (cl-letf (((symbol-function 'acp-send-response)
               (lambda (&rest args)
                 (push (plist-get args :response) responses)
                 (agent-chat--finish-turn session '(:type done :stop-reason "end_turn")))))
      (agent-chat--respond session 42 'accept)
      (should-not (agent-chat--session-requests session))
      (should (length= responses 1))
      (should (equal "conservative" (map-nested-elt (car responses) '(:result content strategy)))))))

(provide 'agent-chat-selection-test)
;;; agent-chat-selection-test.el ends here
