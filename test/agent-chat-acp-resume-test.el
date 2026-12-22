;;; agent-chat-acp-resume-test.el --- ACP resume without replay -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Synthetic ACP peers only: no agent process, credentials or saved sessions.
;;; Code:
(require 'agent-chat-core-test)
(require 'agent-chat-menu-test)

(ert-deftest agent-chat-acp-resume-capability-matrix ()
  (dolist (case `((nil nil)
                  (((loadSession . :false)) nil)
                  (((loadSession . t)) load)
                  (((sessionCapabilities . ((resume . nil)))) resume)
                  (((sessionCapabilities . ((resume . ,(make-hash-table))))) resume)
                  (((loadSession . :false) (sessionCapabilities . ((resume . nil)))) resume)
                  (((loadSession . t) (sessionCapabilities . ((resume . nil)))) load)))
    (let ((session (agent-chat--session-create :capabilities (car case))))
      (should (eq (agent-chat--restore-method session) (cadr case))))))

(ert-deftest agent-chat-acp-resume-request-restores-config-without-history ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session)
         '((sessionCapabilities . ((resume . nil)))))
   (insert "Unsent draft")
   (agent-chat--append agent-chat--state 'assistant "Unrelated old conversation")
   (let ((options [((id . "model") (type . "select") (category . "model")
                    (currentValue . "test-model")
                    (options . [((name . "Test") (value . "test-model"))]))])
         request (publications 0))
     (cl-letf (((symbol-function 'agent-chat--request)
                (lambda (_session value success &rest _)
                  (setq request value)
                  (should-not (agent-chat--session-replaying session))
                  (should-not (agent-chat--state-history agent-chat--state))
                  ;; DSH returns only configOptions, without sessionId.
                  (funcall success `((configOptions . ,options)))))
               ((symbol-function 'agent-chat--publish)
                (lambda () (cl-incf publications))))
       (agent-chat--load-session session "saved"))
     (should (equal (map-elt request :method) "session/resume"))
     (should (equal (map-nested-elt request '(:params sessionId)) "saved"))
     (should (equal (map-nested-elt request '(:params cwd))
                    (directory-file-name (expand-file-name default-directory))))
     (should (equal (map-nested-elt request '(:params mcpServers)) []))
     (should (equal (agent-chat--session-config-options session) options))
     (should (equal (agent-chat--session-id session) "saved"))
     (should (eq (agent-chat--session-phase session) 'ready))
     (should-not (agent-chat--session-replaying session))
     (should (= publications 1))
     (should (equal (buffer-string) "Unsent draft"))
     (let ((history (agent-chat--state-history agent-chat--state)))
       (should (= (length history) 1))
       (should (eq (plist-get (car history) :role) 'notice))
       (should (string-match-p "not replayed" (plist-get (car history) :text)))))))

(ert-deftest agent-chat-acp-resume-prefers-load-with-replay ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session)
         '((loadSession . t) (sessionCapabilities . ((resume . nil)))))
   (cl-letf (((symbol-function 'agent-chat--request)
              (lambda (_session request success &rest _)
                (should (equal (map-elt request :method) "session/load"))
                (should (agent-chat--session-replaying session))
                (agent-chat--notification
                 session '((method . "session/update")
                           (params . ((sessionId . "saved")
                                      (update . ((sessionUpdate . "agent_message_chunk")
                                                 (content . ((type . "text") (text . "Past answer")))))))))
                (funcall success nil))))
     (agent-chat--load-session session "saved"))
   (should (equal (mapcar (lambda (entry) (plist-get entry :text))
                         (agent-chat--state-history agent-chat--state))
                  '("Past answer")))
   (should-not (agent-chat--session-replaying session))))

(ert-deftest agent-chat-acp-resume-unsupported-does-not-send ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session) '((loadSession . :false)))
   (cl-letf (((symbol-function 'agent-chat--request)
              (lambda (&rest _) (ert-fail "No restore capability"))))
     (agent-chat--load-session session "saved"))
   (should (eq (agent-chat--session-phase session) 'failed))
   (should-not (agent-chat--session-id session))
   (should (equal (plist-get (agent-chat--retry-load-startup session) :id) "saved"))))

(ert-deftest agent-chat-acp-resume-rejects-mismatched-response-id ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session) '((sessionCapabilities . ((resume . nil)))))
   (cl-letf (((symbol-function 'agent-chat--request)
              (lambda (_session _request success &rest _)
                (funcall success '((sessionId . "other"))))))
     (agent-chat--load-session session "saved"))
   (should (eq (agent-chat--session-phase session) 'failed))
   (should-not (agent-chat--session-id session))
   (should-not (agent-chat--session-replaying session))))

(ert-deftest agent-chat-acp-resume-startup-handshake-capabilities ()
  (dolist (capabilities '(nil
                          ((loadSession . :false) (sessionCapabilities . ((list . nil))))
                          ((sessionCapabilities . ((resume . nil) (list . nil))))
                          ((sessionCapabilities . ((resume . nil))))
                          ((loadSession . t) (sessionCapabilities . ((list . nil))))))
    (agent-chat--with-test-session
     (setf (agent-chat--session-id session) nil
           (agent-chat--session-startup session) '(:action select))
     (let (selected)
       (cl-letf (((symbol-function 'acp-send-request)
                  (lambda (&rest args)
                    (should (equal (map-elt (plist-get args :request) :method) "initialize"))
                    (funcall (plist-get args :on-success)
                             `((protocolVersion . 1) (agentCapabilities . ,capabilities)))))
                 ((symbol-function 'agent-chat--list-history)
                  (lambda (_session cursor include-new &rest _)
                    (should-not cursor)
                    (should include-new)
                    (setq selected 'history)))
                 ((symbol-function 'agent-chat--new-session)
                  (lambda (_) (setq selected 'new))))
         (agent-chat--connect session))
       (should (eq selected (if (agent-chat--restore-method session) 'history 'new)))))))

(ert-deftest agent-chat-acp-resume-history-without-list-accepts-id ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-capabilities session) '((sessionCapabilities . ((resume . nil)))))
   (let (selected)
     (cl-letf (((symbol-function 'agent-chat--select-session)
                (lambda (same sessions &optional include-new)
                  (should (eq same session))
                  (should-not sessions)
                  (should-not include-new)
                  (setq selected t))))
       (agent-chat--list-history session))
     (should selected))))

(ert-deftest agent-chat-acp-resume-history-failed-list-retains-id-fallback ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-capabilities session)
         '((sessionCapabilities . ((resume . nil) (list . nil)))))
   (let ((partial '(((sessionId . "saved")))) selected)
     (cl-letf (((symbol-function 'agent-chat--request)
                (lambda (_session _request _success failure &rest _)
                  (should failure)
                  (funcall failure '((message . "List unavailable")))))
               ((symbol-function 'agent-chat--select-session)
                (lambda (_session sessions &optional include-new)
                  (should-not include-new)
                  (setq selected sessions))))
       (agent-chat--list-history session "page-2" nil partial))
     (should (equal selected partial)))))

(ert-deftest agent-chat-acp-resume-failed-recovery-stays-on-backend ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-agent session) 'dsh
         (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session) '((sessionCapabilities . ((resume . nil)))))
   (setq agent-chat--client-maker-override :external)
   (insert "Keep my draft")
   (let ((agent-chat-agents '((dsh :name "DSH" :command ("never-run-dsh"))))
         (owner (current-buffer)) (locked t) methods)
     (cl-letf (((symbol-function 'acp-send-request)
                (lambda (&rest args)
                  (let* ((request (plist-get args :request))
                         (method (map-elt request :method))
                         (success (plist-get args :on-success)))
                    (push method methods)
                    (pcase method
                      ("initialize"
                       (funcall success '((protocolVersion . 1)
                                          (agentCapabilities . ((sessionCapabilities . ((resume . nil))))))))
                      ("session/resume"
                       (should (equal (map-nested-elt request '(:params sessionId)) "saved"))
                       (if locked
                           (funcall (plist-get args :on-failure) '((message . "Session is active")))
                         (funcall success nil)))
                      (_ (ert-fail method))))))
               ((symbol-function 'acp-shutdown) #'ignore)
               ((symbol-function 'agent-chat--workspace-buffer) (lambda (&rest _) owner))
               ((symbol-function 'agent-chat--load-native-codex-session)
                (lambda (&rest _) (ert-fail "DSH must not switch to Codex"))))
       (agent-chat--load-session session "saved")
       (should (eq (agent-chat--session-phase session) 'failed))
       ;; Reopening a failed external session must use its own ACP backend.
       (agent-chat 'dsh default-directory)
       (should (eq (agent-chat--session-phase agent-chat--session) 'failed))
       (should (equal (plist-get (agent-chat--retry-load-startup agent-chat--session) :id) "saved"))
       (setq locked nil)
       (agent-chat-reconnect)
       (should (eq (agent-chat--session-phase agent-chat--session) 'ready))
       (should (eq (agent-chat--session-agent agent-chat--session) 'dsh))
       (should (equal (agent-chat--session-id agent-chat--session) "saved"))
       (should (equal (buffer-string) "Keep my draft"))
       (should (equal (reverse methods)
                      '("session/resume" "initialize" "session/resume" "initialize" "session/resume")))))))

(ert-deftest agent-chat-reconnect-disconnected-restores-same-id ()
  (dolist (method '("session/load" "session/resume"))
    (agent-chat--with-test-session
     (let ((caps (if (equal method "session/load") '((loadSession . t))
                   '((sessionCapabilities . ((resume . nil))))))
           (fail t) calls)
       (setf (agent-chat--session-startup session) '(:action new))
       (setq agent-chat--client-maker-override
             (lambda (owner) (acp-make-client :context-buffer owner :command "test-agent")))
       (insert "My draft")
       (agent-chat--append agent-chat--state 'assistant "Local history")
       (agent-chat--process-exited session 'signal 9)
       (should (eq (agent-chat--session-phase session) 'disconnected))
       (should (string-match-p "reconnect to the same session"
                               (error-message-string (should-error (agent-chat-submit)
                                                                   :type 'user-error))))
       (cl-letf (((symbol-function 'acp-shutdown) #'ignore)
                 ((symbol-function 'acp-send-request)
                  (lambda (&rest args)
                    (let* ((request (plist-get args :request))
                           (rpc (map-elt request :method))
                           (success (plist-get args :on-success)))
                      (push rpc calls)
                      (cond
                       ((equal rpc "initialize")
                        (funcall success `((protocolVersion . 1) (agentCapabilities . ,caps))))
                       ((equal rpc method)
                        (should (equal (map-nested-elt request '(:params sessionId)) "test"))
                        (when (equal rpc "session/load")
                          (agent-chat--test-update agent-chat--session "agent_message_chunk"
                                                   '(content (type . "text") (text . "Saved history"))))
                        (if fail
                            (funcall (plist-get args :on-failure) '((message . "Busy")))
                          (funcall success '((sessionId . "test")))))
                       (t (ert-fail rpc)))))))
         (agent-chat-reconnect)
         (should (eq (agent-chat--session-phase agent-chat--session) 'failed))
         (should (equal (mapcar (lambda (entry) (plist-get entry :text))
                                (agent-chat--state-history agent-chat--state))
                        '("Local history" "Agent process exited (signal 9)" "Busy")))
         (setq fail nil)
         (agent-chat-reconnect)
         (should (equal (reverse calls) (list "initialize" method "initialize" method)))
         (should (eq (agent-chat--session-phase agent-chat--session) 'ready))
         (should (equal (agent-chat--session-id agent-chat--session) "test"))
         (should (equal (buffer-string) "My draft"))
         (let ((history (agent-chat--state-history agent-chat--state)))
           (if (equal method "session/load")
               (should (equal (mapcar (lambda (entry) (plist-get entry :text)) history)
                              '("Saved history")))
             (should (equal (plist-get (car history) :text) "Local history")))))))))

(ert-deftest agent-chat-reconnect-keeps-live-session-without-restore-or-id ()
  (agent-chat--with-test-session
   (dolist (id '("test" nil ""))
     (setf (agent-chat--session-id session) id
           (agent-chat--session-capabilities session) (unless (equal id "test") '((loadSession . t))))
     (insert "/reconnect")
     (should-error (agent-chat-submit) :type 'user-error)
     (should (equal (buffer-string) "/reconnect"))
     (should (eq agent-chat--session session))
     (should-not (agent-chat--session-stopped session))
     (erase-buffer))))

(ert-deftest agent-chat-reconnect-pending-load-survives-process-exit ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-phase session) 'disconnected
         (agent-chat--session-startup session) '(:action load :id "saved" :reconnect t))
   (should (equal (agent-chat--reconnect-startup session)
                  (agent-chat--session-startup session)))
   (setf (agent-chat--session-startup session) '(:action fork :id "parent"))
   (should-error (agent-chat-reconnect) :type 'user-error)))

(ert-deftest agent-chat-reconnect-menu-on-disconnected-session ()
  (agent-chat-native-with-view
    (let ((session (agent-chat-conversation-test-session owner)))
      (setf (agent-chat--session-phase session) 'disconnected)
      (select-window history)
      (agent-chat-menu-test-with-menu
        (should-not (oref (agent-chat-menu-test-suffix "r") inapt))
        (transient--show)
        (with-current-buffer transient--buffer-name
          (should (string-search "Reconnect (same session)" (buffer-string)))))
      (setf (agent-chat--session-id session) nil)
      (agent-chat-menu-test-with-menu
        (should (oref (agent-chat-menu-test-suffix "r") inapt))))))

(ert-deftest agent-chat-reconnect-login-retries-load ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-phase session) 'failed
         (agent-chat--session-capabilities session) '((loadSession . t))
         (agent-chat--session-auth-methods session) [((id . "login") (name . "Login"))]
         (agent-chat--session-startup session) '(:action load :id "saved" :reconnect t))
   (let (calls)
     (cl-letf (((symbol-function 'completing-read) (lambda (_ choices &rest _) (caar choices)))
               ((symbol-function 'agent-chat--request)
                (lambda (_session request success &rest _)
                  (push (map-elt request :method) calls)
                  (funcall success nil))))
       (agent-chat-authenticate)
       (should (equal (reverse calls) '("authenticate" "session/load")))
       (should (equal (agent-chat--session-id session) "saved"))))))

(ert-deftest agent-chat-acp-resume-does-not-enable-fork ()
  (dolist (case '((((sessionCapabilities . ((resume . nil) (fork . nil)))) nil)
                  (((loadSession . :false) (sessionCapabilities . ((resume . nil) (fork . nil)))) nil)
                  (((loadSession . t) (sessionCapabilities . ((resume . nil) (fork . nil)))) t)))
    (let ((session (agent-chat--session-create :capabilities (car case))))
      (should (eq (not (null (agent-chat--fork-supported-p session))) (cadr case))))))

(ert-deftest agent-chat-acp-resume-picker-accepts-unlisted-id ()
  (agent-chat--with-test-session
   (setf (agent-chat--session-id session) nil
         (agent-chat--session-capabilities session)
         '((sessionCapabilities . ((resume . nil) (list . nil)))))
   (insert "Picker draft")
   (let (callback methods)
     (cl-letf (((symbol-function 'agent-chat--request)
                (lambda (_session request success &rest _)
                  (let ((method (map-elt request :method)))
                    (push method methods)
                    (pcase method
                      ("session/list" (funcall success '((sessions . []))))
                      ("session/resume"
                       (should (equal (map-nested-elt request '(:params sessionId)) "typed"))
                       (funcall success nil))
                      (_ (ert-fail method))))))
               ((symbol-function 'run-at-time)
                (lambda (_time _repeat fn &rest _) (setq callback fn)))
               ((symbol-function 'completing-read)
                (lambda (_prompt _table _predicate require-match &rest _)
                  (should-not require-match)
                  "  typed  ")))
       (agent-chat--list-history session)
       (should (eq (agent-chat--session-phase session) 'selecting))
       (funcall callback))
     (should (equal (reverse methods) '("session/list" "session/resume")))
     (should (equal (agent-chat--session-id session) "typed"))
     (should (eq (agent-chat--session-phase session) 'ready))
     (should (equal (buffer-string) "Picker draft")))))

(ert-deftest agent-chat-acp-resume-menu-keeps-history-and-retry-without-fork ()
  (dolist (pane '(prompt history))
    (agent-chat-native-with-view
      (let ((session (agent-chat-conversation-test-session owner)))
        (setf (agent-chat--session-capabilities session)
              '((sessionCapabilities . ((resume . nil) (list . nil))))
              (agent-chat--session-startup session) '(:action load :id "saved")
              (agent-chat--session-id session) nil
              (agent-chat--session-phase session) 'failed)
        (select-window (if (eq pane 'prompt) prompt history))
        (agent-chat-menu-test-with-menu
          (should-not (oref (agent-chat-menu-test-suffix "l") inapt))
          (should (oref (agent-chat-menu-test-suffix "f") inapt))
          (should-not (oref (agent-chat-menu-test-suffix "r") inapt))
          (transient--show)
          (with-current-buffer transient--buffer-name
            (should (string-search "Retry same session" (buffer-string)))))))))

(provide 'agent-chat-acp-resume-test)
;;; agent-chat-acp-resume-test.el ends here
