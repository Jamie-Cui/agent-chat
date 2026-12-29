;;; consult-agent-chat-all-test.el --- Global conversation picker -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'consult)
(require 'consult-agent-chat)

(defmacro consult-agent-chat-all-test--buffers (&rest body)
  "Run BODY with two conversations and buffers excluded from the picker."
  (declare (indent 0) (debug t))
  `(let ((first (generate-new-buffer " *all-first*"))
         (second (generate-new-buffer " *all-second*"))
         (history (generate-new-buffer " *all-history*"))
         (queue (generate-new-buffer " *all-queue*"))
         (ordinary (generate-new-buffer " *all-ordinary*")))
     (unwind-protect
         (progn
           (dolist (buffer (list first second))
             (with-current-buffer buffer
               (setq major-mode 'agent-chat-prompt-mode
                     agent-chat--state (agent-chat--state-create))))
           (with-current-buffer history
             (setq major-mode 'agent-chat-view-mode agent-chat--owner first))
           (with-current-buffer queue
             (setq major-mode 'agent-chat-queue-mode agent-chat--queue-owner first))
           ,@body)
       (dolist (buffer (list first second history queue ordinary))
         (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest consult-agent-chat-all-lists-only-conversations-in-mru-order ()
  (consult-agent-chat-all-test--buffers
    (let ((marginalia-annotators '((buffer custom)))
          (source-state (plist-get consult-agent-chat-source :state))
          invoked)
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda (&optional _) (list second history ordinary first queue)))
                ((symbol-function 'project-current)
                 (lambda (&rest _) (ert-fail "The global picker must not discover projects")))
                ((symbol-function 'consult--multi)
                 (lambda (sources &rest options)
                   (setq invoked t)
                   (should (= (length sources) 1))
                   (let ((source (car sources)))
                     (should (equal (mapcar #'cdr (plist-get source :items))
                                    (list second first)))
                     (should (eq (plist-get source :category) 'buffer))
                     (should (eq (plist-get source :state) source-state))
                     (should-not (plist-get source :action))
                     (should (string-match-p
                              "Untitled.*Ready"
                              (funcall (plist-get source :annotate) second))))
                   (should (eq (cadar marginalia-annotators) 'builtin))
                   (should (plist-get options :require-match))
                   (should-not (plist-get options :sort))
                   (should (eq (plist-get options :history) 'consult--buffer-history)))))
        (dolist (command '(consult-agent-chat-buffer consult-agent-chat-buffer-all))
          (setq invoked nil)
          (funcall command)
          (should invoked)))
      (should (equal marginalia-annotators '((buffer custom)))))))

(ert-deftest consult-agent-chat-all-empty-list-is-a-user-error ()
  (consult-agent-chat-all-test--buffers
    (cl-letf (((symbol-function 'buffer-list)
               (lambda (&optional _) (list ordinary history queue)))
              ((symbol-function 'consult--multi)
               (lambda (&rest _) (ert-fail "An empty picker must not open"))))
      (dolist (command '(consult-agent-chat-buffer consult-agent-chat-buffer-all))
        (should-error (funcall command) :type 'user-error)))))

(ert-deftest consult-agent-chat-all-keeps-buffer-identity-after-rename ()
  (consult-agent-chat-all-test--buffers
    (let* (events
           (consult-agent-chat-source
            (append (list :state (lambda ()
                                   (lambda (action candidate)
                                     (push (list action candidate) events))))
                    consult-agent-chat-source)))
      (cl-letf (((symbol-function 'consult--read)
                 (lambda (collection &rest options)
                   (let* ((candidates (funcall collection nil))
                          (chosen (cl-find-if
                                   (lambda (candidate)
                                     (eq second (cdr (get-text-property 0 'multi-category candidate))))
                                   candidates))
                          (selected (funcall (plist-get options :lookup) chosen candidates))
                          (state (plist-get options :state)))
                     (should chosen)
                     (funcall state 'setup nil)
                     (funcall state 'preview selected)
                     (with-current-buffer second (rename-buffer " *all-renamed*" t))
                     (funcall state 'preview nil)
                     (funcall state 'exit nil)
                     (funcall state 'return selected)
                     selected))))
        (consult-agent-chat-buffer-all))
      (should (equal (car events) (list 'return second)))
      (should (member (list 'preview second) events)))))

(ert-deftest consult-agent-chat-all-does-not-resolve-a-reused-buffer-name ()
  (consult-agent-chat-all-test--buffers
    (let* (returned replacement
           (consult-agent-chat-source
            (append (list :state (lambda ()
                                   (lambda (action candidate)
                                     (when (eq action 'return)
                                       (setq returned candidate)))))
                    consult-agent-chat-source)))
      (unwind-protect
          (cl-letf (((symbol-function 'consult--read)
                     (lambda (collection &rest options)
                       (let* ((candidates (funcall collection nil))
                              (chosen (cl-find-if
                                       (lambda (candidate)
                                         (eq second (cdr (get-text-property 0 'multi-category candidate))))
                                       candidates))
                              (selected (funcall (plist-get options :lookup) chosen candidates))
                              (name (buffer-name second)))
                         (should chosen)
                         (kill-buffer second)
                         (setq replacement (generate-new-buffer name))
                         (with-current-buffer replacement (setq major-mode 'agent-chat-prompt-mode))
                         (funcall (plist-get options :state) 'return selected)
                         nil))))
            (consult-agent-chat-buffer-all)
            (should (eq returned second))
            (should-not (buffer-live-p returned))
            (should-not (eq returned replacement)))
        (when (buffer-live-p replacement) (kill-buffer replacement))))))

(provide 'consult-agent-chat-all-test)
;;; consult-agent-chat-all-test.el ends here
