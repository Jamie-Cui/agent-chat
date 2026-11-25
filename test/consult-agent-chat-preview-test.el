;;; consult-agent-chat-preview-test.el --- Native conversation previews -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult)
(require 'consult-agent-chat)
(require 'vertico)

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
      (funcall state 'setup nil)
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
          (funcall state 'setup nil)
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
      (funcall state 'setup nil)
      (funcall state 'preview first)
      (funcall state 'preview nil)
      (funcall state 'exit nil)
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
      (funcall state 'setup nil)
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
          (funcall state 'setup nil)
          (funcall state 'preview first)
          (agent-chat-view-maintain-frame (selected-frame))
          (funcall state 'preview second)
          (agent-chat-view-maintain-frame (selected-frame))
          (funcall state 'preview nil)
          (funcall state 'exit nil))
        (funcall state 'return second)
        (should (eq (current-buffer) second))
        (should (eq (selected-window) (get-buffer-window second)))
        (should (eq (window-buffer origin) source))
        (should (= (length (window-list)) 3))
        (should (window-live-p
                 (window-parameter (selected-window) 'agent-chat-history-window)))
        (should-not (get-buffer-window first))))))

(defun consult-agent-chat-preview-test--pick (finish)
  "Exercise the real picker, ending with FINISH: cancel, session or action.
Only workspace membership and new-session creation are stubbed.  Consult,
Vertico, the command loop, minibuffer and native views remain real.
Keep global minor modes enabled with their hooks in a live Emacs session."
  (consult-agent-chat-preview-test--with-buffers
    ;; A non-first origin catches lost `minibuffer-selected-window' even when
    ;; the input buffer itself survives: Consult's fallback would pick left.
    (select-window (split-window-right))
    (setq target (selected-window))
    (let* ((origin target)
           (configuration (current-window-configuration))
           (source-point (point))
           (source-start (window-start origin))
           (was-vertico vertico-mode)
           (vertico-map (copy-keymap vertico-map))
           (vertico-preselect 'first)
           (vertico-cycle nil)
           (completion-styles '(substring))
           (completion-category-defaults nil)
           (completion-category-overrides nil)
           (consult-preview-key 'any)
           (consult--customize-alist nil)
           (consult--buffer-history nil)
           (buffer-name-history nil)
           (completing-read-function #'completing-read-default)
           (minibuffer-scroll-window origin)
           (minibuffer-setup-hook
            (cons (lambda () (setq minibuffer-scroll-window origin))
                  minibuffer-setup-hook))
           snapshots cancelled created driver-failure)
      ;; Bind keys only in the test's copy, independent of personal Evil maps.
      (define-key vertico-map (kbd "C-n") #'vertico-next)
      (define-key vertico-map (kbd "C-p") #'vertico-previous)
      (define-key vertico-map (kbd "<f8>")
                  (lambda ()
                    (interactive)
                    (let ((unread-command-events nil)
                          (input (current-buffer))
                          (mini (active-minibuffer-window)))
                      (cl-labels
                          ((checkpoint ()
                             (unless (eq input (window-buffer mini))
                               (error "Preview replaced the active minibuffer"))
                             ;; Make preview independent of redisplay timing.
                             (vertico--update)
                             (funcall consult--preview-function)
                             (push
                              (list :index vertico--index
                                    :input (minibuffer-contents-no-properties)
                                    :point (- (point) (minibuffer-prompt-end))
                                    :input-visible (eq input (window-buffer mini))
                                    :input-selected (eq (selected-window) mini)
                                    :origin (eq (minibuffer-selected-window) origin)
                                    :consult-origin (eq (consult--original-window) origin)
                                    :scroll (eq minibuffer-scroll-window origin)
                                    :next (key-binding (kbd "C-n"))
                                    :previous (key-binding (kbd "C-p"))
                                    :shown (agent-chat-owner (window-buffer origin)))
                              snapshots))
                           (move (key)
                             (ert-simulate-command (list (key-binding (kbd key)) 1))
                             (checkpoint)))
                        ;; Contain a failed input invariant before more commands
                        ;; can reach a different buffer.  Report it outside the loop.
                        (condition-case failure
                            (progn
                              (insert "e")
                              (checkpoint)
                              (dolist (key '("C-n" "C-n" "C-p" "C-n")) (move key))
                              (when (eq finish 'session) (move "C-p")))
                          ((error quit) (setq driver-failure failure)))
                        (when driver-failure
                          (set-window-buffer mini input)
                          (select-window mini))
                        (if (or driver-failure (eq finish 'cancel))
                            (abort-recursive-edit)
                          (vertico-exit))))))
      (unwind-protect
          (cl-letf (((symbol-function 'consult-agent-chat-buffer--live-buffers)
                     (lambda () (list first second)))
                    ((symbol-function 'consult-agent-chat-buffer--project-root)
                     (lambda (&rest _) "/tmp/"))
                    ((symbol-function 'agent-chat)
                     (lambda (&rest _)
                       (push (list (current-buffer) (selected-window) (minibuffer-depth))
                             created))))
            (unless was-vertico (vertico-mode 1))
            (ert-simulate-keys (listify-key-sequence (kbd "<f8>"))
              (condition-case nil
                  (consult-agent-chat-buffer)
                (quit (setq cancelled t)))))
        (unless was-vertico (vertico-mode -1)))
      (setq snapshots (nreverse snapshots))
      (should-not driver-failure)
      (should (equal (mapcar (lambda (entry) (plist-get entry :index)) snapshots)
                     (if (eq finish 'session) '(0 1 2 1 2 1) '(0 1 2 1 2))))
      (dolist (entry snapshots)
        (should (equal (plist-get entry :input) "e"))
        (should (= (plist-get entry :point) 1))
        (dolist (property '(:input-visible :input-selected :origin :consult-origin :scroll))
          (should (plist-get entry property)))
        (should (eq (plist-get entry :next) #'vertico-next))
        (should (eq (plist-get entry :previous) #'vertico-previous))
        (should (eq (plist-get entry :shown)
                    (pcase (plist-get entry :index) (0 first) (1 second) (_ nil)))))
      (should (zerop (minibuffer-depth)))
      (should (equal (with-current-buffer first (buffer-string)) "First draft"))
      (should (equal (with-current-buffer second (buffer-string)) "Second draft"))
      (pcase finish
        ('session
         (should-not cancelled)
         (should-not created)
         (should (eq (current-buffer) second))
         (should (eq (selected-window) origin))
         (should (eq (window-buffer origin) second))
         (should (= (length (window-list)) 3)))
        ((or 'cancel 'action)
         (should (eq cancelled (eq finish 'cancel)))
         (should (equal created (and (eq finish 'action) (list (list source origin 0)))))
         (should (eq (selected-window) origin))
         (should (eq (window-buffer origin) source))
         (should (= (window-point origin) source-point))
         (should (= (window-start origin) source-start))
         (should (compare-window-configurations configuration
                                                (current-window-configuration))))))))

(ert-deftest consult-agent-chat-preview-minibuffer-switches-and-cancels ()
  (consult-agent-chat-preview-test--pick 'cancel))

(ert-deftest consult-agent-chat-preview-minibuffer-confirms-session ()
  (consult-agent-chat-preview-test--pick 'session))

(ert-deftest consult-agent-chat-preview-minibuffer-confirms-action ()
  (consult-agent-chat-preview-test--pick 'action))

(provide 'consult-agent-chat-preview-test)
;;; consult-agent-chat-preview-test.el ends here
