;;; agent-chat-mode-line-test.el --- Global activity indicator -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'agent-chat-mode-line)
(require 'perspective)
(defvar persp-mode)

(defun agent-chat-mode-line-test--conversation (name directory status &optional phase scope)
  "Make a synthetic conversation NAME in DIRECTORY with STATUS, PHASE and SCOPE."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (setq major-mode 'agent-chat-mode
            default-directory directory
            agent-chat--scope (or scope 'directory)
            agent-chat--state (agent-chat--state-create :status status)
            agent-chat--session (agent-chat--session-create
                                 :buffer buffer :cwd directory :phase (or phase 'ready)
                                 :title name)))
    buffer))

(ert-deftest agent-chat-mode-line-test-compact-format-and-faces ()
  (let ((agent-chat-mode-line--spinner-index 0))
    (dolist (case '(([0 0 0 0 nil nil] . "A0")
                    ([3 0 0 0 nil nil] . "A3")
                    ([3 2 0 0 nil nil] . "A3 ⠋2")
                    ([3 1 1 0 nil nil] . "A3 ⠋ ?")
                    ([3 0 0 1 nil nil] . "A3 !")
                    ([7 2 2 2 nil nil] . "A7 ⠋2 ?2 !2")))
      (should (equal (agent-chat-mode-line--build-render (car case)) (cdr case))))
    (let ((value (agent-chat-mode-line--build-render [3 1 1 1 "Details" nil])))
      (should (equal (get-text-property 0 'help-echo value) "Details"))
      (should (eq (get-text-property (string-search "!" value) 'face value)
                  'agent-chat-mode-line-attention-face)))))

(defmacro agent-chat-mode-line-test--with-indicator (&rest body)
  "Run BODY with isolated global indicator state."
  (declare (indent 0) (debug t))
  `(let ((global-mode-string '("" "keep"))
         (agent-chat-mode-line--entry nil)
         (agent-chat-mode-line--installed nil)
         (agent-chat-mode-line--spinner-timer nil)
         (agent-chat-mode-line--spinner-index 0)
         (agent-chat-mode-line-spinner-interval 3600)
         (agent-chat-mode-line-mode nil))
     (unwind-protect
         (progn ,@body)
       (agent-chat-mode-line-mode -1))))

(ert-deftest agent-chat-mode-line-test-global-across-perspectives ()
  (agent-chat-mode-line-test--with-indicator
    (let* ((first (agent-chat-mode-line-test--conversation " *activity-first*" "/tmp/same/" 'running))
           (second (agent-chat-mode-line-test--conversation " *activity-second*" "/ssh:fixture:/different/" 'idle))
           (other (agent-chat-mode-line-test--conversation " *activity-other*" "/tmp/same/" 'failed))
           (history (generate-new-buffer " *activity-history*"))
           (initial-perspective (frame-parameter nil 'persp--curr))
           (persp-mode t)
           (a (make-persp-internal :name "A" :buffers (list first history)))
           (b (make-persp-internal :name "B" :buffers (list first second))))
      (unwind-protect
          (progn
            (with-current-buffer history (setq major-mode 'agent-chat-history-mode))
            (set-frame-parameter nil 'persp--curr a)
            (cl-letf (((symbol-function 'project-current) (lambda (&rest _) (ert-fail "Project lookup")))
                      ((symbol-function 'file-truename) (lambda (&rest _) (ert-fail "Filesystem lookup"))))
              (agent-chat-mode-line-mode 1)
              (dolist (perspective (list a b nil))
                (set-frame-parameter nil 'persp--curr perspective)
                (let ((value (agent-chat-mode-line--render)))
                  (should (equal value " (A3 ⠋ !) "))
                  (dolist (buffer (list first second other))
                    (should (string-search (buffer-name buffer)
                                           (get-text-property 0 'help-echo value))))))
              (let ((persp-mode nil))
                (agent-chat-mode-line--refresh)
                (should (equal (agent-chat-mode-line--render) " (A3 ⠋ !) "))))
            (with-current-buffer first
              (setf (agent-chat--session-permissions agent-chat--session) '((permission)))
              (agent-chat-mode-line--refresh-h))
            (should (equal (agent-chat-mode-line--render) " (A3 ? !) "))
            (should-not agent-chat-mode-line--spinner-timer)
            (kill-buffer first)
            (should (equal (agent-chat-mode-line--render) " (A2 !) ")))
        (set-frame-parameter nil 'persp--curr initial-perspective)
        (dolist (buffer (list first second other history))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest agent-chat-mode-line-test-redisplay-and-spinner-use-cache-only ()
  (agent-chat-mode-line-test--with-indicator
    (setq agent-chat-mode-line--entry (vector 2 1 0 0 "Test" nil))
    (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) (ert-fail "Buffer scan")))
              ((symbol-function 'persp-curr) (lambda (&rest _) (ert-fail "Perspective lookup"))))
      (agent-chat-mode-line--spinner-tick)
      (let ((value (agent-chat-mode-line--render)))
        (should (equal value " (A2 ⠙) "))
        (should (equal (get-text-property 0 'help-echo value) "Test"))
        (should (eq (get-text-property (string-search "⠙" value) 'face value)
                    'agent-chat-mode-line-active-face))))))

(ert-deftest agent-chat-mode-line-test-enable-close-and-disable-cleanup ()
  (agent-chat-mode-line-test--with-indicator
    (let ((buffer (agent-chat-mode-line-test--conversation " *activity-lifecycle*" "/tmp/project-a/" 'running)))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-chat--publish) (lambda () nil)))
            (agent-chat-mode-line-mode 1)
            (agent-chat-mode-line-mode 1)
            (should (= 1 (cl-count 'agent-chat-mode-line--mode-line global-mode-string)))
            (should (timerp agent-chat-mode-line--spinner-timer))
            (with-current-buffer buffer
              (setf (agent-chat--state-status agent-chat--state) 'idle)
              (agent-chat--publish))
            (should-not agent-chat-mode-line--spinner-timer)
            (with-current-buffer buffer (fundamental-mode))
            (should (equal (agent-chat-mode-line--render) " (A0) "))
            (should-not (get-text-property 0 'help-echo (agent-chat-mode-line--render)))
            (with-current-buffer buffer
              (setq major-mode 'agent-chat-mode)
              (run-hooks 'agent-chat-mode-hook))
            (should (equal (agent-chat-mode-line--render) " (A1) "))
            (kill-buffer buffer)
            (should (equal (agent-chat-mode-line--render) " (A0) "))
            (agent-chat-mode-line-mode -1)
            (should (equal global-mode-string '("" "keep")))
            (should-not agent-chat-mode-line--entry)
            (dolist (function agent-chat-mode-line--update-functions)
              (should-not (advice-member-p #'agent-chat-mode-line--refresh-h function)))
            (should-not (memq #'agent-chat-mode-line--refresh-h agent-chat-mode-hook))
            (dolist (hook '(kill-buffer-hook change-major-mode-hook))
              (should-not (memq #'agent-chat-mode-line--leave-buffer-h (symbol-value hook)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'agent-chat-mode-line-test)
;;; agent-chat-mode-line-test.el ends here
