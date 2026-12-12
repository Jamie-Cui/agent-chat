;;; consult-agent-chat-workspace-test.el --- Flat conversation list -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'consult)
(require 'consult-agent-chat)

(ert-deftest consult-agent-chat-workspace-labels-and-column-alignment ()
  (let ((cases '(("/work/pti/" "work/pti") ("/work/pti" "work/pti")
                 ("/paper/pti/" "paper/pti") ("/资料/" "资料")
                 (nil "ni-zh") ("/" "/")))
        buffers)
    (unwind-protect
        (progn
          (dolist (entry cases)
            (let ((buffer (generate-new-buffer " *consult-workspace*")))
              (push buffer buffers)
              (with-current-buffer buffer
                (setq default-directory "/tmp/ni-zh/"
                      agent-chat--session (agent-chat--session-create :cwd (car entry))))))
          (setq buffers (nreverse buffers))
          (cl-letf (((symbol-function 'consult-agent-chat-buffer--live-buffers)
                     (lambda () buffers))
                    ((symbol-function 'consult--multi)
                     (lambda (sources &rest options)
                       (should (= 1 (length sources)))
                       (should-not (plist-get options :group))
                       (let* ((source (car sources))
                              (annotate (plist-get source :annotate)))
                         (should (equal (mapcar #'cdr (plist-get source :items)) buffers))
                         (cl-mapc
                          (lambda (buffer entry)
                            (let* ((annotation (funcall annotate buffer))
                                   (start (string-search "Untitled" annotation)))
                              (should (equal (string-trim-right (substring annotation 0 start))
                                             (cadr entry)))
                              (should (= 11 (string-width (substring annotation 0 start))))))
                          buffers cases)))))
            (consult-agent-chat-buffer)))
      (mapc #'kill-buffer buffers))))

(ert-deftest consult-agent-chat-workspace-labels-distinguish-deeper-and-remote-paths ()
  (dolist (case '((("/one/work/pti" "/two/work/pti") ("one/work/pti" "two/work/pti"))
                  (("/work/pti" "/ssh:u@fixture:/work/pti") ("/work/pti" "/ssh:u@fixture:/work/pti"))
                  (("/ssh:u@fixture:/work/pti") ("pti"))))
    (pcase-let ((`(,directories ,labels) case))
      (should (equal (mapcar (lambda (directory)
                               (consult-agent-chat-buffer--workspace-label directory directories))
                             directories)
                     labels)))))

(ert-deftest consult-agent-chat-workspace-aligns-after-a-40-column-buffer-name ()
  (let ((buffers (mapcar #'generate-new-buffer
                         (list (make-string 32 ?a) (make-string 40 ?b)))))
    (unwind-protect
        (cl-letf (((symbol-function 'consult-agent-chat-buffer--live-buffers)
                   (lambda () buffers))
                  ((symbol-function 'consult--read)
                   (lambda (table &rest options)
                     (let* ((candidates (funcall table nil))
                            (annotate (plist-get options :annotate))
                            (consult--annotate-align-width 0)
                            offsets)
                       ;; Consult's first space stretches to this column.
                       ;; At the end of the longest name it still needs room.
                       (dolist (candidate candidates)
                         (let* ((annotation (funcall annotate candidate))
                                (workspace (text-property-not-all
                                            0 (length annotation) 'help-echo nil annotation)))
                           (should workspace)
                           (should (> consult--annotate-align-width 40))
                           (when (display-graphic-p)
                             (push (string-pixel-width
                                    (concat candidate (substring annotation 0 workspace)))
                                   offsets))))
                       (when offsets (should (apply #'= offsets))))
                     nil)))
          (consult-agent-chat-buffer))
      (mapc #'kill-buffer buffers))))

(provide 'consult-agent-chat-workspace-test)
;;; consult-agent-chat-workspace-test.el ends here
