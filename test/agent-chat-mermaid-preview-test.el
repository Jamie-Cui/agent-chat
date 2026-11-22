;;; agent-chat-mermaid-preview-test.el --- Diagram viewing regressions -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Exercise native image viewing and Embark without an agent connection.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'agent-chat)

(defconst agent-chat-mermaid-preview-test--svg
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"320\" height=\"160\" viewBox=\"0 0 320 160\"><rect width=\"320\" height=\"160\" fill=\"white\"/><text x=\"20\" y=\"80\">Query and results</text></svg>")

(ert-deftest agent-chat-mermaid-preview-embark-dwim-and-region ()
  (skip-unless (require 'embark nil t))
  (save-window-excursion
   (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (agent-chat-history-mode)
    (let ((inhibit-read-only t))
      (insert "Before " (propertize "diagram\nsecond row"
                                    'agent-chat-preview-data
                                    agent-chat-mermaid-preview-test--svg)
              " After"))
    (goto-char (+ (point-min) 8))
    (let* ((target (car (embark--targets)))
           (bounds (plist-get target :bounds))
           opened)
      (should (eq (plist-get target :type) 'agent-chat-image))
      (should (equal (buffer-substring-no-properties (car bounds) (cdr bounds))
                     "diagram\nsecond row"))
      (should (eq (embark--default-action 'agent-chat-image)
                  #'agent-chat-preview-image))
      ;; Exercise Embark's actual action dispatch at the original point.
      (cl-letf (((symbol-function 'agent-chat-preview-image)
                 (lambda () (interactive)
                   (setq opened (get-text-property (point) 'agent-chat-preview-data)))))
        (embark-dwim))
      (should (equal opened agent-chat-mermaid-preview-test--svg))
      (let ((transient-mark-mode t))
        (set-mark (point)) (forward-char 2) (setq mark-active t)
        (should-not (agent-chat--embark-target-image))
        (should (eq (plist-get (car (embark--targets)) :type) 'region))))
    (deactivate-mark)
    (goto-char (point-min))
    (should-not (agent-chat--embark-target-image))))
  (should-not (memq #'agent-chat--embark-target-image
                    (default-value 'embark-target-finders))))

(ert-deftest agent-chat-mermaid-preview-native-svg-and-zoom ()
  (skip-unless (and (display-images-p) (image-type-available-p 'svg)))
  (let (preview)
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (insert (propertize "diagram" 'agent-chat-preview-data
                                agent-chat-mermaid-preview-test--svg))
            (goto-char (point-min))
            (cl-letf (((symbol-function 'pop-to-buffer)
                       (lambda (buffer &rest _) (setq preview buffer))))
              (agent-chat-preview-image)))
          (should (buffer-live-p preview))
          (switch-to-buffer preview)
          (should (derived-mode-p 'image-mode))
          (should-not buffer-file-name)
          (should buffer-read-only)
          (should (equal (buffer-string) agent-chat-mermaid-preview-test--svg))
          (should (eq (lookup-key (current-local-map) (kbd "C-+")) #'image-increase-size))
          (should (eq (lookup-key (current-local-map) (kbd "C-=")) #'image-increase-size))
          (should (eq (lookup-key (current-local-map) (kbd "C--")) #'image-decrease-size))
          (image-transform-reset-to-original)
          (should (image-at-point-p))
          (let ((width (car (image-size (image-get-display-property) t)))
                (current-prefix-arg nil))
            ;; Emacs batches native zoom with an idle timer.  Run that boundary
            ;; synchronously so the test never leaves a timer targeting the
            ;; user's restored window after its temporary preview is killed.
            (cl-letf (((symbol-function 'image--delayed-change-size)
                       #'image--change-size)
                      ((symbol-function 'set-transient-map) (lambda (&rest _) nil)))
              (call-interactively (key-binding (kbd "C-+")))
              (let ((enlarged (car (image-size (image-get-display-property) t))))
                (should (> enlarged width))
                (call-interactively (key-binding (kbd "C--")))
                (should (< (car (image-size (image-get-display-property) t)) enlarged))))
            (image-transform-reset-to-original)
            (should (= (car (image-size (image-get-display-property) t)) width))))
      (when (buffer-live-p preview) (kill-buffer preview)))))

(ert-deftest agent-chat-mermaid-preview-slices-keep-data-and-source ()
  (skip-unless (and (display-images-p) (image-type-available-p 'svg)))
  (let* ((source "```mermaid\nflowchart TB\nA --> B\n```")
         (rendered (agent-chat--mermaid-image-text
                    source agent-chat-mermaid-preview-test--svg (selected-window))))
    (should (equal (get-text-property 0 'agent-chat-preview-data rendered)
                   agent-chat-mermaid-preview-test--svg))
    (should (equal (get-text-property (1- (length rendered))
                                      'agent-chat-preview-data rendered)
                   agent-chat-mermaid-preview-test--svg))
    (should (equal (string-trim-right (agent-chat--math-copy-source rendered)) source))))

(ert-deftest agent-chat-mermaid-preview-hover-does-not-echo-source ()
  (skip-unless (and (display-images-p) (image-type-available-p 'svg)))
  (require 'tooltip)
  (let* ((source (concat "```mermaid\nflowchart TB\n"
                         (mapconcat (lambda (index)
                                      (format "A%d --> A%d" index (1+ index)))
                                    (number-sequence 0 99) "\n")
                         "\n```"))
         (rendered (agent-chat--reading-text
                    (split-string
                     (agent-chat--mermaid-image-text
                      source agent-chat-mermaid-preview-test--svg (selected-window))
                     "\n")))
         (tooltip-help-message nil)
         (tooltip-previous-message nil)
         (tooltip-resize-echo-area t)
         (cursor-in-echo-area nil)
         echoed)
    ;; Real non-tooltip display flattens newlines and can enlarge the echo area.
    ;; Check every rendered slice, including the reading view's added controls.
    (cl-letf (((symbol-function 'current-message) (lambda () nil))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (setq echoed (apply #'format format-string arguments)))))
      (let ((position 0) (checked 0))
        (while (< position (length rendered))
          (when (get-text-property position 'agent-chat-preview-data rendered)
            (tooltip-show-help-non-mode
             (get-text-property position 'help-echo rendered))
            (should (equal echoed
                           "Mermaid diagram: RET or Embark opens a zoomable preview"))
            (cl-incf checked))
          (setq position (next-property-change position rendered (length rendered))))
        (should (> checked 1))))
    ;; A short hover must not sacrifice source copying.
    (should (equal (string-trim (agent-chat--math-copy-source rendered)) source))))

(provide 'agent-chat-mermaid-preview-test)
;;; agent-chat-mermaid-preview-test.el ends here
