;;; coverage.el --- Batch test coverage -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Run the ERT suite under testcover and write a per-file TSV summary.

;;; Code:

(require 'testcover)

(defun package-coverage-interactive-skip (index _frame next-frame)
  "Skip testcover frames starting at NEXT-FRAME for an interactive check at INDEX."
  ;; Edebug skips its own wrappers in `called-interactively-p', but
  ;; testcover inserts an additional wrapper around the command body.
  (when (eq (nth 1 next-frame) 'testcover-enter)
    (let ((skip 1))
      (while (memq (nth 1 (backtrace-frame index 'called-interactively-p))
                   '(testcover-enter edebug-enter))
        (cl-incf index)
        (cl-incf skip))
      skip)))

(defun package-coverage-instrument (file)
  "Instrument FILE and return its basename and instrumented definitions."
  (save-window-excursion
    (let ((inhibit-message t))
      (testcover-start file))
    (cons (file-name-nondirectory file) (mapcar #'car edebug-form-data))))

(defun package-coverage-count (definitions)
  "Return the covered and total testcover points in DEFINITIONS."
  (let ((covered 0)
        (total 0))
    (dolist (definition definitions)
      ;; Match the classifications used by the Emacs 30 testcover UI.
      (seq-doseq (point (get definition 'edebug-coverage))
        (cl-incf total)
        (when (or (eq point 'edebug-ok-coverage)
                  (memq (car-safe point) '(testcover-1value maybe noreturn)))
          (cl-incf covered))))
    (cons covered total)))

(defun package-coverage-row (file covered total)
  "Return a TSV row for FILE with COVERED of TOTAL coverage points."
  (format "%s\t%d\t%d\t%d\t%.2f\n"
          file total covered (- total covered)
          (if (zerop total) 0.0 (/ (* 100.0 covered) total))))

(defun package-coverage-run ()
  "Run the ERT suite under testcover, write its summary, and exit."
  (let* ((files (mapcar #'package-coverage-instrument (package-check-files)))
         (called-interactively-p-functions
          (cons #'package-coverage-interactive-skip called-interactively-p-functions))
         (stats (package-check-run-tests #'ert-run-tests-batch))
         (report (expand-file-name ".build/coverage/testcover-summary.tsv"
                                   package-check-root))
         (covered-total 0)
         (point-total 0))
    (make-directory (file-name-directory report) t)
    (with-temp-file report
      (insert "file\tpoints\tcovered\tmissed\tpercent\n")
      (dolist (file files)
        (pcase-let ((`(,covered . ,total) (package-coverage-count (cdr file))))
          (cl-incf covered-total covered)
          (cl-incf point-total total)
          (insert (package-coverage-row (car file) covered total))))
      (when (zerop point-total)
        (error "No testcover points were recorded"))
      (insert (package-coverage-row "TOTAL" covered-total point-total)))
    (message "Coverage summary: %s" report)
    (kill-emacs (if (zerop (ert-stats-completed-unexpected stats)) 0 1))))

;;; coverage.el ends here
