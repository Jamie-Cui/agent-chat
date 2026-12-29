;;; agent-chat-selection.el --- Agent Chat choice questions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; Version: 0.1.0
;; URL: https://github.com/Jamie-Cui/agent-chat
;; Keywords: tools, processes
;; Package-Requires: ((emacs "30.1") (transient "0.11.0"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of agent-chat.
;;
;; agent-chat is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; agent-chat is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with agent-chat.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:
;; Parse choice-only ACP forms, or explicit lists at the end of completed
;; assistant messages.  Keep the editable selection in the pending request.
;; The transport gets only the advertised values or a literal list marker.

;;; Code:
(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'agent-chat-request)

(defcustom agent-chat-selection-detect-text t
  "Whether to offer a menu for explicit choices in final assistant replies.
Only consecutive numbered or lettered lists next to a question qualify.
This does not affect structured ACP questions."
  :type 'boolean
  :group 'agent-chat)

(cl-defstruct (agent-chat-selection (:constructor agent-chat-selection--create))
  message fields source context)

(cl-defstruct (agent-chat-selection--field (:constructor agent-chat-selection--make-field))
  name title options multiple optional min max selected)

(defun agent-chat-selection--label (&rest parts)
  "Join nonblank string PARTS as a one-line display label."
  (mapconcat (lambda (part) (string-clean-whitespace (substring-no-properties part)))
             (seq-filter (lambda (part) (and (stringp part) (not (string-blank-p part)))) parts)
             " — "))

(defun agent-chat-selection--options (schema multiple)
  "Return (VALUE . LABEL) choices from SCHEMA, a MULTIPLE item when non-nil."
  (let ((values (map-elt schema 'enum))
        (titled (map-elt schema (if multiple 'anyOf 'oneOf))))
    (cond
     ((and (vectorp values) (not titled) (equal (map-elt schema 'type) "string")
           (seq-every-p #'stringp values))
      (mapcar (lambda (value) (cons value (agent-chat-selection--label value))) values))
     ((and (vectorp titled) (not values)
           (seq-every-p (lambda (item)
                          (and (listp item) (stringp (map-elt item 'const))
                               (stringp (map-elt item 'title))))
                        titled))
      (mapcar (lambda (item)
                (cons (map-elt item 'const)
                      (agent-chat-selection--label (map-elt item 'title)
                                                   (map-elt item 'description))))
              titled)))))

(defun agent-chat-selection--parse-field (property required)
  "Parse one choice PROPERTY, using REQUIRED to determine its lower bound."
  (let* ((name (symbol-name (car property)))
         (spec (cdr property))
         (type (and (listp spec) (map-elt spec 'type)))
         (multiple (equal type "array"))
         (items (and multiple (map-elt spec 'items)))
         (options
          (pcase type
            ("boolean" '((t . "Yes") (:false . "No")))
            ("string" (agent-chat-selection--options spec nil))
            ("array" (and (listp items) (member (map-elt items 'type) '(nil "string"))
                          (agent-chat-selection--options items t)))))
         (min (if multiple (map-elt spec 'minItems 0) 1))
         (max (if multiple (map-elt spec 'maxItems (length options)) 1)))
    (when (and options (natnump min) (natnump max) (<= min max)
               (<= min (length options)) (> max 0)
               (= (length options) (length (delete-dups (mapcar #'car options))))
               (not (seq-some (lambda (choice) (string-empty-p (cdr choice))) options))
               (not (seq-some (lambda (key) (map-contains-key spec key))
                              '(pattern minLength maxLength))))
      (agent-chat-selection--make-field
       :name (car property)
       :title (agent-chat-selection--label (or (map-elt spec 'title) name)
                                           (map-elt spec 'description))
       :options options :multiple multiple :optional (not (seq-contains-p required name))
       :min min :max (min max (length options))))))

(defun agent-chat-selection-from-form (params)
  "Parse ACP elicitation PARAMS, returning nil for unsupported forms.
Never send a partial answer for a schema containing an unknown field."
  (when-let* (((equal (map-elt params 'mode) "form"))
              (message (map-elt params 'message))
              ((and (stringp message) (not (string-blank-p message))))
              (schema (map-elt params 'requestedSchema))
              ((and (listp schema) (equal (map-elt schema 'type) "object")))
              (properties (map-elt schema 'properties))
              ((and (listp properties)
                    (seq-every-p (lambda (p) (and (consp p) (symbolp (car p)))) properties)))
              (required (map-elt schema 'required []))
              ((and (vectorp required)
                    (seq-every-p (lambda (name)
                                   (and (stringp name) (assoc-string name properties)))
                                 required)))
              (fields (mapcar (lambda (p) (agent-chat-selection--parse-field p required))
                              properties))
              ((not (memq nil fields))))
    (agent-chat-selection--create :message (agent-chat-selection--label message) :fields fields)))

(defun agent-chat-selection--question-p (line)
  "Whether LINE introduces a list of choices."
  (let ((case-fold-search t))
    (and line (not (string-prefix-p ">" line))
         (string-match-p
          (rx (or (in "?？")
                  (seq (or "请选择" "请选" "choose" "select" "pick")
                       (* (not (in ":："))) (in ":：")))
              (* (in "*_ ")) eos)
          line))))

(defun agent-chat-selection--consecutive-p (options)
  "Whether OPTIONS use consecutive markers starting at 1, A or a."
  (let ((first (caar options)))
    (and (<= 2 (length options) 26)
         (member first '("1" "A" "a"))
         (cl-loop for (marker . _) in options for n from 0
                  always (equal marker (if (equal first "1")
                                           (number-to-string (1+ n))
                                         (char-to-string (+ (aref first 0) n))))))))

(defun agent-chat-selection--text-lines (text)
  "Return nonblank lines of TEXT in reverse order, paired with their ends.
Keep source offsets so the text above a menu retains its original Markdown."
  (let ((start 0) lines)
    (while (string-match "[^ \t\r\n][^\r\n]*" text start)
      (setq start (match-end 0))
      (push (cons (string-trim-right (match-string 0 text) "[ \t]+") start) lines))
    lines))

(defun agent-chat-selection-from-text (text)
  "Recognize a final explicit choice list in assistant TEXT.
Only offer the markers themselves as replies.  Discard ambiguous examples,
including fenced code, quoted questions and nonconsecutive lists."
  (save-match-data
    (when (and agent-chat-selection-detect-text (stringp text)
               (not (string-match-p (rx bol (* blank) (or "```" "~~~")) text)))
      (let* ((lines (agent-chat-selection--text-lines text))
             (case-fold-search nil)
             (marker (rx bos (group (or (+ digit) (in "A-Za-z")))
                         (or (seq "." (+ blank)) (seq (in ")、）：:") (* blank)))
                         (group (+ nonl)) eos))
             (after (and lines (not (string-match-p marker (caar lines)))
                         (agent-chat-selection--question-p (caar lines))
                         (car (pop lines))))
             options)
        (while (and lines (string-match marker (caar lines)))
          (push (cons (match-string 1 (caar lines)) (match-string 2 (caar lines))) options)
          (pop lines))
        (when-let* (((agent-chat-selection--consecutive-p options))
                    (question (or after (and (agent-chat-selection--question-p (caar lines))
                                             (car (pop lines))))))
          (agent-chat-selection--create
           :message question
           :source text :context (substring text 0 (or (cdar lines) 0))
           :fields (list (agent-chat-selection--make-field
                          :name 'reply :title "Reply" :options options :min 1 :max 1))))))))

(defun agent-chat-selection--toggle (field value)
  "Toggle an advertised VALUE in FIELD, replacing a single choice."
  (let ((selected (agent-chat-selection--field-selected field)))
    (setf (agent-chat-selection--field-selected field)
          (cond ((member value selected) (remove value selected))
                ((not (agent-chat-selection--field-multiple field)) (list value))
                ((>= (length selected) (agent-chat-selection--field-max field))
                 (user-error "Deselect a choice first"))
                (t (append selected (list value)))))))

(defun agent-chat-selection-ready-p (question)
  "Whether QUESTION has a valid, nonempty selection ready to submit."
  (let ((fields (agent-chat-selection-fields question)))
    (and (seq-some #'agent-chat-selection--field-selected fields)
         (cl-loop for field in fields
                  for values = (agent-chat-selection--field-selected field)
                  always (or (and (not values) (agent-chat-selection--field-optional field))
                             (and (<= (agent-chat-selection--field-min field) (length values)
                                      (agent-chat-selection--field-max field))
                                  (seq-every-p
                                   (lambda (v) (assoc v (agent-chat-selection--field-options field)))
                                   values)))))))

(defun agent-chat-selection-content (question)
  "Return the validated ACP content alist for QUESTION."
  (unless (agent-chat-selection-ready-p question)
    (user-error "Check the required choices before submitting"))
  (cl-loop for field in (agent-chat-selection-fields question)
           for values = (agent-chat-selection--field-selected field)
           for multiple = (agent-chat-selection--field-multiple field)
           when (or values (not (agent-chat-selection--field-optional field)))
           collect (cons (agent-chat-selection--field-name field)
                         (if multiple (vconcat values) (car values)))))

(defun agent-chat-selection-details (question)
  "Return the full labels and values in QUESTION for inspection."
  (concat (agent-chat-selection-message question) "\n\n"
          (mapconcat
           (lambda (field)
             (concat (agent-chat-selection--field-title field) "\n"
                     (mapconcat (lambda (choice)
                                  (format "  %s  [%s]" (cdr choice) (car choice)))
                                (agent-chat-selection--field-options field) "\n")))
           (agent-chat-selection-fields question) "\n\n")))

(defun agent-chat-selection--suffix (session question field option key)
  "Make KEY toggle OPTION for FIELD of SESSION's QUESTION."
  (let ((value (car option)) (label (cdr option)))
    (list key
          (lambda () (interactive)
            (agent-chat-request-check session question)
            (agent-chat-selection--toggle field value))
          :description
          (lambda ()
            (let ((selected (member value (agent-chat-selection--field-selected field))))
              (concat (if selected (propertize "[x] " 'face 'transient-value) "[ ] ")
                      (truncate-string-to-width label (max 16 (- (window-body-width) 10))
                                                nil nil "…"))))
          :transient t)))

(defun agent-chat-selection-choices (session question)
  "Return numbered Transient suffixes for SESSION's QUESTION."
  (let* ((fields (agent-chat-selection-fields question))
         (count (cl-loop for field in fields sum (length (agent-chat-selection--field-options field))))
         (index 0) choices)
    (dolist (field fields)
      (push (format "%s (%s%s)" (agent-chat-selection--field-title field)
                    (if (agent-chat-selection--field-multiple field)
                        (format "pick %d–%d" (agent-chat-selection--field-min field)
                                (agent-chat-selection--field-max field))
                      "pick one")
                    (if (agent-chat-selection--field-optional field) ", optional" ""))
            choices)
      (dolist (option (agent-chat-selection--field-options field))
        (push (agent-chat-selection--suffix session question field option
                                            (agent-chat-request-number-key (cl-incf index) count))
              choices)))
    (nreverse choices)))

(provide 'agent-chat-selection)
;;; agent-chat-selection.el ends here
