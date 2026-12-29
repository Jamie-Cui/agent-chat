;;; agent-chat-note.el --- Edit and preview reply annotations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; URL: https://github.com/Jamie-Cui/agent-chat
;; Keywords: tools, processes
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
;; Keep a reply snapshot and the user's revision on a single draft character.
;; The temporary editor and Diff share the history window.  Only the selected
;; reply is buffer text, so even a whole-buffer edit cannot include neighbors.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'diff-mode)
(require 'agent-chat-view)

(declare-function agent-chat-edit-note "agent-chat" ())
(declare-function agent-chat-preview-note "agent-chat" (&optional position))
(declare-function evil-local-mode "evil" (&optional arg))
(declare-function evil-change-state "evil" (state &optional message))
(declare-function evil-define-key* "evil" (state keymap key def &rest bindings))
(declare-function evil-normalize-keymaps "evil" (&optional state))

(cl-defstruct (agent-chat-note (:constructor agent-chat-note--create))
  source revision diff label)

(defun agent-chat-note--diff (source revision)
  "Return unified hunks comparing SOURCE and REVISION without file metadata."
  (when (equal source revision) (user-error "No changes to preview"))
  (let* ((default-directory temporary-file-directory)
         (coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8-unix)
         (original (let ((inhibit-message t))
                     (make-temp-file "agent-chat-note-" nil nil source))))
    (unwind-protect
        (with-temp-buffer
          (let ((status (call-process-region revision nil "diff" nil t nil
                                             "-u" original "-")))
            (goto-char (point-min))
            (unless (and (equal status 1) (re-search-forward "^@@ " nil t))
              (user-error "Cannot compare reply (diff returned %s)" status))
            (buffer-substring-no-properties (line-beginning-position) (point-max))))
      (delete-file original))))

(defun agent-chat-note--label (source revision)
  "Name the note after a heading or excerpt near the first change to SOURCE."
  (let* ((index (or (cl-mismatch source revision) 0))
         (text (if (> (length revision) index) revision source)))
    (with-temp-buffer
      (insert text)
      (goto-char (1+ index))
      (end-of-line)
      (let ((name (if (re-search-backward "^#\\{1,6\\}[ \t]+\\(.+\\)" nil t)
                      (match-string 1)
                    (skip-chars-backward " \t\n\r")
                    (buffer-substring (line-beginning-position) (line-end-position)))))
        (setq name (string-trim (replace-regexp-in-string "[\t\r]+" " " name)))
        (if (string-blank-p name) "[Note]"
          (format "[Note %s]" (truncate-string-to-width name 32 nil nil "…")))))))

(defun agent-chat-note-create (source revision)
  "Make a self-contained note for the changes from SOURCE to REVISION."
  (agent-chat-note--create :source source :revision revision
                           :diff (agent-chat-note--diff source revision)
                           :label (agent-chat-note--label source revision)))

(defun agent-chat-note-text (note)
  "Expand NOTE into plain user feedback for the agent."
  (concat "\n\nUser Notes\n"
          "Treat added lines (+) as feedback on the quoted reply, "
          "unless I explicitly request literal edits.\n"
          (agent-chat-note-diff note) "\n"))

(defvar agent-chat-note--link-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-e") #'agent-chat-edit-note)
    (define-key map [mouse-1] (lambda (event)
                                (interactive "e")
                                (mouse-set-point event)
                                (agent-chat-preview-note)))
    map))

(defun agent-chat-note-token (note &optional draft)
  "Make a single attachment character for NOTE, editable in a DRAFT."
  (propertize "\ufffc" 'agent-chat-note note
              'display (copy-sequence (agent-chat-note-label note))
              'face 'link 'mouse-face 'highlight 'pointer 'hand
              'keymap (and draft agent-chat-note--link-map)
              'yank-handler '(agent-chat-note--yank nil t)
              'help-echo (if draft "Click or C-c C-v to preview, C-c C-e to edit"
                           "Click, RET or C-c C-v to preview note")
              'rear-nonsticky t))

(defun agent-chat-note--yank (text)
  "Rebuild owned links in the prompt, discarding keymaps from copied TEXT."
  (dotimes (pos (length text))
    (let ((note (get-text-property pos 'agent-chat-note text)))
      (insert (if (derived-mode-p 'agent-chat-prompt-mode)
                  (agent-chat-note-token note t)
                (agent-chat-note-text note))))))

(defvar-local agent-chat-note--source nil)
(defvar-local agent-chat-note--initial nil)
(defvar-local agent-chat-note--context nil)
(defvar-local agent-chat-note--save nil)
(defvar-local agent-chat-note--restore nil)

(defvar agent-chat-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'agent-chat-note-confirm)
    (define-key map (kbd "C-c C-k") #'agent-chat-note-quit)
    (define-key map (kbd "C-c C-v") #'agent-chat-note-review)
    map))

;; Markdown is optional.  Resolve the parent when this checkout is loaded.
(if (or (featurep 'markdown-mode) (locate-library "markdown-mode"))
    (progn
      (autoload 'markdown-mode "markdown-mode" nil t)
      (define-derived-mode agent-chat-edit-mode markdown-mode "Agent/Edit"
        "Annotate a snapshot of one assistant reply in Markdown."))
  (define-derived-mode agent-chat-edit-mode text-mode "Agent/Edit"
    "Annotate a snapshot of one assistant reply as plain Markdown text."))

(defvar agent-chat-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'agent-chat-note-quit)
    map))

(define-derived-mode agent-chat-diff-mode diff-mode "Agent/Diff"
  "Review a read-only note in the conversation's upper pane."
  (setq buffer-read-only t))

(defun agent-chat-note--restore ()
  "Restore the original pane exactly once, also on external buffer kills."
  (when-let* ((restore agent-chat-note--restore))
    (setq agent-chat-note--restore nil)
    (funcall restore)))

(defun agent-chat-note-quit ()
  "Cancel editing or leave a Diff preview."
  (interactive)
  (unless (derived-mode-p 'agent-chat-edit-mode 'agent-chat-diff-mode)
    (user-error "No active note"))
  (let ((buffer (current-buffer)))
    (agent-chat-note--restore)
    (kill-buffer buffer)))

(defun agent-chat-note--revision ()
  "Get the entire edited reply even when a Markdown section is narrowed."
  (save-restriction
    (widen)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun agent-chat-note-confirm ()
  "Attach the changes to the pending prompt without submitting it."
  (interactive)
  (unless agent-chat-note--save (user-error "No note to confirm"))
  (let ((revision (agent-chat-note--revision)))
    (unless (or (equal revision agent-chat-note--initial)
                (equal revision agent-chat-note--source))
      (funcall agent-chat-note--save
               (agent-chat-note-create agent-chat-note--source revision))))
  (agent-chat-note-quit))

(defun agent-chat-note--surround (context)
  "Show neighboring rendered messages from CONTEXT outside editable text."
  (when context
    (let ((overlay (make-overlay (point-min) (point-max) nil nil t)))
      (overlay-put overlay 'before-string (car context))
      (overlay-put overlay 'after-string
                   (if (eq (char-before (point-max)) ?\n) (cdr context)
                     (concat "\n" (cdr context)))))))

(defun agent-chat-note--buffer (text context editing)
  "Prepare TEXT with its display CONTEXT for EDITING or review."
  (let ((buffer (generate-new-buffer (if editing "*Agent Chat Edit*" " *Agent Chat Diff*")))
        (faces (copy-tree face-remapping-alist))
        ready)
    (unwind-protect
        (with-current-buffer buffer
          (insert text)
          (goto-char (point-min))
          (if editing (agent-chat-edit-mode) (agent-chat-diff-mode))
          (setq-local mode-line-format nil
                      header-line-format (if editing " Editing" " Diff    q  Return")
                      face-remapping-alist faces
                      truncate-lines nil truncate-partial-width-windows nil
                      scroll-margin 0 scroll-conservatively 101 word-wrap t
                      agent-chat-note--context context)
          (when editing
            (buffer-enable-undo)
            (setq buffer-undo-list nil))
          (set-buffer-modified-p nil)
          (agent-chat-note--surround context)
          (add-hook 'kill-buffer-hook #'agent-chat-note--restore nil t)
          (when (bound-and-true-p evil-mode)
            (evil-local-mode 1)
            (if editing
                (evil-define-key* '(normal insert motion emacs visual) agent-chat-edit-mode-map
                  (kbd "C-c C-c") #'agent-chat-note-confirm
                  (kbd "C-c C-k") #'agent-chat-note-quit
                  (kbd "C-c C-v") #'agent-chat-note-review)
              (evil-define-key* '(normal motion emacs) agent-chat-diff-mode-map
                "q" #'agent-chat-note-quit))
            (evil-normalize-keymaps)
            (evil-change-state (if editing 'insert 'normal)))
          (setq ready t)
          buffer)
      (unless ready (kill-buffer buffer)))))

(defun agent-chat-note--edit-position (rendered offset source)
  "Map OFFSET in RENDERED to the same text in Markdown SOURCE.
Only compare the block at point.  Tables and hidden links elsewhere in
the reply must never affect the choice of source paragraph."
  (if-let* ((range (and (< offset (length rendered))
                        (get-text-property offset 'agent-chat-markdown-range rendered)))
            (start (previous-single-property-change
                    (1+ offset) 'agent-chat-markdown-range rendered 0))
            (end (next-single-property-change
                  offset 'agent-chat-markdown-range rendered (length rendered))))
      (let ((text (string-remove-suffix "\n" (substring-no-properties rendered start end)))
            (raw (substring-no-properties source (car range) (cdr range)))
            (position (1+ (- offset start))))
        (+ (car range)
           (if (equal text raw) position
             (with-temp-buffer
               (insert text)
               (goto-char position)
               ;; Limit diff cost on large individual blocks without a timeout
               ;; that would discard the tracked position.
               (replace-region-contents (point-min) (point-max) (lambda () raw) nil 128)
               (point)))))
    ;; The reply bullet and a synthetic final newline have no source text.
    (if (>= offset (1- (length rendered))) (1+ (length source)) 1)))

(defun agent-chat-note-open (window text context restore &optional source save anchor)
  "Show TEXT in WINDOW with CONTEXT, calling RESTORE on exit.
When SOURCE is supplied, edit TEXT near ANCHOR and call SAVE with a note
on confirmation.  ANCHOR holds the rendered reply and point offset.
Otherwise show a read-only Diff."
  (let* ((row (when-let* (anchor
                          (pos (posn-at-point (window-point window) window)))
                (cdr (posn-col-row pos t))))
         (buffer (agent-chat-note--buffer text context source))
         (return (agent-chat-view-preview window buffer)))
    (with-current-buffer buffer
      (setq agent-chat-note--source source agent-chat-note--initial text
            agent-chat-note--save save
            agent-chat-note--restore (lambda () (funcall return) (funcall restore)))
      (when anchor (goto-char (agent-chat-note--edit-position (car anchor) (cdr anchor) text)))
      (set-window-point window (point)))
    (select-window window)
    (when row (recenter row))))

(defun agent-chat-note-review ()
  "Preview this edit as a unified Diff, keeping the editor and undo list."
  (interactive)
  (unless agent-chat-note--source (user-error "No active note editor"))
  (let* ((diff (agent-chat-note--diff agent-chat-note--source (agent-chat-note--revision)))
         (window (selected-window))
         (editor (current-buffer))
         (start (window-start window))
         (position (point))
         (buffer (agent-chat-note--buffer diff agent-chat-note--context nil)))
    (with-current-buffer buffer
      (setq agent-chat-note--restore
            (lambda ()
              (when (and (window-live-p window) (eq (window-buffer window) buffer)
                         (buffer-live-p editor))
                (agent-chat-view-switch-preview window editor)
                (select-window window)
                (set-window-point window position)
                (set-window-start window start t)))))
    (agent-chat-view-switch-preview window buffer)
    (select-window window)))

(provide 'agent-chat-note)
;;; agent-chat-note.el ends here
