;;; consult-agent-chat.el --- Select agent conversations with Consult -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; Version: 0.1.0
;; URL: https://github.com/Jamie-Cui/agent-chat
;; Keywords: tools, processes
;; Package-Requires: ((emacs "30.1"))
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
;; Select live Agent Chat buffers by workspace, title and status.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'agent-chat)
(declare-function consult--buffer-action "consult" (buffer &optional norecord))
(declare-function consult--buffer-pair "consult" (buffer))
(declare-function consult--buffer-preview "consult" ())
(declare-function consult--multi "consult" (sources &rest options))
(declare-function consult--original-window "consult" ())
(defvar consult--annotate-align-step)
(defvar consult--buffer-display)
(defvar consult--buffer-history)
(defvar consult-preview-excluded-buffers)

(defvar marginalia-annotators)

(defun consult-agent-chat-buffer--annotate (candidate)
  "Annotate CANDIDATE with aligned session title and conversation status."
  (when-let* ((buffer (get-buffer candidate))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((title (agent-chat--session-title-label
                    (and agent-chat--session (agent-chat--session-title agent-chat--session)))))
        (concat (propertize (truncate-string-to-width title 48 nil ?\s "…")
                            'face 'font-lock-doc-face 'help-echo title)
                "  " (agent-chat--conversation-status t))))))

(defun consult-agent-chat-buffer--live-buffers ()
  "Return all live Agent Chat composers in MRU order."
  (cl-remove-if-not
   (lambda (buffer)
     (with-current-buffer buffer (derived-mode-p 'agent-chat-prompt-mode)))
   (buffer-list)))

(defun consult-agent-chat-buffer--preview-text (buffer window)
  "Render a read-only message snapshot from BUFFER for WINDOW."
  (with-current-buffer buffer
    (if (and agent-chat--state (agent-chat--visible-history))
        (let ((agent-chat--render-cache nil)
              (agent-chat--render-block-cache agent-chat--render-block-cache)
              (agent-chat--code-cache nil)
              (agent-chat-render-math nil)
              (agent-chat-render-mermaid nil)
              (agent-chat--markdown-image-thumbnails nil))
          (agent-chat--history-text window))
      "No messages yet.")))

(defun consult-agent-chat-buffer--state ()
  "Preview a transcript, then switch buffers using Consult's display function."
  (let ((native-preview (consult--buffer-preview))
        window history preview restore-history)
    (lambda (action candidate)
      (pcase action
        ('setup
         (setq window (consult--original-window)
               history (cadr (agent-chat-view--panes window))))
        ('preview
         (let ((buffer (and candidate (get-buffer candidate)))
               (target (or history window)))
           (if (and (window-live-p target)
                    (buffer-live-p buffer)
                    (not (buffer-match-p consult-preview-excluded-buffers buffer)))
               (let ((text (consult-agent-chat-buffer--preview-text buffer target)))
                 (unless (buffer-live-p preview)
                   (setq preview (generate-new-buffer " *Agent Chat preview*"))
                   (with-current-buffer preview
                     (special-mode)
                     (when history (setq-local mode-line-format nil))))
                 (with-current-buffer preview
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert text)
                     (set-buffer-modified-p nil))
                   (goto-char (point-max)))
                 (if history
                     (unless restore-history
                       (setq restore-history (agent-chat-view-preview history preview)))
                   (funcall native-preview 'preview preview))
                 (when (eq (window-buffer target) preview)
                   (set-window-point target (with-current-buffer preview (point-max)))
                   (with-selected-window target (recenter -1))))
             (if history
                 (when restore-history
                   (funcall restore-history)
                   (setq restore-history nil))
               (when preview (funcall native-preview 'preview nil))))))
        ('exit
         (if history
             (when restore-history
               (funcall restore-history)
               (setq restore-history nil))
           (when (window-live-p window)
             (when (eq (window-buffer window) preview)
               (funcall native-preview 'preview nil))
             (funcall native-preview 'exit nil))))
        ('return
         (unless history (funcall native-preview 'return nil))
         (when (buffer-live-p preview) (kill-buffer preview))
         (when candidate
           (unless (buffer-live-p candidate)
             (user-error "The selected Agent Chat buffer no longer exists"))
           (if-let* (((eq consult--buffer-display #'switch-to-buffer))
                     ((not switch-to-buffer-obey-display-actions))
                     (panes (agent-chat-view--panes (selected-window))))
               (select-window (agent-chat-view-show candidate (car panes)))
             (consult--buffer-action candidate)
             (with-current-buffer candidate (agent-chat--redraw)))))))))

(defvar consult-agent-chat-source
  `(:name "Agent Chat"
    :category buffer
    :face consult-buffer
    :history buffer-name-history
    :state ,#'consult-agent-chat-buffer--state
    :items ,(lambda ()
              (mapcar #'consult--buffer-pair
                      (consult-agent-chat-buffer--live-buffers))))
  "Agent Chat buffer source for `consult-agent-chat-buffer'.")

(defun consult-agent-chat-buffer--workspace-label (directory directories)
  "Return the shortest suffix distinguishing DIRECTORY among DIRECTORIES."
  (let* ((parts (reverse (split-string (file-local-name directory) "/" t)))
         (label (pop parts)))
    (while (and label
                (seq-some (lambda (other)
                            (and (not (equal directory other))
                                 (string-suffix-p (concat "/" label) other)))
                          directories))
      (setq label (when parts (concat (pop parts) "/" label))))
    ;; The full path also distinguishes identical paths on different hosts.
    (or label directory)))

(defun consult-agent-chat-buffer--session-source (buffers)
  "Build a Consult source for BUFFERS with an aligned workspace column."
  (let* ((directories
          (mapcar (lambda (buffer)
                    (with-current-buffer buffer
                      (directory-file-name
                       (or (and agent-chat--session (agent-chat--session-cwd agent-chat--session))
                           default-directory))))
                  buffers))
         (distinct (seq-uniq directories))
         (workspaces (make-hash-table :test #'eq))
         (width 0))
    (cl-mapc
     (lambda (buffer directory)
       (let* ((label (consult-agent-chat-buffer--workspace-label directory distinct))
              (display (replace-regexp-in-string "[\n\r\t]" " " label)))
         (puthash buffer (propertize display 'face 'font-lock-constant-face
                                     'help-echo directory) workspaces)
         (setq width (max width (string-width display)))))
     buffers directories)
    (append
     (list :default t :items (mapcar #'consult--buffer-pair buffers)
           :annotate
           (lambda (candidate)
             (when-let* ((buffer (get-buffer candidate))
                         (workspace (gethash buffer workspaces))
                         (details (consult-agent-chat-buffer--annotate buffer)))
               (concat (truncate-string-to-width workspace width nil ?\s) "  " details))))
     consult-agent-chat-source)))

;;;###autoload
(defun consult-agent-chat-buffer ()
  "Switch to a live Agent Chat conversation in most recently used order.
Show the workspace, session title and status alongside each buffer name."
  (interactive)
  (require 'consult)
  (let* ((buffers (or (consult-agent-chat-buffer--live-buffers)
                      (user-error "No Agent Chat buffers")))
         ;; Consult inserts a stretch space after each name.  Give it room
         ;; even on the longest row, including when filtering the list.
         (consult--annotate-align-step
          (1+ (cl-loop for buffer in buffers maximize (string-width (buffer-name buffer)))))
         (marginalia-annotators
          (cons '(buffer builtin)
                (and (boundp 'marginalia-annotators) marginalia-annotators))))
    (consult--multi
     (list (consult-agent-chat-buffer--session-source buffers))
     :require-match t
     :group nil
     :prompt "Switch to Agent Chat: "
     :history 'consult--buffer-history
     :sort nil)))

;;;###autoload
(defalias 'consult-agent-chat-buffer-all #'consult-agent-chat-buffer)

(provide 'consult-agent-chat)
;;; consult-agent-chat.el ends here
