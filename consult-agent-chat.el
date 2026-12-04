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
;; Select live Agent Chat buffers with project groups, titles and status.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'agent-chat)
(declare-function consult--buffer-action "consult" (buffer &optional norecord))
(declare-function consult--buffer-pair "consult" (buffer))
(declare-function consult--buffer-preview "consult" ())
(declare-function consult--multi "consult" (sources &rest options))
(declare-function consult--original-window "consult" ())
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
     (with-current-buffer buffer (derived-mode-p 'agent-chat-mode)))
   (buffer-list)))

(defun consult-agent-chat-buffer--preview-text (buffer window)
  "Render a read-only message snapshot from BUFFER for WINDOW."
  (with-current-buffer buffer
    (if (and agent-chat--state (agent-chat--state-history agent-chat--state))
        (let ((agent-chat--render-cache nil)
              (agent-chat--render-block-cache agent-chat--render-block-cache)
              (agent-chat--code-cache nil)
              (agent-chat-render-math nil)
              (agent-chat-render-mermaid nil))
          (agent-chat--join-history-lines (agent-chat--history-lines window) t))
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

(defun consult-agent-chat-buffer--session-source (name buffers &optional default)
  "Make a Consult source named NAME for BUFFERS, with DEFAULT priority."
  (append (list :name name :default default
                :annotate #'consult-agent-chat-buffer--annotate
                :items (mapcar #'consult--buffer-pair buffers))
          consult-agent-chat-source))

(defun consult-agent-chat-buffer--directory (buffer)
  "Return BUFFER's working directory or the directory of its chat session."
  (with-current-buffer (or (agent-chat-owner buffer) buffer)
    (or (and agent-chat--session (agent-chat--session-cwd agent-chat--session))
        default-directory)))

(defun consult-agent-chat-buffer--project-root (directory cache)
  "Return the project root for DIRECTORY, memoized in CACHE.
Only look up a remote project through an existing connection."
  (let* ((directory (file-name-as-directory directory))
         (cached (gethash directory cache 'unknown)))
    (if (eq cached 'unknown)
        (puthash
         directory
         (when (or (not (file-remote-p directory)) (file-remote-p directory nil t))
           (let ((default-directory directory))
             (when-let* ((project (project-current nil directory)))
               (file-name-as-directory
                (expand-file-name (project-root project) directory)))))
         cache)
      cached)))

(defun consult-agent-chat-buffer--on-host-p (buffer host)
  "Return non-nil if BUFFER holds a general session on HOST."
  (with-current-buffer buffer
    (and (eq agent-chat--scope 'host)
         agent-chat--session
         (when-let* ((cwd (agent-chat--session-cwd agent-chat--session)))
           (equal host (agent-chat--workspace-key cwd 'host))))))

(defun consult-agent-chat-buffer--project-sources (groups)
  "Build Consult sources for the remaining project GROUPS."
  (let ((projects (sort (delq nil (mapcar #'car groups)) #'string-lessp))
        (unassigned (alist-get nil groups)))
    (append
     (mapcar (lambda (project)
               (consult-agent-chat-buffer--session-source
                (format "Project: %s" (abbreviate-file-name (directory-file-name project)))
                (alist-get project groups nil nil #'equal)))
             projects)
     (when unassigned
       (list (consult-agent-chat-buffer--session-source "No Project" unassigned))))))

;;;###autoload
(defun consult-agent-chat-buffer ()
  "Switch to any live Agent Chat buffer, grouped by project.
Use Emacs project discovery, as in `agent-chat'.
List sessions in the current project first, or general sessions on the
current host when outside a project.  Then list Actions, other projects,
and remaining sessions without a project.  Order sessions within each
group by recency.  Default to the most recent session in the first group,
or New agent-chat buffer when there are no matching sessions.  New opens
a separate conversation and offers Codex users a choice between starting
a new session and loading a saved one."
  (interactive)
  (require 'consult)
  ;; Use the session annotation while retaining Consult's buffer category.
  (let* ((origin (current-buffer))
         (directory default-directory)
         (cache (make-hash-table :test #'equal))
         (origin-directory (consult-agent-chat-buffer--directory origin))
         (current (consult-agent-chat-buffer--project-root origin-directory cache))
         (host (unless current (agent-chat--workspace-key origin-directory 'host)))
         (current-key (or current 'current-host))
         (groups (seq-group-by
                  (lambda (buffer)
                    (if (and host (consult-agent-chat-buffer--on-host-p buffer host))
                        'current-host
                      (consult-agent-chat-buffer--project-root
                       (consult-agent-chat-buffer--directory buffer) cache)))
                  (consult-agent-chat-buffer--live-buffers)))
         (local (alist-get current-key groups nil nil #'equal))
         (marginalia-annotators
          (cons '(buffer builtin)
                (and (boundp 'marginalia-annotators) marginalia-annotators))))
    (consult--multi
     (append
      (when local
        (list (consult-agent-chat-buffer--session-source
               (if current "Sessions" "Current Host") local t)))
      (list
       (list :name "Actions" :category 'agent-chat-action
             :default (not local)
             :items '("New agent-chat buffer")
             :annotate #'ignore
             :action
             (lambda (_action)
               (unless (buffer-live-p origin)
                 (user-error "The originating buffer no longer exists"))
               (agent-chat--with-command-buffer origin
                 (let ((default-directory directory)
                       (current-prefix-arg nil))
                   (funcall-interactively #'agent-chat nil nil 'select))))))
      (consult-agent-chat-buffer--project-sources
       (assoc-delete-all current-key groups)))
     :require-match t
     :prompt "Switch to Agent Chat: "
     :history 'consult--buffer-history
     :sort nil)))

;;;###autoload
(defun consult-agent-chat-buffer-all ()
  "Switch to an Agent Chat buffer from a single list of live conversations.
List conversations in most recently used order, with the annotations and
preview behavior of `consult-agent-chat-buffer'."
  (interactive)
  (require 'consult)
  (let ((buffers (consult-agent-chat-buffer--live-buffers))
        (marginalia-annotators
         (cons '(buffer builtin)
               (and (boundp 'marginalia-annotators) marginalia-annotators))))
    (unless buffers
      (user-error "No Agent Chat buffers"))
    (consult--multi
     (list (consult-agent-chat-buffer--session-source "All Agent Chat" buffers t))
     :require-match t
     :prompt "Switch to Agent Chat (all): "
     :history 'consult--buffer-history
     :sort nil)))

(provide 'consult-agent-chat)
;;; consult-agent-chat.el ends here
