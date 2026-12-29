;;; agent-chat-request.el --- Shared Agent Chat request popup -*- lexical-binding: t; -*-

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
;; Approvals and questions share a per-session request list and a single
;; idle timer.  The conversation supplies the contents and response actions.
;; This library owns display, navigation and the lifetime of the keymap.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'agent-chat-view)

(declare-function agent-chat-owner "agent-chat" (&optional buffer))
(declare-function agent-chat--live-p "agent-chat" (session))
(declare-function agent-chat--session-buffer "agent-chat" (session))
(declare-function agent-chat--session-requests "agent-chat" (session))
(declare-function agent-chat--request-menu-content "agent-chat" (session request))

(defun agent-chat-request-pending-p (session request)
  "Whether SESSION still owns this exact pending REQUEST."
  (and (agent-chat--live-p session)
       (rassq request (agent-chat--session-requests session))))

(defun agent-chat-request-number-key (index count)
  "Return the key for one-based INDEX among COUNT options.
Use equal-width sequences so 1 cannot shadow 1 0."
  (let ((digits (length (number-to-string count))))
    (string-join (mapcar #'char-to-string
                         (string-to-list (format (format "%%0%dd" digits) index))) " ")))

(defvar agent-chat-request--auto-queue nil
  "Arrival-ordered (SESSION . REQUEST) pairs not yet shown automatically.")
(defvar agent-chat-request--auto-timer nil)

(defun agent-chat-request-forget (session &optional request)
  "Forget SESSION's REQUEST, or all its requests when REQUEST is nil.
Also discard stale requests and release the idle timer when nothing remains."
  (setq agent-chat-request--auto-queue
        (cl-delete-if
         (lambda (entry)
           (or (not (agent-chat-request-pending-p (car entry) (cdr entry)))
               (and (eq session (car entry))
                    (or (null request) (eq request (cdr entry))))))
         agent-chat-request--auto-queue))
  (unless agent-chat-request--auto-queue
    (when (timerp agent-chat-request--auto-timer)
      (cancel-timer agent-chat-request--auto-timer))
    (setq agent-chat-request--auto-timer nil))
  (when (transient-active-prefix 'agent-chat-request--menu)
    (let ((scope (transient-scope 'agent-chat-request--menu)))
      (unless (agent-chat-request-pending-p (plist-get scope :session)
                                            (plist-get scope :request))
        (transient--emergency-exit :agent-chat-request-ended)))))

(defun agent-chat-request-enqueue (session request)
  "Arrange to show SESSION's pending REQUEST once the editor is idle."
  (when (and (agent-chat-request-pending-p session request)
             (not (cl-find-if (lambda (entry)
                               (and (eq session (car entry)) (eq request (cdr entry))))
                             agent-chat-request--auto-queue)))
    (setq agent-chat-request--auto-queue
          (append agent-chat-request--auto-queue (list (cons session request))))
    (unless (timerp agent-chat-request--auto-timer)
      (setq agent-chat-request--auto-timer
            (run-with-idle-timer 0.15 t #'agent-chat-request--auto-show)))))

(defun agent-chat-request--auto-show ()
  "Show a new request for the selected Agent Chat window once input is safe."
  (agent-chat-request-forget nil)
  ;; Transient and other modal UIs own an overriding keymap.  Waiting for
  ;; another idle period avoids changing what already-typed keys will do.
  (when (and agent-chat-request--auto-queue
             (not (or (active-minibuffer-window) overriding-terminal-local-map
                      overriding-local-map executing-kbd-macro (input-pending-p))))
    (when-let* ((entry (cl-find-if
                       (lambda (entry)
                         (agent-chat-request--context-p (car entry)))
                       agent-chat-request--auto-queue)))
      (pcase-let ((`(,session . ,request) entry))
        (agent-chat-request-forget session request)
        ;; Background requests stay queued.  Consume a notification before
        ;; opening its menu: dismissal or a display error must not prompt again.
        ;; C-c C-p can reopen it; display failure never answers the request.
        (condition-case err
            (with-current-buffer (agent-chat--session-buffer session)
              (agent-chat-request-show session request))
          (error (message "Request popup failed: %s; use C-c C-p to reopen"
                          (error-message-string err))))))))

(defun agent-chat-request--context-p (session &optional window)
  "Whether SESSION is selected, in WINDOW when specified."
  (and (eq (agent-chat-owner (window-buffer (selected-window)))
           (agent-chat--session-buffer session))
       (or (null window) (eq (selected-window) window))
       (eq (frame-visible-p (selected-frame)) t)))

(defun agent-chat-request-require-context (session)
  "Refuse a menu action outside SESSION's selected Agent Chat window."
  (unless (agent-chat-request--context-p
           session (and (transient-active-prefix 'agent-chat-request--menu)
                        (plist-get (transient-scope 'agent-chat-request--menu) :window)))
    (when (transient-active-prefix 'agent-chat-request--menu)
      (transient--emergency-exit :agent-chat-window-deselected))
    (user-error "Select the requesting Agent Chat window; use C-c C-p to reopen requests")))

(defun agent-chat-request--clear-window-hooks ()
  "Stop tracking the window that owns the request menu."
  (remove-hook 'window-selection-change-functions #'agent-chat-request--check-window)
  (remove-hook 'window-buffer-change-functions #'agent-chat-request--check-window)
  (remove-hook 'post-command-hook #'agent-chat-request--check-window)
  (remove-hook 'transient-exit-hook #'agent-chat-request--clear-window-hooks))

(defun agent-chat-request--check-window (&rest _)
  "Defer the active request menu when its Agent Chat window loses selection."
  (when (transient-active-prefix 'agent-chat-request--menu)
    (let ((scope (transient-scope 'agent-chat-request--menu)))
      (unless (agent-chat-request--context-p
               (plist-get scope :session) (plist-get scope :window))
        ;; Like agent-shell-permission-transient, remove the overriding map
        ;; immediately.  Transient's public quit commands only work as suffixes.
        (transient--emergency-exit :agent-chat-window-deselected)
        (message "Agent Chat request deferred; use C-c C-p to reopen")))))

(defun agent-chat-request-check (session request)
  "Require that SESSION's REQUEST is still pending in its own window."
  (agent-chat-request-require-context session)
  (unless (agent-chat-request-pending-p session request)
    (user-error "This request is no longer pending")))

(defun agent-chat-request--cycle (session request offset)
  "Open the pending request OFFSET positions from REQUEST in SESSION."
  (agent-chat-request-check session request)
  (let* ((pending (agent-chat--session-requests session))
         (index (cl-position request pending :key #'cdr :test #'eq)))
    (if (cdr pending)
        (agent-chat-request-show
         session (cdr (nth (mod (+ index offset) (length pending)) pending)))
      (message "Only one pending request"))))

(defun agent-chat-request--navigation (session request)
  "Build the navigation commands for REQUEST in SESSION."
  ;; More requests can arrive while this keymap is active.
  (list (list "p" "Previous (C-p)" (lambda () (interactive)
                                    (agent-chat-request--cycle session request -1))
              :transient t)
        (list "N" "Next (C-n)" (lambda () (interactive)
                                (agent-chat-request--cycle session request 1))
              :transient t)
        (list "q" "Defer" #'transient-quit-one)))

(defun agent-chat-request--alternate-keys (_children)
  "Bind hidden aliases for navigation and question submission."
  (let* ((scope (transient-scope))
         (keys (plist-get scope :queue))
         (submit (assoc "RET" (plist-get scope :respond))))
    ;; Evil can bind GUI Return directly, preventing translation to RET.
    ;; Reuse the whole suffix so both keys have the same readiness check.
    (transient-parse-suffixes
     'agent-chat-request--menu
     (append (list (cons "C-p" (cdr (assoc "p" keys)))
                   (cons "C-n" (cdr (assoc "N" keys))))
             (when submit (list (cons "<return>" (cdr submit))))))))

(defun agent-chat-request--display (buffer _alist)
  "Display BUFFER below the requesting conversation's message/draft pair."
  (let* ((scope (transient-scope 'agent-chat-request--menu))
         (origin (plist-get scope :window))
         (window-combination-limit t)
         (window-min-height 2))
    (unless (agent-chat-request--context-p (plist-get scope :session) origin)
      (user-error "The requesting Agent Chat window is no longer selected"))
    ;; Splitting either pane splits the whole atomic pair.  Let a failed
    ;; split signal instead of letting display-buffer reuse a neighbor.
    (let ((panel (split-window origin nil 'below)))
      (display-buffer-record-window 'window panel buffer)
      (set-window-buffer panel buffer)
      (set-window-dedicated-p panel t)
      (when-let* ((on-display (plist-get scope :on-display)))
        (funcall on-display))
      panel)))

(defun agent-chat-request-inspect (session request name text)
  "Show full TEXT for SESSION's REQUEST in a buffer named NAME."
  (agent-chat-request-check session request)
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\n\nC-c C-p: Return to this request    q: Close details\n")
        (goto-char (point-min))
        (special-mode)
        (use-local-map (copy-keymap (current-local-map)))
        (local-set-key
         (kbd "C-c C-p")
         (lambda () (interactive)
           (unless (agent-chat-request-pending-p session request)
             (user-error "This request is no longer pending"))
           (agent-chat-view-select-prompt (agent-chat--session-buffer session))
           (agent-chat-request-show session request)))))
    (pop-to-buffer buffer)))

(transient-define-prefix agent-chat-request--menu ()
  "Inspect and respond to a request.  Closing makes no decision."
  :display-action '(agent-chat-request--display)
  :refresh-suffixes t
  [:class transient-column :hide (lambda () t)
   :setup-children agent-chat-request--alternate-keys]
  [(:info (lambda () (plist-get (transient-scope) :heading)) :format "%d")]
  [:class transient-column :if (lambda () (plist-get (transient-scope) :choices))
   :setup-children
   (lambda (_) (transient-parse-suffixes
                'agent-chat-request--menu
                (plist-get (transient-scope) :choices)))]
  [["Respond" :class transient-column :setup-children
    (lambda (_) (transient-parse-suffixes
                 'agent-chat-request--menu
                 (plist-get (transient-scope) :respond)))]
   ["Requests" :class transient-column :setup-children
    (lambda (_) (transient-parse-suffixes
                 'agent-chat-request--menu
                 (plist-get (transient-scope) :queue)))]
   ["Inspect" :class transient-column :setup-children
    (lambda (_) (transient-parse-suffixes
                 'agent-chat-request--menu
                 (plist-get (transient-scope) :inspect)))]])

(defun agent-chat-request-show (session request)
  "Display REQUEST from SESSION in the selected conversation window."
  (agent-chat-request-check session request)
  (let ((content (agent-chat--request-menu-content session request)))
    (transient-setup
     'agent-chat-request--menu nil nil
     :scope
     (append content
             (list :session session :request request :window (selected-window)
                   :queue (agent-chat-request--navigation session request))))
    (agent-chat-request-forget session request)
    (when (transient-active-prefix 'agent-chat-request--menu)
      (add-hook 'window-selection-change-functions #'agent-chat-request--check-window)
      (add-hook 'window-buffer-change-functions #'agent-chat-request--check-window)
      (add-hook 'post-command-hook #'agent-chat-request--check-window)
      (add-hook 'transient-exit-hook #'agent-chat-request--clear-window-hooks))))

(provide 'agent-chat-request)
;;; agent-chat-request.el ends here
