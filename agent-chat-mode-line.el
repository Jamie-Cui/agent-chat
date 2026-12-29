;;; agent-chat-mode-line.el --- Global agent activity -*- lexical-binding: t; -*-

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
;; Show live Agent Chat conversations as (A3 ⠋2 ? !).  A counts all composer
;; buffers.  The spinner marks busy sessions, ? marks sessions waiting for input,
;; and ! marks failed or disconnected sessions.  Status counts of one are
;; omitted.
;; Cache counts outside redisplay.  The spinner formats cached counts.

;;; Code:

(require 'cl-lib)
(require 'agent-chat)
(require 'subr-x)

(defgroup agent-chat-mode-line nil
  "Global Agent Chat activity in the mode line."
  :group 'mode-line-faces)

(defcustom agent-chat-mode-line-spinner-interval 0.12
  "Seconds between activity spinner frames."
  :type 'number :group 'agent-chat-mode-line)

(defface agent-chat-mode-line-active-face
  '((t (:inherit warning :weight bold)))
  "Face used for running agent work."
  :group 'agent-chat-mode-line)

(defface agent-chat-mode-line-attention-face
  '((t (:inherit error :weight bold)))
  "Face used for failed or disconnected sessions."
  :group 'agent-chat-mode-line)

(defface agent-chat-mode-line-label-face
  '((t (:inherit shadow :weight bold)))
  "Face used for the total number of agent buffers."
  :group 'agent-chat-mode-line)

(defconst agent-chat-mode-line--spinner-frames
  ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"])
(defvar agent-chat-mode-line--spinner-index 0)
(defvar agent-chat-mode-line--spinner-timer nil)
(defvar agent-chat-mode-line--installed nil)
(defvar agent-chat-mode-line--entry nil
  "Cached [total running waiting failed background render] counts and UI.")
(defvar-local agent-chat-mode-line--counted nil
  "Pair of status and background task count last included for this composer.")
(defvar agent-chat-mode-line-mode)

(defvar agent-chat-mode-line--mode-line
  '(:eval (agent-chat-mode-line--render)))
(put 'agent-chat-mode-line--mode-line 'risky-local-variable t)

(defun agent-chat-mode-line--status ()
  "Classify this conversation as running, waiting, failed or ready."
  (let* ((session agent-chat--session)
         (phase (and session (agent-chat--session-phase session)))
         (state (and agent-chat--state (agent-chat--state-status agent-chat--state))))
    (cond
     ((and session (or (agent-chat--session-requests session)
                       (eq phase 'authentication-required))) 'waiting)
     ((or (memq phase '(failed disconnected))
          (and session (agent-chat--session-stopped session))) 'failed)
     ((or (memq phase '(connecting authenticating))
          (and session (agent-chat--session-cancelling session))
          (eq state 'running)) 'running)
     ((eq state 'failed) 'failed)
     (t 'ready))))

(defun agent-chat-mode-line--count-suffix (count)
  "Return COUNT as a suffix only when greater than one."
  (if (> count 1) (number-to-string count) ""))

(defun agent-chat-mode-line--build-render (entry)
  "Format cached activity ENTRY with the current spinner frame."
  (let ((parts (list (propertize (format "A%d" (aref entry 0))
                                 'face 'agent-chat-mode-line-label-face))))
    (cl-loop for index from 1 to 3
             for symbol in (list (aref agent-chat-mode-line--spinner-frames
                                       agent-chat-mode-line--spinner-index) "?" "!")
             for face in '(agent-chat-mode-line-active-face
                           warning agent-chat-mode-line-attention-face)
             when (> (aref entry index) 0)
             do (push (propertize
                       (concat symbol (agent-chat-mode-line--count-suffix (aref entry index)))
                       'face face)
                      parts))
    (when (> (aref entry 4) 0)
      (push (propertize (format "BG%d" (aref entry 4))
                        'face 'agent-chat-mode-line-active-face)
            parts))
    (string-join (nreverse parts) " ")))

(defun agent-chat-mode-line--spinner-tick ()
  "Advance the cached activity indicator."
  (when-let* ((entry agent-chat-mode-line--entry))
    (setq agent-chat-mode-line--spinner-index
          (% (1+ agent-chat-mode-line--spinner-index)
             (length agent-chat-mode-line--spinner-frames)))
    (aset entry 5 (agent-chat-mode-line--build-render entry))
    (force-mode-line-update t)))

(defun agent-chat-mode-line--stop-spinner ()
  "Stop the shared activity timer."
  (when (timerp agent-chat-mode-line--spinner-timer)
    (cancel-timer agent-chat-mode-line--spinner-timer))
  (setq agent-chat-mode-line--spinner-timer nil
        agent-chat-mode-line--spinner-index 0))

(defun agent-chat-mode-line--contribution ()
  "Return this composer's status and number of background tasks."
  (let ((tasks (agent-chat--background-tasks agent-chat--session)))
    (cons (agent-chat-mode-line--status) (if (vectorp tasks) (length tasks) 0))))

(defun agent-chat-mode-line--collect (excluded-buffer)
  "Count all composer buffers except EXCLUDED-BUFFER."
  (let ((entry (vector 0 0 0 0 0 nil)))
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer) (not (eq buffer excluded-buffer))
                 (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                          'agent-chat-prompt-mode))
        (with-current-buffer buffer
          (setq agent-chat-mode-line--counted (agent-chat-mode-line--contribution))
          (cl-incf (aref entry 0))
          (cl-incf (aref entry 4) (cdr agent-chat-mode-line--counted))
          (pcase (car agent-chat-mode-line--counted)
            ('running (cl-incf (aref entry 1)))
            ('waiting (cl-incf (aref entry 2)))
            ('failed (cl-incf (aref entry 3)))))))
    entry))

(defun agent-chat-mode-line--refresh (&optional excluded-buffer)
  "Refresh global activity, omitting EXCLUDED-BUFFER when it is closing."
  (let ((entry (agent-chat-mode-line--collect excluded-buffer)))
    (if (> (aref entry 1) 0)
        (unless (timerp agent-chat-mode-line--spinner-timer)
          (setq agent-chat-mode-line--spinner-timer
                (run-at-time agent-chat-mode-line-spinner-interval
                             agent-chat-mode-line-spinner-interval
                             #'agent-chat-mode-line--spinner-tick)))
      (agent-chat-mode-line--stop-spinner))
    (aset entry 5 (agent-chat-mode-line--build-render entry))
    (setq agent-chat-mode-line--entry entry))
  (force-mode-line-update t))

(defconst agent-chat-mode-line--update-functions
  '(agent-chat--publish agent-chat--begin-connection agent-chat--disconnect)
  "Functions after which conversation activity may have changed.")

(defun agent-chat-mode-line--refresh-h (&rest arguments)
  "Refresh on connection changes or when a composer's counts change.
Connection callbacks have ARGUMENTS and may run outside their composer.
Ordinary streaming publishes have none and rarely affect the indicator."
  (when (and agent-chat-mode-line-mode
             (or arguments
                 (not (derived-mode-p 'agent-chat-prompt-mode))
                 (not (equal agent-chat-mode-line--counted
                             (agent-chat-mode-line--contribution)))))
    (agent-chat-mode-line--refresh)))

(defun agent-chat-mode-line--leave-buffer-h ()
  "Exclude a composer before it is killed or changes major mode."
  (when (derived-mode-p 'agent-chat-prompt-mode)
    (setq agent-chat-mode-line--counted nil)
    (agent-chat-mode-line--refresh (current-buffer))))

(defun agent-chat-mode-line--render ()
  "Return the cached global activity indicator."
  (concat " ("
          (if agent-chat-mode-line--entry
              (aref agent-chat-mode-line--entry 5)
            (propertize "A0" 'face 'agent-chat-mode-line-label-face))
          ") "))

(defun agent-chat-mode-line--enable ()
  "Install global activity tracking and the mode-line construct."
  (unless agent-chat-mode-line--installed
    (setq agent-chat-mode-line--installed t)
    (dolist (function agent-chat-mode-line--update-functions)
      (advice-add function :after #'agent-chat-mode-line--refresh-h))
    (add-hook 'agent-chat-prompt-mode-hook #'agent-chat-mode-line--refresh-h)
    (add-hook 'kill-buffer-hook #'agent-chat-mode-line--leave-buffer-h)
    (add-hook 'change-major-mode-hook #'agent-chat-mode-line--leave-buffer-h)
    (unless (listp global-mode-string) (setq global-mode-string (list global-mode-string)))
    (unless (stringp (car global-mode-string)) (push "" global-mode-string))
    (add-to-list 'global-mode-string 'agent-chat-mode-line--mode-line t)
    (agent-chat-mode-line--refresh)))

(defun agent-chat-mode-line--disable ()
  "Remove activity tracking and its indicator."
  (when agent-chat-mode-line--installed
    (setq agent-chat-mode-line--installed nil
          agent-chat-mode-line--entry nil)
    (dolist (function agent-chat-mode-line--update-functions)
      (advice-remove function #'agent-chat-mode-line--refresh-h))
    (remove-hook 'agent-chat-prompt-mode-hook #'agent-chat-mode-line--refresh-h)
    (remove-hook 'kill-buffer-hook #'agent-chat-mode-line--leave-buffer-h)
    (remove-hook 'change-major-mode-hook #'agent-chat-mode-line--leave-buffer-h)
    (setq global-mode-string (delq 'agent-chat-mode-line--mode-line global-mode-string))
    (agent-chat-mode-line--stop-spinner)
    (force-mode-line-update t)))

;;;###autoload
(define-minor-mode agent-chat-mode-line-mode
  "Show the global Agent Chat buffer count and activity."
  :init-value nil :global t :group 'agent-chat-mode-line
  (if agent-chat-mode-line-mode
      (agent-chat-mode-line--enable)
    (agent-chat-mode-line--disable)))

;; Rebuild cached text and counts when reloading an enabled indicator.
(when agent-chat-mode-line--installed
  (agent-chat-mode-line--refresh))

(provide 'agent-chat-mode-line)
;;; agent-chat-mode-line.el ends here
