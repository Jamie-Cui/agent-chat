;;; agent-chat-prompt-suggestions.el --- Suggest drafts in Agent Chat -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; Version: 0.1.0
;; URL: https://github.com/Jamie-Cui/agent-chat
;; Keywords: tools, processes
;; Package-Requires: ((emacs "30.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Keep a predicted follow-up next to the draft until the user inserts it
;; or starts writing a different prompt.  Insertion uses ordinary buffer text.

;;; Code:

(defvar agent-chat--session)
(defvar agent-chat--queue)
(declare-function agent-chat--live-p "agent-chat" (session))
(declare-function agent-chat--session-agent "agent-chat" (session))
(declare-function agent-chat--session-buffer "agent-chat" (session))
(declare-function agent-chat--session-busy "agent-chat" (session))
(declare-function agent-chat--session-client "agent-chat" (session))
(declare-function agent-chat--session-id "agent-chat" (session))
(declare-function agent-chat--session-phase "agent-chat" (session))
(declare-function codex-acp-request-prompt-suggestion "codex-acp"
                  (client session-id turn-id success failure))

(defcustom agent-chat-prompt-suggestions nil
  "Whether to predict a follow-up for empty Emacs Codex drafts.
Each eligible turn can incur an extra model request.  A suggestion can
be inserted with `agent-chat-insert-prompt-suggestion'."
  :type 'boolean
  :group 'agent-chat)

(defvar-local agent-chat-prompt-suggestions--text nil)
(defvar-local agent-chat-prompt-suggestions--pending nil
  "Identity of the pending suggestion, with its cancellation function in the cdr.")

(defun agent-chat-prompt-suggestions--eligible-p (session)
  "Whether this conversation can show a suggestion from SESSION."
  (and agent-chat-prompt-suggestions session (agent-chat--live-p session)
       (eq (agent-chat--session-phase session) 'ready)
       (not (agent-chat--session-busy session))
       (not agent-chat--queue)
       (zerop (buffer-size))))

(defun agent-chat-prompt-suggestions--current ()
  "Return this conversation's available suggestion, if any."
  (when (and agent-chat-prompt-suggestions--text
             (agent-chat-prompt-suggestions--eligible-p agent-chat--session))
    agent-chat-prompt-suggestions--text))

(defun agent-chat-prompt-suggestions--clear ()
  "Release the current suggestion and any pending work in this buffer."
  (let ((cancel (cdr agent-chat-prompt-suggestions--pending))
        (visible agent-chat-prompt-suggestions--text))
    (setq agent-chat-prompt-suggestions--pending nil
          agent-chat-prompt-suggestions--text nil)
    (when cancel (funcall cancel))
    (when visible (force-mode-line-update))))

(defun agent-chat-prompt-suggestions--draft-changed (&rest _change)
  "Withdraw the suggestion when the draft gains text or an attachment."
  (when (and (or agent-chat-prompt-suggestions--text agent-chat-prompt-suggestions--pending)
             (> (buffer-size) 0))
    (agent-chat-prompt-suggestions--clear)))

(defun agent-chat-prompt-suggestions--receive (buffer session request text)
  "Offer TEXT for REQUEST from SESSION if it still belongs to BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq request agent-chat-prompt-suggestions--pending)
        (setq agent-chat-prompt-suggestions--pending nil)
        (when (and text (agent-chat-prompt-suggestions--eligible-p session))
          (setq agent-chat-prompt-suggestions--text text)
          (force-mode-line-update))))))

(defun agent-chat-prompt-suggestions--request (buffer session turn-id request)
  "Request a suggestion for SESSION's TURN-ID in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq request agent-chat-prompt-suggestions--pending)
        (if (not (agent-chat-prompt-suggestions--eligible-p session))
            (setq agent-chat-prompt-suggestions--pending nil)
          (let ((cancel (codex-acp-request-prompt-suggestion
                         (agent-chat--session-client session) (agent-chat--session-id session) turn-id
                         (lambda (text)
                           (agent-chat-prompt-suggestions--receive buffer session request text))
                         (lambda (_error)
                           (agent-chat-prompt-suggestions--receive buffer session request nil)))))
            (when (eq request agent-chat-prompt-suggestions--pending)
              (if cancel (setcdr request cancel)
                (setq agent-chat-prompt-suggestions--pending nil)))))))))

(defun agent-chat-prompt-suggestions--schedule (session turn-id)
  "Consider predicting a follow-up after SESSION completes TURN-ID."
  (when (and agent-chat-prompt-suggestions
             (eq (agent-chat--session-agent session) 'codex)
             (stringp turn-id)
             (fboundp 'codex-acp-request-prompt-suggestion)
             (not agent-chat-prompt-suggestions--pending)
             (not agent-chat--queue))
    ;; The submission command may still need to clear its just-sent draft.
    (let* ((request (list nil))
           (timer (run-at-time 0 nil #'agent-chat-prompt-suggestions--request
                               (current-buffer) session turn-id request)))
      (setcdr request (lambda () (cancel-timer timer)))
      (setq agent-chat-prompt-suggestions--pending request))))

(provide 'agent-chat-prompt-suggestions)
;;; agent-chat-prompt-suggestions.el ends here
