;;; agent-chat-view.el --- Own native Agent Chat window lifecycles -*- lexical-binding: t; -*-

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
;; Own the native message/draft pair and its atomic-window metadata.
;; Callers choose display policy, then use `agent-chat-view-show',
;; `agent-chat-view-replace' or `agent-chat-view-hide'.  No operation kills a
;; session or changes its draft, connection or queue.  Show/replace restore
;; the original complete layout on failure and re-signal the primary error.
;; `agent-chat-view-release' restores ordinary windows before core cleanup.
;; The core requires this library; declarations avoid a circular require.

;;; Code:

(require 'cl-lib)
(declare-function agent-chat-owner "agent-chat" (&optional buffer))
(declare-function agent-chat--message-buffer "agent-chat" ())
(declare-function agent-chat--prompt-window-size "agent-chat" (window total))
(declare-function agent-chat--render-queue "agent-chat" (window))
(declare-function agent-chat--render-history "agent-chat" (window))
(declare-function agent-chat--redraw "agent-chat" ())
(declare-function agent-chat--window-change "agent-chat" (window))
(defvar agent-chat--history-start)
(defvar persp--inhibit-buffer-association)

(defvar agent-chat-view--changing nil
  "Non-nil while a view transaction suppresses layout hooks.")

(defun agent-chat-view--panes (window)
  "Return WINDOW's (PROMPT HISTORY) pair, or nil for an unpaired window.
Use the live tree to validate pointers and recover missing or stale ones
following workspace restoration.  Existing pointers may address a forced
replacement that still needs to be released."
  (when (window-live-p window)
    (let* ((owner (agent-chat-owner (window-buffer window)))
           (next (window-next-sibling window))
           (prompt (if (and (window-live-p next)
                            (or (eq next (window-parameter window 'agent-chat-prompt-window))
                                (and owner (eq (window-buffer next) owner)
                                     (with-current-buffer (window-buffer window)
                                       (derived-mode-p 'agent-chat-view-mode)))))
                       next window))
           (history (window-prev-sibling prompt)))
      (when (and (window-live-p history)
                 (null (window-prev-sibling history))
                 (null (window-next-sibling prompt))
                 (= (car (window-edges history)) (car (window-edges prompt)))
                 (or (eq history (window-parameter prompt 'agent-chat-history-window))
                     (eq prompt (window-parameter history 'agent-chat-prompt-window))
                     (and owner (eq (window-buffer prompt) owner)
                          (eq (agent-chat-owner (window-buffer history)) owner)
                          (with-current-buffer (window-buffer history)
                            (derived-mode-p 'agent-chat-view-mode)))))
        (list prompt history)))))

(defun agent-chat-view-previous-buffer (&optional window)
  "Return the previous buffer for WINDOW's conversation view.
WINDOW defaults to the selected window.  Both panes share the draft
window's history.  Skip dead buffers and buffers owned by the current
conversation, including the reading pane created when splitting the view.
Return nil if there is no other live buffer; do not change window history."
  (setq window (or window (selected-window)))
  (unless (window-live-p window) (user-error "The target window is no longer live"))
  (let* ((prompt (or (car (agent-chat-view--panes window)) window))
         (current (window-buffer prompt))
         (owner (agent-chat-owner current)))
    (car (cl-find-if
          (lambda (entry)
            (let ((buffer (car entry)))
              (and (buffer-live-p buffer)
                   (not (eq buffer current))
                   (not (and owner (eq (agent-chat-owner buffer) owner))))))
          (window-prev-buffers prompt)))))

(defun agent-chat-view--remember (windows)
  "Remember draft points and message scroll positions in WINDOWS."
  (dolist (window windows)
    (when (window-live-p window)
      (with-current-buffer (window-buffer window)
        (when (agent-chat-owner)
          (goto-char (window-point window))
          (when (derived-mode-p 'agent-chat-view-mode)
            (setq agent-chat--history-start (window-start window))))))))

(defun agent-chat-view--transaction (window function)
  "Call FUNCTION atomically with respect to WINDOW's frame layout.
Restore native windows, parameters, selection and history on error or quit.
Keep the primary failure visible even if rollback itself fails."
  (unless (window-live-p window) (user-error "The target window is no longer live"))
  (let* ((configuration (current-window-configuration (window-frame window)))
         (parameters nil)
         (agent-chat-view--changing t))
    (walk-window-subtree
     (lambda (node)
       (push (list node (copy-tree (window-parameters node))
                   (when (window-live-p node) (copy-tree (window-prev-buffers node)))
                   (when (window-live-p node) (copy-sequence (window-next-buffers node))))
             parameters))
     (frame-root-window (window-frame window)) t)
    (condition-case failure
        (funcall function)
      ((error quit)
       (condition-case rollback
           (progn
             (set-window-configuration configuration)
             (dolist (entry parameters)
               (let ((node (car entry)) (saved (cadr entry)))
                 (when (window-valid-p node)
                   (dolist (param (window-parameters node))
                     (set-window-parameter node (car param) nil))
                   (dolist (param saved)
                     (set-window-parameter node (car param) (cdr param))))
                 (when (window-live-p node)
                   (set-window-prev-buffers node (nth 2 entry))
                   (set-window-next-buffers node (nth 3 entry))))))
         ((error quit)
          (display-warning 'agent-chat
                           (format "View rollback failed: %s" (error-message-string rollback))
                           :error)))
       (signal (car failure) (cdr failure))))))

(defun agent-chat-view--collapse (window &optional keep-both)
  "Release WINDOW's pair, keeping WINDOW and both buffers' reading positions.
With KEEP-BOTH, leave both windows in place after releasing the group."
  (when-let* ((panes (agent-chat-view--panes window)))
    (agent-chat-view--remember panes)
    ;; The reading pane's private buffer is omitted from Emacs window
    ;; history.  When this pane survives, carry over the logical view's
    ;; draft and its previous buffers before deleting the draft window.
    (let* ((prompt (car panes))
           (draft (window-buffer prompt)))
      (when (and (not keep-both) (not (eq window prompt))
                 (eq draft (agent-chat-owner draft)))
        (let ((place (with-current-buffer draft
                       (list draft (copy-marker (window-start prompt))
                             (copy-marker (window-point prompt)
                                          window-point-insertion-type)))))
          (set-window-prev-buffers
           window (cl-remove-duplicates
                   (cons place (append (window-prev-buffers prompt)
                                       (window-prev-buffers window)))
                   :key #'car :test #'eq :from-end t)))))
    (walk-window-subtree
     (lambda (child) (set-window-parameter child 'window-atom nil))
     (window-parent window) t)
    (dolist (pane panes)
      (dolist (parameter '(agent-chat-history-window agent-chat-prompt-window
                           agent-chat-view-buffer agent-chat-view-preview))
        (set-window-parameter pane parameter nil))
      (when (eq (window-parameter pane 'delete-window) #'agent-chat-view-hide)
        (set-window-parameter pane 'delete-window nil)))
    (unless keep-both
      (let* ((other (car (remq window panes)))
             (frame (window-frame window))
             (selected (eq (frame-selected-window frame) other))
             (ignore-window-parameters t))
        (delete-window other)
        (when selected (set-frame-selected-window frame window 'norecord))))))

(defun agent-chat-view--ensure (prompt)
  "Pair native PROMPT with this conversation's messages, returning the latter.
The parent is an atomic window: deleting or maximizing either child acts on
both.  Emacs can reuse either child to display another buffer.
The original window remains the prompt, retaining its buffer history."
  (let* ((history (cadr (agent-chat-view--panes prompt)))
         (buffer (agent-chat--message-buffer)))
    ;; Workspace snapshots from a dedicated pair can lack package parameters.
    (when (and history (eq (window-dedicated-p prompt) t)
               (eq (window-dedicated-p history) t)
               (not (window-parameter prompt 'agent-chat-view-buffer))
               (not (window-parameter history 'agent-chat-view-buffer)))
      (set-window-dedicated-p prompt nil)
      (set-window-dedicated-p history nil))
    (unless (and (window-live-p history)
                 (eq (window-parent prompt) (window-parent history)))
      (let* ((ignore-window-parameters t)
             (window-combination-limit t)
             (window-min-height 2)
             (size (agent-chat--prompt-window-size prompt (window-total-height prompt))))
        (setq history (split-window prompt size 'above))))
    (window-make-atom (window-parent prompt))
    (unless (eq (window-parameter history 'agent-chat-view-buffer) buffer)
      (display-buffer-record-window 'window history buffer))
    (set-window-parameter prompt 'agent-chat-view-buffer (current-buffer))
    (set-window-parameter history 'agent-chat-view-buffer buffer)
    (set-window-parameter prompt 'agent-chat-history-window history)
    (set-window-parameter history 'agent-chat-prompt-window prompt)
    (set-window-parameter prompt 'delete-window #'agent-chat-view-hide)
    (set-window-parameter history 'delete-window #'agent-chat-view-hide)
    (unless (eq (window-buffer history) buffer)
      (with-current-buffer (window-buffer history)
        (when (derived-mode-p 'agent-chat-view-mode)
          (goto-char (window-point history))
          (setq agent-chat--history-start (window-start history))))
      (set-window-dedicated-p history nil)
      (set-window-buffer history buffer)
      ;; The split initially showed the draft.  It is not a previous
      ;; destination for quit-window on this new reading pane.
      (set-window-prev-buffers
       history (assq-delete-all (current-buffer) (window-prev-buffers history)))
      (with-current-buffer buffer
        (set-window-point history (point))
        (set-window-start history agent-chat--history-start t)))
    ;; Reused or restored windows can retain another buffer's left gutter.
    (dolist (window (list prompt history))
      (let ((margins (window-margins window)))
        (when (car margins)
          (set-window-margins window 0 (cdr margins)))))
    (let* ((root (window-parent prompt))
           (desired (agent-chat--prompt-window-size prompt (window-total-height root)))
           (delta (- desired (window-total-height prompt))))
      (unless (= delta 0)
        (let ((ignore-window-parameters t))
          (window-resize prompt delta nil t))))
    history))

(defun agent-chat-view-show (owner &optional window norecord)
  "Show conversation OWNER in WINDOW, returning its draft window.
WINDOW defaults to the selected window; either pane of an existing view
addresses the entire view.  Keep focus and the original draft window.
NORECORD has the meaning used by `switch-to-buffer'.  Failures restore the
complete original layout.  Do not override an unrelated dedicated window."
  (unless (and (buffer-live-p owner) (eq owner (agent-chat-owner owner)))
    (user-error "Not an Agent Chat conversation buffer"))
  (setq window (or window (selected-window)))
  (unless (window-live-p window) (user-error "The target window is no longer live"))
  (let* ((panes (agent-chat-view--panes window))
         (prompt (or (car panes) window)))
    (when (and (window-dedicated-p prompt)
               (not (agent-chat-owner (window-buffer prompt))))
      (user-error "The target window is dedicated to another buffer"))
    (agent-chat-view--transaction
     prompt
     (lambda ()
       (agent-chat-view--remember (or panes (list prompt)))
       (set-window-dedicated-p prompt nil)
       (let ((draft-point (with-current-buffer owner (point))))
         (with-selected-window prompt
           (let ((switch-to-buffer-obey-display-actions nil))
             (switch-to-buffer owner norecord t)))
         ;; A former reading window can have a stale draft history entry.
         (set-window-point prompt draft-point))
       (with-current-buffer owner
         (agent-chat-view--ensure prompt)
         (agent-chat--redraw))
       (unless (and (window-live-p prompt)
                    (eq (window-buffer prompt) owner)
                    (agent-chat-view--panes prompt))
         (error "Agent Chat view was removed during display"))
       prompt))))

(defun agent-chat-view-replace (window buffer)
  "Replace WINDOW's entire conversation view with ordinary BUFFER.
Keep WINDOW, focus and all session data.  Release atomic metadata and
dedication only for an owned view.  Failures restore the complete old view.
Use `agent-chat-view-show' to display another conversation instead."
  (unless (buffer-live-p buffer) (user-error "The replacement buffer is no longer live"))
  (when (agent-chat-owner buffer) (user-error "Use agent-chat-view-show for conversations"))
  (agent-chat-view--transaction
   window
   (lambda ()
     (let ((owned (agent-chat-owner (window-buffer window))))
       (agent-chat-view--collapse window)
       (when owned (set-window-dedicated-p window nil)))
     (with-selected-window window
       (let ((switch-to-buffer-obey-display-actions nil))
         (switch-to-buffer buffer nil t)))
     window)))

(defun agent-chat-view-window (window)
  "Return the draft window representing WINDOW's complete conversation view.
Return WINDOW itself when it is an ordinary, unpaired window."
  (unless (window-live-p window) (user-error "The target window is no longer live"))
  (or (car (agent-chat-view--panes window)) window))

(defun agent-chat-view-swap (window-1 window-2 &optional size)
  "Swap WINDOW-1 and WINDOW-2, moving complete conversation views.
Either pane addresses its entire view.  Preserve reading positions, drafts
and session state, and follow the selected buffer and pane to its new
location.  SIZE has the meaning used by `window-swap-states'.
Both windows must belong to the same frame.  Unrelated dedicated windows
are left intact.  Failure restores the complete original layout."
  (let* ((first (agent-chat-view-window window-1))
         (second (agent-chat-view-window window-2)))
    (unless (eq (window-frame first) (window-frame second))
      (user-error "Cannot exchange views on different frames"))
    (unless (eq first second)
      (dolist (window (list first second))
        (when (and (window-dedicated-p window)
                   (not (agent-chat-owner (window-buffer window))))
          (user-error "Cannot exchange a window dedicated to another buffer")))
      (agent-chat-view--transaction
       first
       (lambda ()
         (let* ((panes-1 (agent-chat-view--panes first))
                (panes-2 (agent-chat-view--panes second))
                (selected (selected-window))
                (from-first (memq selected (or panes-1 (list first))))
                (from-second (memq selected (or panes-2 (list second))))
                (reading (or (eq selected (cadr panes-1))
                             (eq selected (cadr panes-2))))
                (positions
                 (mapcar
                  (lambda (panes)
                    (mapcar (lambda (pane)
                              (list (window-point pane) (window-start pane)
                                    (window-hscroll pane) (window-vscroll pane t)))
                            panes))
                  (list panes-2 panes-1))))
           (agent-chat-view--collapse first)
           (agent-chat-view--collapse second)
           (window-swap-states first second size)
           (cl-mapc
            (lambda (window saved)
              (when (agent-chat-owner (window-buffer window))
                (with-current-buffer (window-buffer window)
                  (agent-chat-view--ensure window)
                  (agent-chat--redraw))
                (cl-mapc
                 (lambda (pane position)
                   (set-window-point pane (nth 0 position))
                   (set-window-start pane (nth 1 position) t)
                   (set-window-hscroll pane (nth 2 position))
                   (set-window-vscroll pane (nth 3 position) t))
                 (agent-chat-view--panes window) saved)))
            (list first second) positions)
           (when-let* ((destination (cond (from-first second) (from-second first))))
             (select-window
              (if reading (cadr (agent-chat-view--panes destination)) destination)))))))))

(defun agent-chat-view-release (owner)
  "Release all visible views of conversation OWNER before it is killed.
Keep one ordinary window in each view's place, retaining the selected pane
when possible.  Use the draft window's last live, non-conversation buffer,
or `*scratch*' when there is none.  Unrelated windows keep their buffers.
OWNER must be live but may already have left Agent Chat mode.
This does not kill buffers or disconnect OWNER.  Each replacement restores
its frame layout on failure and re-signals the error."
  (unless (buffer-live-p owner)
    (user-error "The conversation buffer is no longer live"))
  (dolist (frame (frame-list))
    (dolist (window (window-list frame 'no-minibuffer))
      (when-let* (((window-live-p window))
                  (original (window-parameter window 'agent-chat-view-buffer))
                  ((or (eq original owner) (eq (agent-chat-owner original) owner))))
        (agent-chat-view--release-replacements (agent-chat-view--panes window)))
      (when (and (window-live-p window)
                 (or (eq owner (window-buffer window))
                     (eq owner (agent-chat-owner (window-buffer window)))))
        (let* ((panes (agent-chat-view--panes window))
               (prompt (or (car panes) window))
               (selected (frame-selected-window frame))
               (keep (if (memq selected panes) selected prompt))
               (previous
                (cl-find-if
                 (lambda (entry)
                   (and (buffer-live-p (car entry))
                        (not (eq owner (car entry)))
                        (with-current-buffer (car entry)
                          (not (derived-mode-p 'agent-chat-prompt-mode
                                               'agent-chat-view-mode
                                               'agent-chat-queue-mode)))))
                 (window-prev-buffers prompt))))
          (agent-chat-view-replace keep (or (car previous) (get-buffer-create "*scratch*")))
          ;; The retained reading pane may have a different buffer history.
          (when previous
            (set-window-start keep (nth 1 previous) t)
            (set-window-point keep (nth 2 previous))))))))

(defun agent-chat-view-hide (window)
  "Hide the entire conversation containing WINDOW without killing its buffers.
This is also the native `delete-window' handler.  A maximized pair leaves
one ordinary window.  Dead windows are already hidden and require no action."
  (when (window-live-p window)
    (let* ((panes (agent-chat-view--panes window))
           (prompt (car panes)) (history (cadr panes))
           (root (and prompt (or (window-atom-root prompt) (window-parent prompt))))
           (ignore-window-parameters t))
      (unless (window-valid-p root) (user-error "Window has no complete Agent Chat view"))
      (agent-chat-view--remember panes)
      (if (window-parent root)
          (delete-window root)
        (let ((replacement (other-buffer (window-buffer prompt) t (window-frame prompt))))
          (agent-chat-view--collapse history)
          (set-window-buffer history replacement))))))

(defun agent-chat-view--set-preview-buffer (window buffer)
  "Display BUFFER in the history WINDOW during a preview."
  (let ((persp--inhibit-buffer-association t)
        (dedicated (window-dedicated-p window)))
    (set-window-dedicated-p window nil)
    (unwind-protect
        (set-window-buffer window buffer t)
      (set-window-dedicated-p window dedicated))))

(defun agent-chat-view-switch-preview (history preview)
  "Switch HISTORY to PREVIEW within one temporary view.
Switch back to the first buffer before calling its restore function."
  (agent-chat-view--set-preview-buffer history preview)
  (set-window-parameter history 'agent-chat-view-preview preview)
  (set-window-hscroll history 0)
  (set-window-vscroll history 0))

(defun agent-chat-view-preview (history preview)
  "Show PREVIEW in paired HISTORY and return a function to restore it."
  (let ((buffer (window-buffer history))
        (point (with-current-buffer (window-buffer history)
                 (copy-marker (window-point history))))
        (start (with-current-buffer (window-buffer history)
                 (copy-marker (window-start history))))
        (hscroll (window-hscroll history))
        (vscroll (window-vscroll history t))
        (previous (copy-tree (window-prev-buffers history)))
        (next (copy-sequence (window-next-buffers history))))
    (agent-chat-view-switch-preview history preview)
    (lambda ()
      (unwind-protect
          (when (and (window-live-p history)
                     (eq (window-parameter history 'agent-chat-view-preview) preview))
            (set-window-parameter history 'agent-chat-view-preview nil)
            (when (and (eq (window-buffer history) preview) (buffer-live-p buffer))
              (agent-chat-view--set-preview-buffer history buffer)
              (set-window-point history point)
              (set-window-start history start t)
              (set-window-hscroll history hscroll)
              (set-window-vscroll history vscroll t)
              (set-window-prev-buffers history previous)
              (set-window-next-buffers history next)))
        (set-marker point nil)
        (set-marker start nil)))))

(defun agent-chat-view--previewing-p (window)
  "Return non-nil while WINDOW is showing its temporary transcript preview."
  (and (window-live-p window)
       (eq (window-buffer window) (window-parameter window 'agent-chat-view-preview))))

(defun agent-chat-view--release-replacements (panes)
  "Release PANES when Emacs has displayed new buffers in the pair.
Keep every repurposed window, including its new buffer and display settings."
  (let ((changed
         (cl-remove-if-not
          (lambda (pane)
            (and (not (agent-chat-view--previewing-p pane))
                 (if-let* ((expected (window-parameter pane 'agent-chat-view-buffer)))
                     (not (eq (window-buffer pane) expected))
                   ;; Views restored without parameters can recover their
                   ;; pairing from the live buffers and window tree.
                   (not (agent-chat-owner (window-buffer pane))))))
          panes)))
    (when changed (agent-chat-view--collapse (car changed) (cdr changed)))))

(defun agent-chat-view-select-prompt (owner)
  "Select OWNER's draft, honoring buffer switches pending redisplay."
  (let ((window (get-buffer-window owner)))
    (agent-chat-view--release-replacements (agent-chat-view--panes window))
    (if (window-live-p window)
        (select-window window)
      (pop-to-buffer owner))))

(defun agent-chat-view-refresh (owner)
  "Refit and render live windows still displaying OWNER.
Recheck window ownership after rendering because callbacks can remove or
repurpose windows.  Never carry a dead window into geometry operations."
  (with-current-buffer owner
    (when-let* ((prompts (get-buffer-window-list owner nil t)))
      (agent-chat--render-queue
       (car (sort prompts (lambda (a b) (< (window-body-width a)
                                          (window-body-width b)))))))
    (let (histories)
      (dolist (prompt (get-buffer-window-list owner nil t))
        ;; Output can arrive after a buffer switch but before redisplay runs
        ;; the frame's window change hook.  Honor the switch first.
        (agent-chat-view--release-replacements (agent-chat-view--panes prompt))
        (when (and (window-live-p prompt)
                   (eq (window-buffer prompt) owner)
                   (not (agent-chat-view--previewing-p
                         (cadr (agent-chat-view--panes prompt)))))
          (push (agent-chat-view--ensure prompt) histories)))
      (setq histories
            (cl-remove-if-not
             (lambda (window)
               (and (window-live-p window)
                    (eq (agent-chat-owner (window-buffer window)) owner))) histories))
      (when histories
        (agent-chat--render-history
         (car (sort histories (lambda (a b) (< (window-body-width a)
                                              (window-body-width b))))))))))

(defun agent-chat-view-maintain-frame (frame)
  "Repair native views after buffer replacement or workspace restore in FRAME."
  (unless agent-chat-view--changing
    ;; Release replacements first, independent of the selected pane's
    ;; position in `window-list'.  Otherwise a redraw could overwrite them.
    (dolist (window (window-list frame 'no-minibuffer))
      (agent-chat-view--release-replacements (agent-chat-view--panes window)))
    (dolist (window (window-list frame 'no-minibuffer))
      (when-let* (((window-live-p window))
                  (buffer (window-buffer window))
                  (owner (agent-chat-owner buffer)))
        (cond
         ((eq buffer owner) (agent-chat--window-change window))
         ;; Native quit/restore can bring back the previously visible reading
         ;; buffer after its draft window was collapsed.
         ((and (eq buffer (buffer-local-value 'agent-chat--history-buffer owner))
               (not (agent-chat-view--panes window)))
          (let ((reading (eq window (frame-selected-window frame))))
            (agent-chat-view-show owner window t)
            (when reading
              (set-frame-selected-window
               frame (window-parameter window 'agent-chat-history-window) 'norecord)))))))))

(provide 'agent-chat-view)
;;; agent-chat-view.el ends here
