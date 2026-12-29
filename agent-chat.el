;;; agent-chat.el --- Standalone ACP agent workspace with Ebox -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Jamie Cui
;; Author: Jamie Cui <jamie.cui@outlook.com>
;; Assisted-by: Codex:GPT-6
;; Maintainer: Jamie Cui <jamie.cui@outlook.com>
;; Version: 0.1.0
;; URL: https://github.com/Jamie-Cui/agent-chat
;; Keywords: tools, processes
;; Package-Requires: ((emacs "30.1") (acp "0.17.1") (ebox "3.0.0") (transient "0.11.0") (acp-collection "0.1.0"))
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
;; M-x agent-chat starts a standalone conversation, with Codex or Magent.
;; One editable buffer owns its connection, session model and native draft.
;; Its private read-only message buffer lives in the upper native window.
;; An atomic window group keeps both panes together on close and maximize.
;; Native window navigation, movement, scrolling, selection and undo apply.
;; In messages, C-n/C-p move between message and process-group block starts.
;; TAB toggles headings and collapses the innermost detail from its body.
;; i or C-c C-e edits a reply.  C-c C-v reviews the Diff, C-c C-k cancels.
;; C-c C-c attaches a note to the draft for the next explicit submission.
;; Messages follow output only at the bottom; active selections defer refresh.
;; Normal RET sends; insert RET adds a newline.
;; C-c C-c interrupts, and ? (normal) / C-c ? opens the native transient.
;; C-g returns Evil editing states to normal.
;; C-c RET selects an advertised setting, including legacy models and modes.
;; Choosing a model then offers its advertised reasoning effort, when available.
;; /permissions selects a permission mode in a Transient popup.  C-c C-p or
;; /approvals opens pending approvals and questions.  Requests open automatically only
;; while their Agent Chat window is selected, the editor is idle, and no other menu or
;; minibuffer is active.  Requests appear in arrival order within each session;
;; q or switching away defers without deciding.  C-c C-p reopens deferred ones.
;; C-p/C-n switch requests.  For questions, toggle choices by number and
;; press RET to submit.  Permission bypass never answers a question.
;; Approvals show directory/command details above Respond, Requests and Inspect
;; columns: y allows once, a allows longer when offered, d rejects, p/N move
;; between requests, v opens full details, and x explicitly cancels a request.
;; The header shows the advertised permission mode and pending request count.
;; Pending approvals stay out of the messages; the header tooltip shows
;; C-c C-p to reopen them.  Responses and details live in the approval popup.
;; Granted approvals join the collapsible process summary; rejected and
;; cancelled requests remain visible outside it.  Full history is retained.
;; ! in an approval or ? menu toggles session bypass, after confirmation when
;; enabling.  Bypass uses only advertised allow_once options; ? ! restores
;; prompts.  A new connection starts with bypass off.
;; Emacs Codex file tools ask for extra directory access in the same approval
;; popup: y allows for this turn, a until reconnect, d rejects.  Directory
;; grants never bypass approval.  Approval retries the operation in the same turn;
;; the conversation and draft stay intact.  Each grant expires at its chosen scope.
;; While a turn runs, submitted prompts queue in FIFO order.  Use ? Queue
;; to edit or withdraw pending prompts.  Steer adds a queued prompt to the
;; active Emacs Codex, Magent or Antigravity CLI turn.  Interruptions and failures
;; pause the queue; reconnecting never automatically replays pending prompts.
;; Use the queue panel's Continue button or ? R to continue automatic delivery.
;; In the queue list, d withdraws, e edits, s steers, r resumes and c clears.
;; Edit takes a pending prompt back into the empty main draft, including images.
;; Send or clear an existing draft first.  Other queued prompts keep flowing;
;; resubmitting the edited draft appends it to the queue as a new prompt.
;; Pending prompts live only in memory; closing or exiting asks to discard.
;; Yank, Evil paste and C-c C-y can attach clipboard images to the draft.
;; On macOS, TIFF-only clipboard images are converted with `pngpaste'.
;; Draft attachments are clickable links.  C-c C-v and Embark preview them.
;; Sent attachments appear as thumbnails in the message pane.
;; Delete/undo works normally.  Drafts and queued prompts own their image data
;; in memory, including for TRAMP sessions; pasting never sends a message.
;; Type / for local and agent commands, or $ for advertised skills; TAB
;; completes with descriptions.  /skill inserts a skill using a picker.
;; A leading $skill is sent as /$skill, the ACP skill-command spelling;
;; inline mentions and existing /$skill commands are sent unchanged.
;; Agent commands take precedence over local commands with the same name.
;; Markdown links show their labels; click or RET visits a file/line or URL.
;; Embark, when installed, recognizes their destinations rather than labels.
;; Invoking from a project file reuses its conversation and appends the current
;; line/selection as context.  C-u or `agent-chat-new' starts a fresh session.
;; C-c C-n starts a fresh session with the current agent in the same workspace;
;; C-u C-c C-n lets you choose another agent.
;; C-c C-r renames the session title in either pane, preserving the draft.
;; Outside a project, reuse a general conversation on the same host.  Its
;; initial directory remains the command cwd; file references are absolute.
;; Remote Codex projects use codex-acp.el: Codex runs locally and Emacs runs
;; approved workspace tools through TRAMP.  No remote codex-acp is needed.
;; M-x revert-buffer rebuilds the view and retries failed formula previews,
;; retaining the connection, conversation, draft and undo history.
;; Offline ERT suites live in the source checkout's test/ directory.
;; (agent-chat-setup) installs bindings without starting an agent.
;; Interactive startup lists saved sessions alongside New session when the
;; backend can list and restore them.
;; The source window stays visible until a session is chosen; cancelling a
;; new picker releases its hidden buffer and connection.  Local history also
;; includes native Codex App/CLI sessions from the same project when
;; supported by the configured backend.
;; Use `agent-chat-open-history' to reopen the picker or enter a session ID.
;; Client-side filesystem and terminal requests remain outside this frontend.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'warnings)
(require 'map)
(require 'iso8601)
(require 'font-lock)
(require 'browse-url)
(require 'url-util)
(require 'treesit)
(require 'transient)
(require 'tabulated-list)
(require 'acp)
(require 'agent-chat-archive)
(require 'agent-chat-prompt-suggestions)
(require 'agent-chat-quota)
(require 'agent-chat-request)
(require 'agent-chat-selection)
(require 'agent-chat-view)
(require 'agent-chat-note)
(require 'project)
(require 'dired)
(require 'editor-context)
(require 'tramp)
(require 'image)
(require 'yank-media)
(require 'acp-image)
(require 'ebox)
(require 'org-latex-preview nil t)

(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function treesit-node-check "treesit.c" (node property))
(declare-function org-latex-preview-place "org-latex-preview"
                  (processing-type entries &optional numbering-offsets latex-preamble))
(declare-function org-latex-preview-clear-cache "org-latex-preview"
                  (&optional beg end clear-entire-cache))
(defvar org-inhibit-startup)
(defvar org-latex-preview-process-default)
(defvar org-latex-preview-process-finish-functions)
(defvar org-latex-preview-preamble)
(defvar org-latex-preview-compiler-command-map)

(declare-function evil-local-mode "evil" (&optional arg))
(declare-function evil-normal-state "evil" (&optional arg))
(declare-function evil-normal-state-p "evil" ())
(declare-function evil-visual-state-p "evil" ())
(declare-function evil-visual-type "evil-states" (&optional selection))
(defvar evil-move-cursor-back)
(defvar evil--cursor-after)
(defvar evil-last-paste)
(declare-function evil-force-normal-state "evil-commands" ())
(declare-function evil-normalize-keymaps "evil-core" (&optional state))
(declare-function evil-change-state "evil" (state &optional message))
(declare-function evil-define-key* "evil" (state keymap key def &rest bindings))
(declare-function ert-select-tests "ert" (selector universe))
(declare-function ert-delete-test "ert" (test-name))
(declare-function ert-test-name "ert" (test))
(declare-function ert-stats-completed-expected "ert" (stats))
(declare-function ert-stats-completed-unexpected "ert" (stats))
(declare-function ert-stats-skipped "ert" (stats))
(declare-function ert-test-most-recent-result "ert" (test))
(declare-function ert-test-failed-p "ert" (result))
(declare-function ert-test-result-with-condition-condition "ert" (result))
(declare-function ns-insert-working-text "ns-win" ())
(declare-function ns-delete-working-text "ns-win" ())
(declare-function codex-acp-agent-capabilities "codex-acp" (client))
(declare-function codex-acp-request-prompt-suggestion "codex-acp"
                  (client session-id turn-id success failure))
(defvar ns-working-overlay)
(defvar ns-working-text)

;;;; Request state and formatting

(defgroup agent-chat nil
  "Standalone ACP sessions with an Agent Chat frontend."
  :group 'applications)

(defcustom agent-chat-render-math t
  "Preview complete LaTeX formulas using Org's asynchronous preview engine.
Supports \\(…\\), \\[…\\], $…$ and $$…$$ outside code.  Compilation is
asynchronous and cached by `org-latex-preview' (Org 10 or newer), using its
compiler, preamble, packages and appearance settings.  Missing support,
incomplete or unsupported formulas leave the original source visible.
Commands, environments and macros follow Org's configuration without a
separate allowlist.  Formula source is trusted as in an Org document;
compilation disables shell escape.  No packages are installed automatically."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-render-mermaid t
  "Preview complete Mermaid fences as SVG using the locally installed mmdc.
Emacs needs SVG image support.  RET or Embark opens a zoomable image buffer.
Render asynchronously and cache images.  Missing tools or rendering failures
leave code visible; `revert-buffer' retries failures.  Copying a preview
restores its fenced source.  No packages are installed automatically."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-process-groups-expand-by-default nil
  "Whether consecutive tool and thought entries start expanded as a group.
When nil, show one summary with counts for the whole group.  When non-nil,
show each entry's summary; its detailed content still expands separately.
Clicking a group overrides this default for that group in the current buffer.
Changes apply to untouched groups in existing panes on the next redraw.
Expand a group or entry before selecting its detailed text for copying."
  :type 'boolean
  :group 'agent-chat)

(defcustom agent-chat-prompt-time-format
  '("[%Y-%m-%d %a %H:%M]" "[%m-%d %H:%M]" "[%H:%M]")
  "Local send time shown at the top right of each user message.
Use a single `format-time-string' format, or a list in order of
preference.  The first single-line result that fits beside at least
24 columns of prompt text is used.  Nil hides the time column.
Changes apply on the next redraw."
  :type '(choice (const :tag "Hide timestamps" nil)
                 (string :tag "One format")
                 (repeat :tag "Formats in order of preference" string))
  :group 'agent-chat)

(defcustom agent-chat-stream-refresh-interval 0.1
  "Minimum pause in seconds between streamed history renders.
Long renders allow twice their own duration for input before the next one.
Zero disables batching.  Completion, errors and permissions refresh at once."
  :type 'number
  :group 'agent-chat)

(defface agent-chat-header '((t :inherit shadow :weight normal :slant normal))
  "Quiet session metadata in the fixed header." :group 'agent-chat)
(defconst agent-chat--user-face-spec
  '((((class color) (background dark))
     :inherit font-lock-keyword-face :background "#1b2433" :weight bold :extend t)
    (((class color) (background light))
     :inherit font-lock-keyword-face :background "#eaf0f6" :weight bold :extend t)
    (t :inherit font-lock-keyword-face :weight bold :extend t)))
(defface agent-chat-user agent-chat--user-face-spec
  "Subdued blue message blocks, distinct from the native region selection.
The background covers references and blank lines; Visual uses `region'."
  :group 'agent-chat)
(defface agent-chat-muted '((t :inherit shadow))
  "Process summaries and secondary information." :group 'agent-chat)
(defface agent-chat-error '((t :inherit error))
  "Failed requests and tools." :group 'agent-chat)
(defface agent-chat-queue-panel
  '((((class color) (background dark)) :inherit default :background "#172b35")
    (((class color) (background light)) :inherit default :background "#eaf4fa")
    (t :inherit default))
  "Background of the pending prompt panel." :group 'agent-chat)
(defface agent-chat-queue-title '((t :inherit font-lock-keyword-face :weight bold))
  "Queue heading and row numbers." :group 'agent-chat)
(defface agent-chat-queue-control '((t :inherit link :weight bold))
  "Clickable actions on pending prompts." :group 'agent-chat)
(defconst agent-chat--code-face-spec
  '((((class color) (background dark)) :inherit default :background "#181818" :weight normal)
    (((class color) (background light)) :inherit default :background "#f1f1f1" :weight normal)
    (t :inherit default :weight normal)))
(defface agent-chat-code agent-chat--code-face-spec
  "Code background using the current buffer's font and native syntax faces."
  :group 'agent-chat)

(defface agent-chat-code-block '((t :inherit agent-chat-code :extend t))
  "Background extending across fenced and indented code blocks."
  :group 'agent-chat)

(defcustom agent-chat-code-language-modes
  '(("go" go-ts-mode go-mode) ("golang" go-ts-mode go-mode)
    ("sh" sh-mode) ("shell" sh-mode) ("bash" bash-ts-mode sh-mode) ("zsh" sh-mode)
    ("python" python-ts-mode python-mode) ("py" python-ts-mode python-mode)
    ("elisp" emacs-lisp-mode) ("emacs-lisp" emacs-lisp-mode) ("lisp" lisp-mode)
    ("c" c-ts-mode c-mode) ("cpp" c++-ts-mode c++-mode) ("c++" c++-ts-mode c++-mode)
    ("rust" rust-ts-mode rust-mode) ("ruby" ruby-ts-mode ruby-mode)
    ("js" js-ts-mode js-mode) ("javascript" js-ts-mode js-mode)
    ("ts" typescript-ts-mode typescript-mode) ("typescript" typescript-ts-mode typescript-mode)
    ("tsx" tsx-ts-mode) ("json" json-ts-mode js-json-mode)
    ("yaml" yaml-ts-mode yaml-mode) ("yml" yaml-ts-mode yaml-mode)
    ("toml" toml-ts-mode) ("html" mhtml-mode) ("css" css-ts-mode css-mode)
    ("sql" sql-mode) ("diff" diff-mode) ("makefile" makefile-mode))
  "Installed major modes to try for each fenced code language.
Only explicitly mapped languages invoke a mode.  Tree-sitter candidates
are used only when their grammar is already available; nothing is installed."
  :type '(alist :key-type string :value-type (repeat function))
  :group 'agent-chat)

(defvar-local agent-chat--code-cache nil
  "Bounded cache of native syntax faces for unchanged code blocks.")

(defun agent-chat--code-mode (language)
  "Resolve LANGUAGE to an installed native mode, without prompting."
  (let ((name (downcase (or (car (split-string (or language "") "[ \t]+" t)) ""))))
    (seq-find
     (lambda (mode)
       (and (fboundp mode)
            (or (not (string-suffix-p "-ts-mode" (symbol-name mode)))
                (and (fboundp 'treesit-language-available-p)
                     (treesit-language-available-p
                      (or (cdr (assq mode '((c++-ts-mode . cpp) (js-ts-mode . javascript))))
                          (intern (string-remove-suffix "-ts-mode" (symbol-name mode)))))))))
     (cdr (assoc name agent-chat-code-language-modes)))))

(defun agent-chat--go-fragment-start (code)
  "Give native Go parsing enough context for CODE; return its buffer start.
Try declarations, statements, composite fields and type fields.  The parser
selects the first valid context; the synthetic text is never displayed."
  (let ((contexts '(("package agentchat\n" . "")
                    ("package agentchat\nfunc snippet() {\n" . "\n}\n")
                    ("package agentchat\nvar _ = T{\n" . "\n}\n")
                    ("package agentchat\ntype T struct {\n" . "\n}\n")))
        (start (point-min)))
    (while (and contexts (treesit-node-check (treesit-buffer-root-node 'go) 'has-error))
      (let ((context (pop contexts)))
        (erase-buffer)
        (insert (car context) code (cdr context))
        (setq start (1+ (length (car context))))))
    (when (treesit-node-check (treesit-buffer-root-node 'go) 'has-error)
      (erase-buffer) (insert code) (setq start (point-min)))
    ;; An unfinished streaming fragment is not a diagnostic for the user.
    (treesit-font-lock-recompute-features nil '(error))
    start))

(defun agent-chat--highlight-code (code language)
  "Return CODE with only native syntax faces for LANGUAGE.
Fontify whole blocks, including unfinished streaming blocks, so multi-line
strings and comments retain their context.  Major-mode hooks are suppressed:
this is a display buffer, not a file visit or an editable language session."
  (let* ((mode (agent-chat--code-mode language))
         (key (list mode code)))
    (unless agent-chat--code-cache
      (setq agent-chat--code-cache (make-hash-table :test #'equal)))
    (or (gethash key agent-chat--code-cache)
        (let ((result (substring-no-properties code)))
          ;; Bound synchronous fontification work for unusually large output.
          (when (and mode (<= (length code) 100000))
            (condition-case nil
                (with-temp-buffer
                  (let ((default-directory temporary-file-directory)
                        (inhibit-message t))
                    (insert code)
                    (delay-mode-hooks
                      (funcall mode)
                      (let* ((start (if (eq mode 'go-ts-mode)
                                        (agent-chat--go-fragment-start code) (point-min)))
                             (end (+ start (length code)))
                             (position start))
                        (font-lock-ensure (point-min) (point-max))
                        (while (< position end)
                          (let ((next (next-property-change position nil end))
                                (face (or (get-text-property position 'face)
                                          (get-text-property position 'font-lock-face))))
                            (when face
                              (put-text-property (- position start) (- next start) 'face face result))
                            (setq position next)))))))
              (error nil)))
          ;; Copy only faces: never copy mode keymaps, fields or display hooks.
          (add-face-text-property 0 (length result) 'agent-chat-code t result)
          (when (>= (hash-table-count agent-chat--code-cache) 64)
            (clrhash agent-chat--code-cache))
          (puthash key result agent-chat--code-cache)))))

(defun agent-chat--prefix-lines (text first following wrap)
  "Prepend display prefixes to TEXT's FIRST, FOLLOWING and WRAP lines.
Compose with prefixes installed by an inner block.  Include line endings
so empty lines within the block are styled and aligned as well."
  (let ((start 0)
        (prefix first))
    (while (< start (length text))
      (let ((end (or (and (string-match "\n" text start) (match-end 0))
                     (length text))))
        (add-text-properties
         start end
         (list 'line-prefix (concat prefix (get-text-property start 'line-prefix text))
               'wrap-prefix (concat wrap (get-text-property start 'wrap-prefix text)))
         text)
        (setq start end prefix following))))
  text)

(defun agent-chat--code-block (lines language)
  "Render code LINES with LANGUAGE's native faces and logical newlines."
  (when lines
    (let* ((text (concat (agent-chat--highlight-code (string-join lines "\n") language)
                         "\n"))
           (prefix (propertize "  " 'face 'agent-chat-code-block)))
      (add-face-text-property 0 (length text) 'agent-chat-code-block t text)
      (agent-chat--prefix-lines text prefix prefix prefix))))

(defvar-local agent-chat--expanded nil
  "Indices of process entries expanded in this frontend.")

(defvar-local agent-chat--process-group-overrides nil
  "Alist of group starting indices and their explicit expansion states.
An absent index follows `agent-chat-process-groups-expand-by-default'.")

(cl-defstruct (agent-chat--state
               (:constructor agent-chat--state-create))
  history (status 'idle) token cancel changed)

(defvar-local agent-chat--state nil)
(defvar-local agent-chat--adapter nil)
(defvar-local agent-chat--label nil)

(defvar-local agent-chat--render-cache nil
  "Layout key paired with a vector of rendered blocks and separators.")
(defvar-local agent-chat--render-block-cache nil
  "Geometry and rendered message blocks retained across streamed updates.
Only blocks in the current history are retained; changed entries are compared
against copied data because ACP updates mutate entry plists in place.")

(defconst agent-chat--spinner-frames
  ["⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏"]
  "Dot spinner frames, matching the global activity indicator.")
(defvar-local agent-chat--spinner-index 0)
(defvar-local agent-chat--spinner-timer nil)

(defvar-local agent-chat--queue nil
  "FIFO of pending prompts, separate from the sent conversation history.")
(defvar-local agent-chat--agy-steer-entry nil
  "Dispatched Antigravity prompt awaiting its final session/prompt response.")
(defvar-local agent-chat--queue-paused nil
  "Pause reason, or nil when pending prompts may be sent automatically.")
(defvar-local agent-chat--queue-timer nil)
(defvar-local agent-chat--queue-view nil)
(defvar-local agent-chat--queue-owner nil)
(defvar agent-chat--queue-confirming nil
  "Non-nil while confirming whether pending prompts should be discarded.")

(defun agent-chat--state-publish (state)
  "Notify the presentation owned by STATE."
  (when-let* ((changed (agent-chat--state-changed state)))
    (funcall changed)))

(defun agent-chat--append (state role text)
  "Append a ROLE entry containing TEXT to STATE."
  (setf (agent-chat--state-history state)
        (append (agent-chat--state-history state)
                (list (list :role role :text (substring-no-properties text))))))

(defun agent-chat--set-tool-entry (entry event)
  "Apply a merged tool EVENT to ENTRY without changing its original turn."
  (setf (plist-get entry :text) (substring-no-properties (plist-get event :text))
        (plist-get entry :tool-status) (plist-get event :status)
        (plist-get entry :detail) (plist-get event :detail)))

(defun agent-chat--event (state token event &optional directory)
  "Apply EVENT only while TOKEN identifies STATE's active request in DIRECTORY."
  (when (and (eq token (agent-chat--state-token state))
             (eq (agent-chat--state-status state) 'running))
    (let ((type (plist-get event :type))
          (text (plist-get event :text)))
      (pcase type
        ((or 'delta 'reasoning 'tool 'error)
         (unless (stringp text)
           (error "Frontend event %s requires string :text" type)))
        ('done nil)
        (_ (error "Unknown frontend event: %S" type)))
      (pcase type
        ((or 'delta 'reasoning)
         (let* ((tail (last (agent-chat--state-history state)))
                (entry (car tail))
                (role (if (eq type 'reasoning) 'reasoning 'assistant)))
           (if (and (eq (plist-get entry :role) role)
                    (equal (plist-get entry :message-id) (plist-get event :message-id)))
               (setf (plist-get (car tail) :text)
                     (concat (plist-get entry :text)
                             (substring-no-properties text)))
             (agent-chat--append state role text)
             (setq tail (last (agent-chat--state-history state)))
             (when-let* ((id (plist-get event :message-id)))
               (setf (plist-get (car tail) :message-id) id)))
           (when (and (eq role 'assistant)
                      (not (plist-get (car tail) :image-turn))
                      (string-search "![" (plist-get (car tail) :text)))
             (setf (plist-get (car tail) :image-directory) directory
                   (plist-get (car tail) :image-turn) token))))
        ('tool
         (if-let* ((id (plist-get event :id)))
             (let ((entry (seq-find
                           (lambda (item) (and (equal (plist-get item :tool-id) id)
                                              (eq (plist-get item :turn) token)))
                           (agent-chat--state-history state))))
               (unless entry
                 (setq entry (list :role 'tool :text "" :tool-id id :turn token
                                   :tool-status nil :detail nil))
                 (setf (agent-chat--state-history state)
                       (append (agent-chat--state-history state) (list entry))))
               (agent-chat--set-tool-entry entry event))
           (agent-chat--append state 'tool text)))
        ('error (agent-chat--append state 'error text)))
      (when (memq type '(done error))
        (setf (agent-chat--state-status state)
              (if (eq type 'done) 'idle 'failed)
              (agent-chat--state-token state) nil
              (agent-chat--state-cancel state) nil))
      (agent-chat--state-publish state))))

(defun agent-chat--prompt-entry (prompt)
  "Make a history entry when PROMPT leaves the draft or queue."
  (list :role 'user :text (agent-chat--prompt-copy prompt) :sent-at (current-time)))

(defun agent-chat--submit (state adapter prompt directory)
  "Submit PROMPT in DIRECTORY through ADAPTER, updating STATE."
  (unless (functionp adapter)
    (user-error "No ACP session connected"))
  (when (eq (agent-chat--state-status state) 'running)
    (user-error "Cancel the active request before sending another"))
  (when (string-empty-p (string-trim prompt))
    (user-error "Prompt is empty"))
  (let ((token (make-symbol "request"))
        (entry (agent-chat--prompt-entry prompt))
        (history (copy-tree (agent-chat--state-history state))))
    (dolist (item history) (cl-remf item :sent-at))
    (setf (agent-chat--state-history state)
          (append (agent-chat--state-history state) (list entry))
          (agent-chat--state-token state) token
          (agent-chat--state-status state) 'running)
    (agent-chat--state-publish state)
    (condition-case err
        (let ((cancel
               (funcall adapter
                        (list :prompt prompt :history history
                              :directory directory)
                        (lambda (event)
                          (agent-chat--event state token event directory)))))
          ;; A synchronous adapter may have finished before returning.
          (when (eq token (agent-chat--state-token state))
            (unless (functionp cancel)
              (error "Adapter must return a cancellation function"))
            (setf (agent-chat--state-cancel state) cancel)))
      (error
       (agent-chat--event
        state token (list :type 'error :text (error-message-string err)))))))

(defun agent-chat--cancel (state)
  "Invalidate STATE's active request before invoking its cancellation hook."
  (when (eq (agent-chat--state-status state) 'running)
    (let ((cancel (agent-chat--state-cancel state)))
      (setf (agent-chat--state-token state) nil
            (agent-chat--state-cancel state) nil
            (agent-chat--state-status state) 'cancelled)
      (unwind-protect
          (when cancel (funcall cancel))
        (agent-chat--state-publish state)))))

;;;; Org LaTeX preview adapter

(defvar agent-chat--math-cache (make-hash-table :test #'equal))
(defvar agent-chat--math-queue nil)
(defvar agent-chat--math-running nil)
(defvar agent-chat--math-window nil)
(defvar-local agent-chat--math-generation 0)

(defun agent-chat--math-escaped-p (text at)
  "Whether the delimiter at AT in TEXT is preceded by an odd escape run."
  (let ((slashes 0))
    (while (and (> at 0) (= (aref text (1- at)) ?\\))
      (cl-incf slashes) (cl-decf at))
    (= (% slashes 2) 1)))

(defun agent-chat--math-fragment (text at)
  "Parse a complete formula at AT in TEXT as (END BODY DISPLAY-P)."
  (save-match-data
    (let* ((tail (substring text at))
           (open (cond ((string-prefix-p "\\(" tail) "\\(")
                       ((string-prefix-p "\\[" tail) "\\[")
                       ((string-prefix-p "$$" tail) "$$")
                       ((string-prefix-p "$" tail) "$")))
           (close (pcase open ("\\(" "\\)") ("\\[" "\\]") (_ open)))
           (start (+ at (length open))) (scan start) end)
      (when (and open (not (agent-chat--math-escaped-p text at))
                 (or (not (equal open "$"))
                     (and (< start (length text))
                          (not (memq (aref text start) '(?\s ?\t ?\n))))))
        (while (and (not end) (string-match (regexp-quote close) text scan))
          (let ((pos (match-beginning 0)) (after (match-end 0)))
            (setq scan after)
            (when (and (> pos start)
                       (not (agent-chat--math-escaped-p text pos))
                       (or (not (equal open "$"))
                           (and (not (memq (aref text (1- pos)) '(?\s ?\t ?\n ?$)))
                                (or (= after (length text))
                                    (not (string-match-p "[0-9$]"
                                                         (substring text after (1+ after))))))))
              (setq end (list after (substring text start pos)
                              (member open '("\\[" "$$")))))))
        end))))

(defconst agent-chat--math-settings-variables
  '(org-latex-compiler org-latex-default-packages-alist org-latex-packages-alist
    org-latex-preview-preamble org-latex-preview-appearance-options
    org-latex-preview-process-default org-latex-preview-process-alist
    org-latex-preview-compiler-command-map org-latex-preview-process-precompile
    org-latex-preview-numbered)
  "Org settings shared by conversation previews and their cache keys.")

(defvar-local agent-chat--math-entries nil
  "Entries owned by a private Org preview buffer.")

(defun agent-chat--math-settings ()
  "Snapshot the current Org preview configuration, when supported."
  (when (fboundp 'org-latex-preview-place)
    (mapcar (lambda (symbol) (cons symbol (copy-tree (symbol-value symbol))))
            agent-chat--math-settings-variables)))

(defun agent-chat--math-key (body block)
  "Identify BODY in BLOCK style with the current Org preview settings."
  (list body (and block t) (agent-chat--math-settings)))

(defun agent-chat--math-finish (entry image &optional error)
  "Finish ENTRY with Org's IMAGE spec, or retain source and ERROR on failure.
Return its subscribers when changed; the batch owner refreshes them together."
  (unless (memq (plist-get entry :status) '(ready failed))
    (setf (plist-get entry :status) (if image 'ready 'failed)
          (plist-get entry :image) image
          (plist-get entry :error) error)
    (plist-get entry :buffers)))

(defun agent-chat--math-complete (buffer &optional error)
  "Collect Org previews from private BUFFER and release this batch.
Run after Org's callbacks so cached images and failed fragments are final.
Refresh each subscriber once, after all images in this batch are available."
  (let (subscribers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (dolist (entry agent-chat--math-entries)
          (let* ((overlay (and (plist-get entry :begin)
                               (seq-find
                                (lambda (ov)
                                  (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay))
                                (overlays-at (plist-get entry :begin)))))
                 (image (and overlay (overlay-get overlay 'org-preview-image)))
                 (failure (or error (and overlay (overlay-get overlay 'help-echo)))))
            (dolist (subscriber
                     (agent-chat--math-finish
                      entry (and (not failure) (copy-tree image))
                      (or failure (unless image "Org did not produce a preview"))))
              (cl-pushnew subscriber subscribers))
            (when (and (not error) (eq (plist-get entry :status) 'failed))
              ;; Org can cache an error on the fragment before a malformed one.
              ;; Evict only this failed region so the isolated retry recompiles.
              (let ((inhibit-message t) (message-log-max nil))
                (org-latex-preview-clear-cache
                 (plist-get entry :begin) (plist-get entry :end))))))
        (kill-buffer buffer)))
    (when (eq buffer agent-chat--math-running)
      (setq agent-chat--math-running nil)
      (run-at-time 0 nil #'agent-chat--math-next))
    (dolist (subscriber subscribers)
      (when (buffer-live-p subscriber)
        (with-current-buffer subscriber (agent-chat--math-refresh))))))

(defun agent-chat--math-org-finished (_exit-code _process-buffer info)
  "Collect only conversation previews after Org finishes processing INFO."
  (let ((buffer (plist-get info :org-buffer)))
    (when (and (buffer-live-p buffer)
               (buffer-local-value 'agent-chat--math-entries buffer))
      ;; Org invokes this hook before its own final validation and cleanup.
      (run-at-time 0 nil #'agent-chat--math-complete buffer))))

(with-eval-after-load 'org-latex-preview
  (add-hook 'org-latex-preview-process-finish-functions
            #'agent-chat--math-org-finished))

(defun agent-chat--math-next ()
  "Batch queued formulas through Org's public asynchronous preview interface."
  (unless agent-chat--math-running
    (when-let* ((first (car agent-chat--math-queue)))
      (let* ((settings (plist-get first :settings))
             ;; Retry failures individually: one malformed formula must not
             ;; prevent its neighbours from recovering on the next redraw.
             (entries (if (> (plist-get first :attempt) 1) (list first)
                        (seq-filter
                         (lambda (entry)
                           (and (= (plist-get entry :attempt) 1)
                                (equal settings (plist-get entry :settings))))
                         agent-chat--math-queue)))
             (buffer (generate-new-buffer " *Agent Chat Org previews*")))
        (setq agent-chat--math-running buffer
              agent-chat--math-queue (seq-difference agent-chat--math-queue entries #'eq))
        (with-current-buffer buffer
          (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
          (setq default-directory (file-name-as-directory temporary-file-directory)
                agent-chat--math-entries entries)
          (dolist (setting settings)
            (set (make-local-variable (car setting)) (copy-tree (cdr setting))))
          ;; Keep Org's preamble and engine while retaining the automatic
          ;; preview boundary: no shell escape, missing glyphs are failures.
          (setq-local org-latex-preview-preamble
                      (concat org-latex-preview-preamble "\n\\tracinglostchars=3\n"))
          (setq-local org-latex-preview-compiler-command-map
                      (mapcar (lambda (pair) (cons (car pair)
                                                   (concat (cdr pair) " -no-shell-escape")))
                              org-latex-preview-compiler-command-map))
          (condition-case err
              (let (regions)
                (dolist (entry entries)
                  (setf (plist-get entry :status) 'running
                        (plist-get entry :begin) (point))
                  ;; Block delimiters already contribute boundary newlines.
                  ;; Keep one before closing to terminate trailing comments,
                  ;; without introducing a paragraph inside TeX math mode.
                  (insert (if (plist-get entry :block) "\\[" "\\(")
                          (string-trim (plist-get entry :body))
                          (if (plist-get entry :block) "\n\\]" "\n\\)"))
                  (setf (plist-get entry :end) (point))
                  (push (list (plist-get entry :begin) (point)) regions)
                  (insert "\n\n"))
                ;; A nil result means every image was already in Org's cache.
                (unless (org-latex-preview-place
                         org-latex-preview-process-default (nreverse regions))
                  (run-at-time 0 nil #'agent-chat--math-complete buffer)))
            (error
             (agent-chat--math-complete buffer (error-message-string err)))))))))

(defun agent-chat--math-request (body block)
  "Find or enqueue BODY in BLOCK style using the current Org settings.
Pass formulas shorter than 12000 characters directly to Org preview.
Retry failed previews once; `revert-buffer' permits another attempt."
  (let* ((key (agent-chat--math-key body block))
         (settings (nth 2 key))
         (entry (gethash key agent-chat--math-cache)))
    (when (or (not entry)
              (and (eq (plist-get entry :status) 'failed)
                   (< (plist-get entry :attempt) 2)))
      (when (and settings (< (length body) 12000))
        (setq entry (list :body body :block block :settings settings :status 'queued
                          :attempt (if entry (1+ (plist-get entry :attempt)) 1)
                          :buffers (copy-sequence (plist-get entry :buffers))
                          :begin nil :end nil :image nil :error nil))
        (puthash key entry agent-chat--math-cache)
        (setq agent-chat--math-queue (nconc agent-chat--math-queue (list entry)))
        (run-at-time 0 nil #'agent-chat--math-next)))
    (when entry (cl-pushnew (current-buffer) (plist-get entry :buffers)))
    entry))

(defun agent-chat--math-image-text (source spec block window)
  "Display SOURCE with Org's original image SPEC in WINDOW.
Keep Org's baseline and font-relative height for native redisplay.  A BLOCK
occupies one logical line, regardless of its source or image height."
  (let ((image (copy-tree spec)))
    ;; Native image fitting preserves Org's dimensions unless the formula is
    ;; wider than this view.  Never recenter or slice a LaTeX preview.
    (setf (image-property image :max-width)
          (max 1 (- (window-body-width window t) (* 4 (window-font-width window)))))
    (propertize (if block (replace-regexp-in-string "\n" " " source t t) source)
                'display image 'help-echo source
                'agent-chat-math-source (list source))))

(defun agent-chat--math-render (source body block)
  "Preview SOURCE containing BODY in BLOCK style in the bound GUI window."
  (or (and agent-chat-render-math
           (window-live-p agent-chat--math-window)
           (display-graphic-p (window-frame agent-chat--math-window))
           (fboundp 'org-latex-preview-place)
           (let ((entry (agent-chat--math-request body block)))
             (when (eq (plist-get entry :status) 'ready)
               (condition-case err
                   (agent-chat--math-image-text
                    source (plist-get entry :image) block agent-chat--math-window)
                 (error
                  (setf (plist-get entry :status) 'failed
                        (plist-get entry :error) (error-message-string err))
                  nil)))))
      source))

;;;; Source copying for rendered content

(defun agent-chat--math-copy-source (text)
  "Restore formula, diagram and image source in copied TEXT once per preview.
Also remove renderer-owned decorations from plain text copies.
Native Emacs and Evil copying share this filter.  Other text is unchanged."
  (let ((pos 0) parts)
    (while (< pos (length text))
      (let ((next (next-single-property-change
                   pos 'agent-chat-copy-decoration text (length text))))
        (unless (get-text-property pos 'agent-chat-copy-decoration text)
          (push (substring text pos next) parts))
        (setq pos next)))
    (setq text (apply #'concat (nreverse parts))))
  (let ((pos 0) (start 0) previous parts)
    (while (< pos (length text))
      (let* ((reference (get-text-property pos 'agent-chat-math-source text))
             (next (next-single-property-change
                    pos 'agent-chat-math-source text (length text))))
        (when reference
          (let ((gap (substring text start pos)))
            (unless (and (eq reference previous) (string-blank-p gap))
              (push gap parts))
            (unless (eq reference previous)
              (push (substring-no-properties (car reference)) parts)))
          (setq previous reference start next))
        (setq pos next)))
    (if (not parts) text
      (push (substring text start) parts)
      (apply #'concat (nreverse parts)))))

(defun agent-chat--install-copy-filter ()
  "Preserve existing copy filters while restoring rendered source on copying."
  (add-function :filter-return (local 'filter-buffer-substring-function)
                #'agent-chat--math-copy-source))

;;;; Local, asynchronous PNG thumbnails

(cl-defstruct (agent-chat--png-job (:constructor agent-chat--png-job-create))
  owner key read size frame blocks image directory process timeout)

(defvar-local agent-chat--png-thumbnails nil)
(defvar-local agent-chat--png-refresh-timer nil)
(defvar-local agent-chat--png-changed-blocks nil)
(defvar agent-chat--png-queue nil)
(defvar agent-chat--png-running nil)
(defvar agent-chat--preview-block-index nil
  "Index of the history block currently being formatted.")

(defun agent-chat--png-size (data)
  "Read the width and height of a PNG header in DATA without decoding pixels."
  (when (and (stringp data) (>= (length data) 24)
             (equal (substring data 0 8) (unibyte-string 137 80 78 71 13 10 26 10))
             (equal (substring data 8 16) (concat (unibyte-string 0 0 0 13) "IHDR")))
    (let ((width 0) (height 0))
      (dotimes (i 4)
        (setq width (+ (ash width 8) (aref data (+ 16 i)))
              height (+ (ash height 8) (aref data (+ 20 i)))))
      (when (and (> width 0) (> height 0)) (cons width height)))))

(defun agent-chat--read-thumbnail-file (file limit)
  "Read a regular FILE of at most LIMIT bytes, including after a size race."
  (when (and (file-regular-p file)
             (<= (file-attribute-size (file-attributes file)) limit))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 (1+ limit))
      (when (<= (buffer-size) limit) (buffer-string)))))

(defun agent-chat--png-thumbnail-image (data job)
  "Return a native display spec for DATA after checking JOB's size limit."
  (when-let* ((pixels (agent-chat--png-size data))
              (size (agent-chat--png-job-size job))
              ((and (<= (car pixels) (car size)) (<= (cdr pixels) (cdr size))
                    (<= (length data) 1000000)))
              (frame (agent-chat--png-job-frame job))
              ((frame-live-p frame)))
    (agent-chat--native-raster-image data 'png frame)))

(defun agent-chat--png-resize-command (pixels size)
  "Return local argv to fit PIXELS into SIZE using private staging files."
  (if-let* (((eq system-type 'darwin))
            (program (executable-find "sips")))
      (let ((scale (min 1.0 (/ (float (car size)) (car pixels))
                        (/ (float (cdr size)) (cdr pixels)))))
        (list program "-s" "format" "png" "-z"
              (number-to-string (max 1 (floor (* scale (cdr pixels)))))
              (number-to-string (max 1 (floor (* scale (car pixels)))))
              "input.png" "--out" "thumbnail.png"))
    (when-let* ((program (or (executable-find "magick")
                             (and (memq system-type '(gnu gnu/linux gnu/kfreebsd berkeley-unix))
                                  (executable-find "convert")))))
      (list program "png:input.png[0]" "-thumbnail"
            (format "%dx%d>" (car size) (cdr size)) "-strip" "png:thumbnail.png"))))

(defun agent-chat--png-refresh (owner)
  "Refresh completed PNG previews in OWNER after input has paused."
  (when (buffer-live-p owner)
    (with-current-buffer owner
      (setq agent-chat--png-refresh-timer nil)
      ;; The reading pane can still reference this cache while a selection
      ;; defers rendering.  Invalidate only the next layout's copy.
      (when-let* ((previous (cdr agent-chat--render-block-cache))
                  (cache (copy-hash-table previous)))
        (dolist (index agent-chat--png-changed-blocks) (remhash index cache))
        (setq agent-chat--render-block-cache (cons (car agent-chat--render-block-cache) cache)))
      (setq agent-chat--png-changed-blocks nil agent-chat--render-cache nil)
      (agent-chat--redraw))))

(defun agent-chat--png-job-current-p (job)
  "Whether JOB is still registered in its live conversation."
  (let ((owner (agent-chat--png-job-owner job)))
    (and (buffer-live-p owner)
         (with-current-buffer owner
           (and agent-chat--png-thumbnails
                (eq job (gethash (agent-chat--png-job-key job)
                                 agent-chat--png-thumbnails)))))))

(defun agent-chat--png-release (job)
  "Terminate JOB and release its private temporary input and output."
  (when-let* ((timeout (agent-chat--png-job-timeout job))) (cancel-timer timeout))
  (when-let* ((process (agent-chat--png-job-process job))
              ((process-live-p process)))
    (delete-process process))
  (when-let* ((directory (agent-chat--png-job-directory job)))
    (condition-case err
        (delete-directory directory t)
      (file-error (message "PNG thumbnail cleanup: %s" (error-message-string err)))))
  (setf (agent-chat--png-job-read job) nil
        (agent-chat--png-job-process job) nil
        (agent-chat--png-job-directory job) nil
        (agent-chat--png-job-timeout job) nil))

(defun agent-chat--png-finish (job image)
  "Cache IMAGE for JOB if its conversation still needs it."
  (when (eq job agent-chat--png-running)
    (setq agent-chat--png-running nil)
    (unwind-protect
        (progn
          (agent-chat--png-release job)
          (when (and image (agent-chat--png-job-current-p job))
            (setf (agent-chat--png-job-image job) image)
            (when-let* ((indices (agent-chat--png-job-blocks job))
                        (owner (agent-chat--png-job-owner job)))
              (with-current-buffer owner
                (dolist (index indices)
                  (cl-pushnew index agent-chat--png-changed-blocks))
                (unless (timerp agent-chat--png-refresh-timer)
                  (setq agent-chat--png-refresh-timer
                        (run-with-idle-timer 0.15 nil #'agent-chat--png-refresh owner)))))))
      (setf (agent-chat--png-job-blocks job) nil)
      (when agent-chat--png-queue (run-at-time 0 nil #'agent-chat--png-next)))))

(defun agent-chat--png-sentinel (job process _event)
  "Collect JOB's small PNG after PROCESS exits."
  (when (and (eq job agent-chat--png-running)
             (memq (process-status process) '(exit signal)))
    (agent-chat--png-finish
     job
     (condition-case nil
         (when (= (process-exit-status process) 0)
           (agent-chat--png-thumbnail-image
            (agent-chat--read-thumbnail-file
             (expand-file-name "thumbnail.png" (agent-chat--png-job-directory job)) 1000000)
            job))
       ;; A converter or decoder failure leaves the attachment link usable.
       (error nil)))))

(defun agent-chat--png-start (job command data)
  "Resize DATA for JOB with COMMAND using files in a private local directory."
  (let* ((directory (make-temp-file "agent-chat-png-" t))
         (default-directory (file-name-as-directory directory))
         (coding-system-for-write 'no-conversion))
    (setf (agent-chat--png-job-directory job) directory)
    (write-region data nil "input.png" nil 'silent)
    (add-hook 'kill-emacs-hook #'agent-chat--png-stop)
    (setf (agent-chat--png-job-timeout job)
          (run-at-time 10 nil #'agent-chat--png-finish job nil)
          (agent-chat--png-job-process job)
          (make-process :name "agent-chat-png" :buffer nil :noquery t :connection-type 'pipe
                        :command command
                        :sentinel (apply-partially #'agent-chat--png-sentinel job)))))

(defun agent-chat--png-stop ()
  "Remove the active resize job's private files when Emacs exits."
  (when-let* ((job agent-chat--png-running))
    (setq agent-chat--png-running nil)
    (agent-chat--png-release job)))

(defun agent-chat--png-next ()
  "Prepare one queued thumbnail outside the command and redisplay paths."
  (unless agent-chat--png-running
    (when-let* ((job (pop agent-chat--png-queue)))
      (setq agent-chat--png-running job)
      (condition-case nil
          (let* ((default-directory temporary-file-directory)
                 (data (when (agent-chat--png-job-current-p job)
                         (funcall (agent-chat--png-job-read job))))
                 (pixels (agent-chat--png-size data))
                 (size (agent-chat--png-job-size job))
                 (small (and pixels (<= (length data) 65536)
                             (<= (car pixels) (car size)) (<= (cdr pixels) (cdr size))))
                 (command (and (not small) pixels (<= (* (car pixels) (cdr pixels)) 40000000)
                               (agent-chat--png-resize-command pixels size))))
            (if command
                (agent-chat--png-start job command data)
              (agent-chat--png-finish job (and small (agent-chat--png-thumbnail-image data job)))))
        ;; Retire failed jobs so later previews can continue.
        (error (agent-chat--png-finish job nil))))))

(defun agent-chat--png-thumbnail (key size read)
  "Get the current buffer's cached thumbnail, or queue READ for KEY and SIZE."
  (unless agent-chat--png-thumbnails
    (setq agent-chat--png-thumbnails (make-hash-table :test #'equal)))
  (let ((job (gethash key agent-chat--png-thumbnails)))
    (unless job
      (setq job (agent-chat--png-job-create :owner (current-buffer) :key key
                                           :size size :read read
                                           :frame (window-frame agent-chat--math-window)))
      (puthash key job agent-chat--png-thumbnails)
      (unless (or agent-chat--png-running agent-chat--png-queue)
        (run-at-time 0 nil #'agent-chat--png-next))
      (setq agent-chat--png-queue (nconc agent-chat--png-queue (list job))))
    (when (and (agent-chat--png-job-read job) (integerp agent-chat--preview-block-index))
      (cl-pushnew agent-chat--preview-block-index (agent-chat--png-job-blocks job)))
    (agent-chat--png-job-image job)))

(defun agent-chat--reset-png-file-thumbnails (&optional retry-failed)
  "Discard file PNG previews.  With RETRY-FAILED, retry unavailable attachments."
  (when agent-chat--png-thumbnails
    (maphash (lambda (key job)
               (when (or (eq (car key) 'file)
                         (and retry-failed (not (agent-chat--png-job-read job))
                              (not (agent-chat--png-job-image job))))
                 (remhash key agent-chat--png-thumbnails)))
             agent-chat--png-thumbnails)))

;;;; Local, asynchronous Mermaid previews

(defvar agent-chat--mermaid-cache (make-hash-table :test #'equal))
(defvar agent-chat--mermaid-queue nil)
(defvar agent-chat--mermaid-running nil)

(defun agent-chat--mermaid-safe-p (body)
  "Accept bounded diagram BODY without embedded configuration or resources.
Allow attribute-free HTML line breaks used in ordinary Mermaid labels."
  (let ((case-fold-search t))
    (and (< (length body) 12000)
         (not (string-match-p
               (concat "\\`[ \t\n]*---\\|%%[ \t]*{\\|<[!a-z/]"
                       "\\|[a-z][a-z0-9+.-]*:[/\\\\]\\|//"
                       "\\|\\_<\\(?:url\\|img\\|image\\|href\\|src\\)[ \t]*[:(=]"
                       "\\|[\0-\10\13-\37]")
               ;; Ignore only plain line breaks during validation; mmdc and
               ;; source copying still receive the original diagram.
               (replace-regexp-in-string "<br[ \t]*/?>" "" body t t))))))

(defun agent-chat--mermaid-finish (entry svg &optional failure)
  "Finish ENTRY with SVG or FAILURE and release its local resources."
  (unless (memq (plist-get entry :status) '(ready failed))
    (setf (plist-get entry :status) (if svg 'ready 'failed)
          (plist-get entry :svg) svg
          (plist-get entry :error) failure)
    (when-let* ((timer (plist-get entry :timer))) (cancel-timer timer))
    (when-let* ((process (plist-get entry :process)))
      (when (process-live-p process) (delete-process process)))
    (when-let* ((directory (plist-get entry :directory)))
      (condition-case err
          (delete-directory directory t)
        (file-error (message "Mermaid cleanup: %s" (error-message-string err)))))
    (when (eq agent-chat--mermaid-running entry)
      (setq agent-chat--mermaid-running nil))
    (dolist (buffer (plist-get entry :buffers))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (agent-chat--math-refresh))))
    (run-at-time 0 nil #'agent-chat--mermaid-next)))

(defun agent-chat--mermaid-next ()
  "Start one queued Mermaid job outside redisplay, without invoking a shell."
  (unless agent-chat--mermaid-running
    (when-let* ((entry (pop agent-chat--mermaid-queue)))
      (setq agent-chat--mermaid-running entry)
      (setf (plist-get entry :status) 'running)
      (condition-case err
          (let* ((default-directory temporary-file-directory)
                 (directory (make-temp-file "agent-chat-mermaid-" t))
                 (default-directory (file-name-as-directory directory))
                 (coding-system-for-write 'utf-8-unix))
            (setf (plist-get entry :directory) directory)
            (with-temp-file (expand-file-name "diagram.mmd" directory)
              (insert (plist-get entry :body)))
            (with-temp-file (expand-file-name "config.json" directory)
              (insert "{\"securityLevel\":\"strict\",\"htmlLabels\":false,"
                      "\"flowchart\":{\"htmlLabels\":false}}"))
            (with-temp-file (expand-file-name "browser.json" directory)
              (insert "{\"args\":[\"--proxy-server=http://127.0.0.1:9\","
                      "\"--proxy-bypass-list=<-loopback>\"]}"))
            (setf (plist-get entry :timer)
                  (run-at-time 30 nil #'agent-chat--mermaid-finish
                               entry nil "Rendering timed out"))
            (setf (plist-get entry :process)
                  (make-process
                   :name "agent-chat-mermaid" :buffer nil :noquery t :connection-type 'pipe
                   :command (list (plist-get entry :program) "-i" "diagram.mmd"
                                  "-o" "diagram.svg" "-c" "config.json"
                                  "-p" "browser.json" "-b" "white" "-q")
                   :sentinel
                   (lambda (process _event)
                     (when (and (memq (process-status process) '(exit signal))
                                (eq (plist-get entry :status) 'running))
                       ;; The process boundary retains a reason and literal code
                       ;; on failure rather than interrupting the conversation.
                       (condition-case err
                           (let ((file (expand-file-name "diagram.svg" directory)))
                             (unless (and (= (process-exit-status process) 0)
                                          (file-exists-p file)
                                          (< (file-attribute-size (file-attributes file)) 4000000))
                               (error "mmdc failed or produced no bounded SVG"))
                             (agent-chat--mermaid-finish
                              entry (with-temp-buffer
                                      (set-buffer-multibyte nil)
                                      (insert-file-contents-literally file)
                                      (buffer-string))))
                         (error (agent-chat--mermaid-finish
                                 entry nil (error-message-string err)))))))))
        (error (agent-chat--mermaid-finish entry nil (error-message-string err)))))))

(defun agent-chat--mermaid-request (body)
  "Return BODY's cached preview, scheduling at most one local compilation."
  (let ((entry (gethash body agent-chat--mermaid-cache)))
    (unless entry
      (when-let* (((agent-chat--mermaid-safe-p body))
                  (program (let ((default-directory temporary-file-directory))
                             (executable-find "mmdc"))))
        (setq entry (list :body body :program program :status 'queued
                          :buffers nil :directory nil :process nil :timer nil
                          :svg nil :error nil))
        (puthash body entry agent-chat--mermaid-cache)
        (setq agent-chat--mermaid-queue
              (nconc agent-chat--mermaid-queue (list entry)))
        (run-at-time 0 nil #'agent-chat--mermaid-next)))
    (when entry (cl-pushnew (current-buffer) (plist-get entry :buffers)))
    entry))

(defun agent-chat--mermaid-image-text (source svg window)
  "Display SOURCE as a SVG diagram fitted to WINDOW and split into native rows."
  (let* ((image (create-image svg 'svg t :scale 1 :ascent 'center :margin 0))
         (font-height (window-font-height window))
         (size (image-size image t (window-frame window)))
         (scale (min (/ (float font-height) 24)
                     (/ (float (max 1 (- (window-body-width window t)
                                         (* 4 (window-font-width window)))))
                        (car size))))
         (width (max 1 (ceiling (* scale (car size)))))
         (height (max 1 (ceiling (* scale (cdr size)))))
         (rows (max 1 (/ height font-height)))
         (reference (list source)))
    (setf (image-property image :width) width
          (image-property image :height) height)
    ;; Slice tall diagrams for scrolling.  Each slice spans at least a font
    ;; line (except a short single-row image), avoiding gaps from text padding.
    (with-temp-buffer
      (dotimes (row rows)
        (let ((start (* row font-height))
              (end (if (= row (1- rows)) height (* (1+ row) font-height))))
          (insert-image image
                        (if (= row 0)
                            (replace-regexp-in-string "\n" " " source t t)
                          " ")
                        nil (list 0 start width (- end start)))
          (insert "\n")))
      ;; Preserve native newline metrics, as in `insert-sliced-image'.
      (add-text-properties
       (point-min) (point-max)
       (list 'line-height t
             'help-echo "Mermaid diagram: RET or Embark opens a zoomable preview"
             'agent-chat-math-source reference
             'agent-chat-preview-data svg))
      (buffer-substring (point-min) (1- (point-max))))))

(defun agent-chat--mermaid-render (body)
  "Return a preview of complete BODY, or nil to retain the code block."
  (when (and agent-chat-render-mermaid
             (window-live-p agent-chat--math-window)
             (display-graphic-p (window-frame agent-chat--math-window))
             (image-type-available-p 'svg))
    (let ((entry (agent-chat--mermaid-request body)))
      (when (eq (plist-get entry :status) 'ready)
        (condition-case err
            (agent-chat--mermaid-image-text
             (concat "```mermaid\n" body "\n```")
             (plist-get entry :svg) agent-chat--math-window)
          (error
           (setf (plist-get entry :status) 'failed
                 (plist-get entry :error) (error-message-string err))
           nil))))))

(defun agent-chat--markdown-pair-end (text start open close)
  "Find the closing delimiter for OPEN at START in TEXT, respecting escapes."
  (let ((at (1+ start)) (depth 1))
    (while (and (< at (length text)) (> depth 0))
      (let ((char (aref text at)))
        (cond ((= char ?\\) (cl-incf at))
              ((= char open) (cl-incf depth))
              ((= char close) (cl-decf depth))))
      (cl-incf at))
    (when (= depth 0) (1- at))))

(defun agent-chat--markdown-link (text start)
  "Parse an inline link at START in TEXT as (END LABEL TARGET), or nil.
Accept balanced brackets/parentheses, angle destinations and quoted titles.
Incomplete streamed links remain literal until the closing delimiter arrives."
  (when-let* ((label-end (agent-chat--markdown-pair-end text start ?\[ ?\]))
              (open (1+ label-end))
              ((and (< open (length text)) (= (aref text open) ?\()))
              (close (agent-chat--markdown-pair-end text open ?\( ?\))))
    (let* ((inside (string-trim (substring text (1+ open) close)))
           (at 0) target rest)
      (if (string-prefix-p "<" inside)
          (when (string-match ">" inside 1)
            (setq target (substring inside 1 (match-beginning 0))
                  rest (substring inside (match-end 0))))
        (while (and (< at (length inside)) (not (memq (aref inside at) '(?\s ?\t ?\n))))
          (when (= (aref inside at) ?\\) (cl-incf at))
          (setq at (min (length inside) (1+ at))))
        (setq target (substring inside 0 at) rest (substring inside at)))
      (when (and target (not (string-empty-p target))
                 (or (string-empty-p rest)
                     (string-match-p "\\`[ \t]+\\(?:\"[^\"\n]*\"\\|'[^'\n]*'\\)[ \t]*\\'" rest)))
        (list (1+ close) (substring text (1+ start) label-end)
              (replace-regexp-in-string "\\\\\\([][()<>\\\\]\\)" "\\1" target))))))

(defvar agent-chat--markdown-image-context nil
  "Cons of the assistant message's origin and restore directories, or nil.")
(defvar agent-chat--markdown-image-thumbnails t
  "Whether the current history view may show file thumbnails.")
(defvar agent-chat--markdown-image-settled nil
  "Whether the assistant entry being formatted belongs to a settled turn.")
(defvar-local agent-chat--file-image-cache nil
  "Raster images and failed lookups for the current workspace.")

(defun agent-chat--markdown-image-text (text start link &optional thumbnail)
  "Render the image LINK in TEXT at START, optionally with THUMBNAIL.
Return text carrying the original markup and the message's path context."
  (let* ((target (nth 2 link))
         (source (substring text start (car link)))
         (reference (list :target target
                          :directory (car agent-chat--markdown-image-context)
                          :restore-directory (cdr agent-chat--markdown-image-context)))
         (alt (string-trim (agent-chat--inline-markdown (cadr link) t)))
         (image (and thumbnail (agent-chat--file-thumbnail reference))))
    (if image
        (propertize "\ufffc" 'display image 'agent-chat-file-image reference
                    'agent-chat-math-source (list source)
                    'help-echo "Click or RET to open the image preview")
      (propertize (if (string-empty-p alt) "[Image]" alt)
                  'face 'link 'agent-chat-file-image reference
                  'agent-chat-math-source (list source)
                  'help-echo target 'mouse-face 'highlight))))

(defun agent-chat--inline-markdown (text &optional no-links)
  "Render inline Markdown in TEXT, retaining link targets as inert properties.
NO-LINKS prevents nested links inside labels.  Code spans remain literal."
  (let ((start 0) parts)
    (while (string-match (rx (or "`" "**" "![" "[" "$$" "$" (seq "\\" anychar))) text start)
      (let* ((at (match-beginning 0)) (end (match-end 0))
             (token (match-string 0 text)) rendered)
        (push (substring text start at) parts)
        (cond
         ((member token '("\\(" "\\[" "$" "$$"))
          (if-let* ((formula (agent-chat--math-fragment text at)))
              (setq end (car formula)
                    rendered (agent-chat--math-render
                              (substring text at end) (cadr formula) (nth 2 formula)))
            ;; Keep unfinished math intact while the agent is still streaming.
            (when (member token '("\\(" "\\[" "$$"))
              (setq end (length text) rendered (substring text at)))))
         ((string-prefix-p "\\" token)
          (setq rendered (if (string-match-p "[[:punct:]]" (substring token 1))
                             (substring token 1) token)))
         ((equal token "`")
          (while (and (< end (length text)) (= (aref text end) ?`)) (cl-incf end))
          (let ((scan end) close)
            (while (and (not close) (string-match "`+" text scan))
              (setq scan (match-end 0))
              (when (= (- scan (match-beginning 0)) (- end at))
                (setq close (match-beginning 0))))
            (when close
              (setq rendered (propertize (substring text end close) 'face 'agent-chat-code)
                    end scan))))
         ((equal token "**")
          (when (string-match (regexp-quote token) text end)
            (let ((close (match-beginning 0)) (after (match-end 0)))
              (setq rendered (agent-chat--inline-markdown (substring text end close) no-links)
                    end after)
              (add-face-text-property 0 (length rendered) 'bold t rendered))))
         ((and (equal token "![") (not no-links) agent-chat--markdown-image-context)
          (if-let* ((link (agent-chat--markdown-link text (1+ at))))
              (setq end (car link) rendered (agent-chat--markdown-image-text text at link))
            (setq end (length text))))
         ((and (equal token "[") (not no-links)
               (not (and (> at 0) (= (aref text (1- at)) ?!))))
          (when-let* ((link (agent-chat--markdown-link text at)))
            (setq end (car link)
                  rendered (agent-chat--inline-markdown (cadr link) t))
            (add-face-text-property 0 (length rendered) 'link nil rendered)
            (add-text-properties 0 (length rendered)
                                 (list 'agent-chat-link (nth 2 link)
                                       'help-echo (nth 2 link) 'mouse-face 'highlight) rendered))))
        (push (or rendered (substring text at end)) parts)
        (setq start end)))
    (push (substring text start) parts)
    (apply #'concat (nreverse parts))))

(defun agent-chat--link-target (target &optional directory)
  "Resolve TARGET as a web URL or workspace-host file with line and column.
This only parses text; it never visits files or fetches URLs while rendering."
  (when (string-match-p "[[:cntrl:]]" target) (user-error "Invalid link target"))
  (if (string-match-p "\\`https?://[^ /]+" target)
      (list :url target)
    (let ((path target) line column)
      (when (string-prefix-p "file:" path)
        (unless (string-match "\\`file://\\(?:localhost\\)?\\(/.*\\)\\'" path)
          (user-error "Unsupported file URL"))
        (setq path (decode-coding-string (url-unhex-string (match-string 1 path)) 'utf-8)))
      (when (string-match "\\(?::\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\|#L\\([0-9]+\\)\\(?:C\\([0-9]+\\)\\)?\\)\\'" path)
        (setq line (string-to-number (or (match-string 1 path) (match-string 3 path)))
              column (when-let* ((value (or (match-string 2 path) (match-string 4 path))))
                       (string-to-number value))
              path (substring path 0 (match-beginning 0))))
      (when (or (string-empty-p path) (string-prefix-p "#" path)
                (string-match-p "[[:cntrl:]]" path)
                (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" path))
        (user-error "Unsupported link target: %s" target))
      (list :file (agent-chat--workspace-file path (or directory default-directory))
            :line line :column column))))

(defun agent-chat--open-link (target)
  "Visit TARGET only after an explicit click or RET on a rendered link."
  (agent-chat--visit-link (agent-chat--link-target target)))

(defun agent-chat--visit-link (destination)
  "Visit the resolved link DESTINATION after an explicit user action."
  (if-let* ((url (plist-get destination :url)))
      (browse-url url)
    (let ((file (plist-get destination :file))
          (enable-local-eval nil) (enable-local-variables :safe))
      (unless (file-exists-p file) (user-error "File does not exist: %s" file))
      (find-file-other-window file)
      (when-let* ((line (plist-get destination :line)))
        (goto-char (point-min))
        (forward-line (max 0 (1- line)))
        (when-let* ((column (plist-get destination :column)))
          (move-to-column (max 0 (1- column))))))))

(defun agent-chat--image-destination (reference &optional confirm)
  "Resolve image REFERENCE, asking about an unknown origin only with CONFIRM."
  (let* ((target (plist-get reference :target))
         (origin (plist-get reference :directory))
         (restore (or (plist-get reference :restore-directory) default-directory))
         (unknown (and (not origin) (not (file-name-absolute-p target))
                       (not (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" target)))))
    (when (or confirm (not unknown))
      (let ((destination (agent-chat--link-target target (or origin restore))))
        (when unknown
          (let* ((file (plist-get destination :file))
                 (directory (file-name-directory file)))
            (setf (plist-get destination :file)
                  (read-file-name "Confirm image file: " directory file t
                                  (file-name-nondirectory file)))))
        destination))))

(defun agent-chat--raster-file-type (file)
  "Return the supported raster format associated with FILE's extension."
  (cdr (assoc-string (or (file-name-extension file) "")
                     '(("png" . png) ("jpg" . jpeg) ("jpeg" . jpeg)
                       ("gif" . gif) ("webp" . webp)) t)))

(defun agent-chat--native-raster-image (data type frame)
  "Return a display spec for DATA of TYPE when FRAME can decode it."
  (let* ((probe (create-image data type t :scale 1 :width 1 :height 1 :margin 1))
         (size (when probe
                 ;; Emacs can include the image specification in decoder logs.
                 (let ((inhibit-message t) (message-log-max nil))
                   (image-size probe t frame)))))
    ;; Failed decodes use the supplied dimensions without adding margins.
    (when (and size (> (car size) 1) (> (cdr size) 1))
      (create-image data type t :scale 1 :ascent 'center :margin 0))))

(defun agent-chat--read-raster-file (file type &optional frame)
  "Read regular FILE of TYPE for display on FRAME."
  (unless (image-type-available-p type)
    (user-error "This Emacs cannot decode %s images" type))
  (unless (file-regular-p file)
    (user-error "Image file is missing or not a regular file: %s" file))
  (let ((data (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (buffer-string))))
    (unless (eq (image-type-from-data data) type)
      (user-error "Invalid %s image: %s" type file))
    (or (agent-chat--native-raster-image data type frame)
        (user-error "Cannot decode image: %s" file))))

(defun agent-chat--load-file-thumbnail (file type workspace frame)
  "Read local FILE of TYPE if its real path is inside WORKSPACE on FRAME."
  (condition-case nil
      (let* ((file-name-handler-alist nil)
             (canonical (file-truename file)))
        (when (file-in-directory-p canonical workspace)
          (agent-chat--read-raster-file canonical type frame)))
    ((file-error user-error) nil)))

(defun agent-chat--read-workspace-png (file workspace)
  "Read local FILE for resizing only while its real path is inside WORKSPACE."
  (let* ((file-name-handler-alist nil)
         (canonical (file-truename file)))
    (when (file-in-directory-p canonical workspace)
      (agent-chat--read-thumbnail-file canonical 16000000))))

(defun agent-chat--file-thumbnail (reference)
  "Fit REFERENCE to the history window using a cached local image."
  (let* ((window agent-chat--math-window)
         (workspace (unless (file-remote-p default-directory)
                      (file-name-as-directory (expand-file-name default-directory)))))
    (when (and workspace (window-live-p window) (display-images-p (window-frame window))
               (cl-notany (lambda (key)
                            (when-let* ((path (plist-get reference key)))
                              (file-remote-p path)))
                          '(:directory :restore-directory :target)))
      (when-let* ((destination (condition-case nil (agent-chat--image-destination reference)
                                  (user-error nil)))
                  (file (plist-get destination :file))
                  ((and (not (plist-get destination :line)) (not (file-remote-p file))
                        (string-prefix-p workspace file)))
                  (type (agent-chat--raster-file-type file)))
        (let* ((key (cons workspace file))
               (image (if (eq type 'png)
                          (agent-chat--png-thumbnail
                           (cons 'file key) '(480 . 320)
                           (lambda () (agent-chat--read-workspace-png file workspace)))
                        (unless agent-chat--file-image-cache
                          (setq agent-chat--file-image-cache (make-hash-table :test #'equal)))
                        (let ((cached (gethash key agent-chat--file-image-cache 'unread)))
                          (if (eq cached 'unread)
                              (puthash key (agent-chat--load-file-thumbnail
                                            file type workspace (window-frame window))
                                       agent-chat--file-image-cache)
                            cached)))))
          (when image
            (let ((spec (copy-sequence image)))
              (setf (image-property spec :max-width)
                    (max 1 (- (window-body-width window t) (* 4 (window-font-width window))))
                    (image-property spec :max-height)
                    (max 1 (/ (* 2 (window-body-height window t)) 3)))
              spec)))))))

;;;; Optional Embark targets for rendered links and images

(defvar embark-target-finders)
(defvar embark-keymap-alist)

(defun agent-chat--embark-target-link ()
  "Find the rendered link at point, letting active regions take precedence.
URL targets use Embark's standard actions.  File targets contain the resolved
path, without a line suffix that file actions could mistake for a filename."
  (when (and (derived-mode-p 'agent-chat-view-mode) (not (use-region-p)))
    (when-let* ((link (get-text-property (point) 'agent-chat-link))
                (destination (condition-case nil (agent-chat--link-target link)
                               (user-error nil))))
      (let ((start (previous-single-property-change
                    (1+ (point)) 'agent-chat-link nil (point-min)))
            (end (next-single-property-change
                  (point) 'agent-chat-link nil (point-max))))
        (if-let* ((url (plist-get destination :url)))
            `(url ,url ,start . ,end)
          `(agent-chat-file-link ,(plist-get destination :file) ,start . ,end))))))

(defun agent-chat--embark-target-image ()
  "Find a displayed image at point, letting active regions take precedence."
  (when (and (derived-mode-p 'agent-chat-prompt-mode 'agent-chat-view-mode)
             (not (use-region-p)))
    (when-let* ((property (cond ((get-text-property (point) 'agent-chat-preview-data)
                                'agent-chat-preview-data)
                               ((get-text-property (point) 'agent-chat-file-image)
                                'agent-chat-file-image)
                               ((get-text-property (point) 'agent-chat-image)
                                'agent-chat-image))))
      (let ((start (previous-single-property-change
                    (1+ (point)) property nil (point-min)))
            (end (next-single-property-change (point) property nil (point-max))))
        `(agent-chat-image ,(pcase property
                             ('agent-chat-preview-data "Mermaid diagram")
                             ('agent-chat-file-image
                              (plist-get (get-text-property (point) property) :target))
                             (_ "Image attachment"))
                           ,start . ,end)))))

(defun agent-chat-visit-file-reference (file)
  "Visit FILE, retaining the current rendered reference's line and column.
As an Embark action, other file operations still receive just the file path.
Outside the source link, such as in an Embark collection, visit FILE normally."
  (interactive "fFile: ")
  (let* ((link (get-text-property (point) 'agent-chat-link))
         (destination (and link (condition-case nil (agent-chat--link-target link)
                                 (user-error nil)))))
    (agent-chat--open-link
     (if (equal (expand-file-name file) (plist-get destination :file)) link file))))

(defvar agent-chat--embark-file-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-chat-visit-file-reference)
    map)
  "Default action for file references; other actions come from Embark.")

(defvar agent-chat--embark-image-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-chat-preview-image)
    map)
  "Open the image at point in a native, zoomable preview.")

(defun agent-chat--enable-embark ()
  "Recognize links and images locally when optional Embark is loaded."
  (when (featurep 'embark)
    (add-hook 'embark-target-finders #'agent-chat--embark-target-link nil t)
    (add-hook 'embark-target-finders #'agent-chat--embark-target-image nil t)))

(with-eval-after-load 'embark
  (add-to-list 'embark-keymap-alist
               '(agent-chat-file-link agent-chat--embark-file-link-map embark-file-map))
  (add-to-list 'embark-keymap-alist
               '(agent-chat-image . agent-chat--embark-image-map))
  ;; Also support loading Embark for the first time from an existing session.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-chat-prompt-mode 'agent-chat-view-mode)
        (agent-chat--enable-embark)))))

(defvar agent-chat--markdown-width nil
  "Available text columns, excluding the message gutter, during rendering.")

(defun agent-chat--table-cells (line)
  "Split a Markdown table LINE at unescaped pipes outside code spans.
Return nil when LINE has no delimiters.  Optional outer pipes are removed."
  (let ((line (string-trim line)) (at 0) (start 0) code cells found trailing)
    (while (< at (length line))
      (pcase (aref line at)
        (?\\ (setq at (min (length line) (+ at 2)) trailing nil))
        (?` (let ((end at))
              (while (and (< end (length line)) (= (aref line end) ?`))
                (cl-incf end))
              (cond ((not code) (setq code (- end at)))
                    ((= code (- end at)) (setq code nil)))
              (setq at end trailing nil)))
        (?| (if code (setq at (1+ at) trailing nil)
              (push (substring line start at) cells)
              (setq found t trailing t start (1+ at) at (1+ at))))
        (_ (setq at (1+ at) trailing nil))))
    (when found
      (push (substring line start) cells)
      (setq cells (nreverse cells))
      (when (string-prefix-p "|" line) (setq cells (cdr cells)))
      (when trailing (setq cells (butlast cells)))
      (mapcar (lambda (cell)
                (replace-regexp-in-string "\\\\|" "|" (string-trim cell) t t)) cells))))

(defun agent-chat--table-alignments (header delimiter)
  "Return column alignments when HEADER and DELIMITER start a table."
  (when (and delimiter (string-match-p "\\`[-:| \t]+\\'" delimiter))
    (let ((head (agent-chat--table-cells header))
          (cells (agent-chat--table-cells delimiter)))
      (when (and head cells (= (length head) (length cells))
                 (cl-every (lambda (cell) (string-match-p "\\`:?-\\{3,\\}:?\\'" cell)) cells))
        (mapcar (lambda (cell)
                  (cond ((and (string-prefix-p ":" cell) (string-suffix-p ":" cell)) 'center)
                        ((string-suffix-p ":" cell) 'right)
                        (t 'left))) cells)))))

(defun agent-chat--table-cell-width (text)
  "Measure TEXT in columns, accounting for previews in the reading window."
  (if (and (window-live-p agent-chat--math-window)
           (display-graphic-p (window-frame agent-chat--math-window)))
      (/ (float (ebox-string-pixel-width text)) (window-font-width agent-chat--math-window))
    (string-width text)))

(defun agent-chat--wrap-cell (text width)
  "Wrap propertized TEXT within WIDTH columns, preserving every nonspace char.
Use native pixel layout for previews, keeping each formula image whole."
  (if (and (window-live-p agent-chat--math-window)
           (display-graphic-p (window-frame agent-chat--math-window))
           (text-property-not-all 0 (length text) 'agent-chat-math-source nil text))
      (let* ((ebox-viewport-width (* (max 2 width) (window-font-width agent-chat--math-window)))
             (ebox-viewport-height 1)
             (text (copy-sequence text))
             (pos 0))
        ;; A formula wider than its column must fit before Ebox wraps it.
        ;; Copy the display spec so the shared Org preview stays full-sized.
        (while (< pos (length text))
          (let* ((end (next-single-property-change pos 'display text (length text)))
                 (display (get-text-property pos 'display text)))
            (when (eq (car-safe display) 'image)
              (let ((image (copy-tree display)))
                ;; Keep Org's font-relative dimensions.  Measuring with
                ;; `image-size' here would use the frame font, underestimating
                ;; scaled buffer images and letting the table clip them.
                (setf (image-property image :max-width) ebox-viewport-width)
                (put-text-property pos end 'display image text)))
            (setq pos end)))
        (agent-chat--native-history-lines
         (ebox-render
          (ebox-node-create 'box '(:wrap-mode char)
                            (list (ebox-text-create text))))))
    (let ((width (max 2 width)) result)
      (dolist (part (split-string (replace-regexp-in-string "\t" " " text t t) "\n" nil))
        (while (> (string-width part) width)
          (let* ((prefix (truncate-string-to-width part width))
                 ;; Undisplayable characters may be wider than a tiny viewport.
                 ;; Always consume one so arbitrary agent text cannot stall Emacs.
                 (end (max 1 (length prefix)))
                 (space (string-match "[ ]+[^ ]*\\'" prefix)))
            (when (and space (> space 0)) (setq end space))
            (push (substring part 0 end) result)
            (setq part (string-trim-left (substring part end)))))
        (push part result))
      (nreverse result))))

(defun agent-chat--table (rows alignments width)
  "Render ROWS with ALIGNMENTS in WIDTH columns, without changing source.
Narrow windows use labeled fields instead of squeezing columns to nothing."
  (let* ((ebox--measure-buffer (if (window-live-p agent-chat--math-window)
                                  (window-buffer agent-chat--math-window)
                                ebox--measure-buffer))
         (unit (if (and (window-live-p agent-chat--math-window)
                        (display-graphic-p (window-frame agent-chat--math-window)))
                   (window-font-width agent-chat--math-window) 1))
         (count (length alignments))
         (rows (mapcar (lambda (row)
                         (cl-loop for column below count
                                  collect (agent-chat--inline-markdown
                                           (replace-regexp-in-string
                                            "<br[ \t]*/?>" "\n" (or (nth column row) "") t t))))
                       rows))
         (natural (apply #'cl-mapcar
                         (lambda (&rest cells)
                           (max 1 (apply #'max
                                         (mapcar (lambda (cell)
                                                   (ceiling (apply #'max (mapcar #'agent-chat--table-cell-width
                                                                                (split-string cell "\n" nil)))))
                                                 cells)))) rows))
         (budget (- width (* 3 count) 1))
         (widths (mapcar (lambda (size) (min 6 size)) natural))
         output)
    (if (> (apply #'+ widths) budget)
        (progn
          (dolist (row (or (cdr rows) (list (make-list count ""))))
            (cl-loop for heading in (car rows) for cell in row do
                     (let ((label (copy-sequence heading)))
                       (add-face-text-property 0 (length label) 'bold t label)
                       (setq output (append output
                                            (agent-chat--wrap-cell (concat label ": " cell) width)))))
            (setq output (append output (list ""))))
          (string-join (butlast output) "\n"))
      ;; Share spare columns fairly; short columns stop growing at their content.
      (let ((remaining (- budget (apply #'+ widths))))
        (while (and (> remaining 0) (cl-some #'< widths natural))
          (cl-loop for tail on widths for wanted in natural
                   when (and (> remaining 0) (< (car tail) wanted))
                   do (setcar tail (1+ (car tail))) (cl-decf remaining))))
      (cl-labels
          ((space (size)
             (if (> unit 1) (ebox-pixel-space size) (make-string size ?\s)))
           (rule (left middle right)
             (propertize (concat left (mapconcat (lambda (size) (make-string (+ size 2) ?─))
                                                widths middle) right) 'face 'shadow))
           (row-lines (row header)
             (let* ((wrapped (cl-mapcar
                              (lambda (cell size)
                                (let ((cell (copy-sequence cell)))
                                  (when header (add-face-text-property 0 (length cell) 'bold t cell))
                                  (agent-chat--wrap-cell cell size)))
                              row widths))
                    (height (apply #'max (mapcar #'length wrapped))))
               (cl-loop for line below height collect
                        (concat
                         (propertize "│ " 'face 'shadow)
                         (mapconcat
                          #'identity
                          (cl-mapcar
                           (lambda (cell size align)
                             (let* ((text (copy-sequence (or (nth line cell) "")))
                                    (padding (max 0 (round (* unit (- size (agent-chat--table-cell-width text))))))
                                    (left (pcase align ('right padding) ('center (/ padding 2)) (_ 0))))
                               (if (string-empty-p text) (space padding)
                                 (concat (space left) text (space (- padding left))))))
                           wrapped widths alignments)
                          (propertize " │ " 'face 'shadow))
                         (propertize " │" 'face 'shadow))))))
        (push (rule "┌" "┬" "┐") output)
        (cl-loop for row in rows for index from 0 do
                 (when (> index 0) (push (rule "├" "┼" "┤") output))
                 (dolist (line (row-lines row (= index 0))) (push line output)))
        (push (rule "└" "┴" "┘") output)
        (string-join (nreverse output) "\n")))))

(defconst agent-chat--markdown-fence-regexp
  "\\` \\{0,3\\}\\(```+\\|~~~+\\)\\(.*\\)\\'"
  "Opening fence after removing the enclosing block's indentation.")

(defconst agent-chat--markdown-quote-regexp "\\` \\{0,3\\}>[ \t]?\\(.*\\)\\'"
  "One level of a Markdown block quote.")

(defconst agent-chat--markdown-list-regexp
  "\\` \\{0,3\\}\\([-+*]\\|[0-9]\\{1,9\\}[.)]\\)[ \t]+\\(.*\\)\\'"
  "Marker and first line of a Markdown list item.")

(defun agent-chat--markdown-indented-lines (input first indent)
  "Collect FIRST and its continuation lines in INPUT.
INDENT matches a continuation and captures its payload in group 1.
Return the collected lines followed by the remaining input as a cons."
  (let ((body (list first)) next)
    (while (and (setq next (seq-drop-while #'string-blank-p input))
                (string-match indent (car next)))
      (let ((line (match-string 1 (car next))))
        (while (not (eq input next)) (pop input) (push "" body))
        (pop input)
        (push line body)))
    (cons (nreverse body) input)))

(defun agent-chat--markdown-fenced-block (language code closed)
  "Format fenced CODE in LANGUAGE, including a preview when CLOSED."
  (let ((preview (and closed (equal (downcase language) "mermaid")
                      (agent-chat--mermaid-render (string-join code "\n")))))
    (concat (propertize (concat "┌ " language "\n")
                        'face 'shadow 'agent-chat-copy-decoration t)
            (if preview
                (concat preview (propertize "\n" 'line-height t))
              (agent-chat--code-block code language))
            (when closed
              (propertize "└\n" 'face 'shadow 'agent-chat-copy-decoration t)))))

(defun agent-chat--markdown-blocks (input width depth &optional source-offset)
  "Render logical lines in INPUT at WIDTH columns and nesting DEPTH.
Return text with its final line ending, so containers can style empty
lines and compose their display prefixes without changing the text.
When SOURCE-OFFSET is supplied, record the original Markdown range of
each outer block for in-place editing."
  (let (lines paragraph)
    (while input
      (let* ((before input) (line (pop input)) alignments)
        (cond
         ((string-match agent-chat--markdown-fence-regexp line)
          (let ((fence (match-string 1 line))
                (language (string-trim (match-string 2 line)))
                body closed)
            (let ((closer (concat "\\` \\{0,3\\}" (regexp-quote fence)
                                  (regexp-quote (substring fence 0 1)) "*[ \t]*\\'")))
              (while (and input (not closed))
                (let ((next (pop input)))
                  (if (string-match-p closer next)
                      (setq closed t)
                    (push next body)))))
            (push (agent-chat--markdown-fenced-block language (nreverse body) closed) lines))
          (setq paragraph nil))
         ((and (< depth 32) (string-match agent-chat--markdown-quote-regexp line))
          (let ((body (list (match-string 1 line)))
                (prefix (propertize "│ " 'face 'shadow)))
            (while (and input (string-match agent-chat--markdown-quote-regexp (car input)))
              (push (match-string 1 (pop input)) body))
            (push (agent-chat--prefix-lines
                   (agent-chat--markdown-blocks (nreverse body) (max 2 (- width 2)) (1+ depth))
                   prefix prefix prefix)
                  lines))
          (setq paragraph nil))
         ((and (< depth 32) (string-match agent-chat--markdown-list-regexp line)
               (not (string-match-p "\\`[ \t]*\\(?:[-*][ \t]*\\)\\{3,\\}\\'" line)))
          (let* ((marker (match-string 1 line))
                 (offset (match-beginning 1))
                 (indent (match-beginning 2))
                 (first (match-string 2 line))
                 (padding (make-string indent ?\s))
                 (prefix (concat (substring line 0 offset)
                                 (if (<= (length marker) 1) "•" marker)
                                 (make-string (- indent (match-end 1)) ?\s))))
            (when (and (= (length marker) 1)
                       (string-match "\\`\\[\\([ xX]\\)\\][ \t]+" first))
              (setq prefix (concat (make-string offset ?\s)
                                   (if (equal (match-string 1 first) " ") "☐ " "☑ "))
                    first (substring first (match-end 0))))
            (pcase-let* ((`(,body . ,rest)
                          (agent-chat--markdown-indented-lines
                           input first (concat "\\`" padding "\\(.*\\)\\'")))
                         (continuation (make-string (string-width prefix) ?\s)))
              (setq input rest)
              (push (agent-chat--prefix-lines
                     (agent-chat--markdown-blocks
                      body (max 2 (- width (length continuation))) (1+ depth))
                     (propertize prefix 'face 'shadow) continuation continuation)
                    lines)))
          (setq paragraph nil))
         ((and (not paragraph) (string-match "\\`\\(?:    \\|\t\\)\\(.*\\)\\'" line))
          (pcase-let ((`(,body . ,rest)
                       (agent-chat--markdown-indented-lines
                        input (match-string 1 line) "\\`\\(?:    \\|\t\\)\\(.*\\)\\'")))
            (setq input rest)
            (push (agent-chat--code-block body "") lines)))
         ((string-match "\\`[ \t]*\\(\\\\\\[\\|\\$\\$\\)" line)
          (let* ((at (match-beginning 1))
                 (remaining (string-join (cons line input) "\n"))
                 (formula (agent-chat--math-fragment remaining at)))
            (if (not formula)
                (progn (push (concat remaining "\n") lines) (setq input nil))
              (let* ((end (car formula))
                     (suffix (substring remaining end (string-search "\n" remaining end))))
                (push (concat (substring line 0 at)
                              (agent-chat--math-render
                               (substring remaining at end) (cadr formula) t)
                              (agent-chat--inline-markdown suffix) "\n")
                      lines)
                (setq input (nthcdr (cl-count ?\n remaining :end end) input)))))
          (setq paragraph nil))
         ((setq alignments (agent-chat--table-alignments line (car input)))
          (pop input)
          (let ((rows (list (agent-chat--table-cells line))) cells)
            (while (and input (setq cells (agent-chat--table-cells (car input)))
                        (<= (length cells) (length alignments)))
              (push cells rows)
              (pop input))
            (push (concat (agent-chat--table (nreverse rows) alignments width) "\n") lines))
          (setq paragraph nil))
         ((string-match "\\`#+[ \t]+\\(.*\\)\\'" line)
          (let ((heading (agent-chat--inline-markdown (match-string 1 line))))
            (add-face-text-property 0 (length heading) 'bold t heading)
            (push (concat heading "\n") lines))
          (setq paragraph nil))
         (t
          (push (concat (or (agent-chat--markdown-image-line line)
                            (agent-chat--inline-markdown line)) "\n")
                lines)
          (setq paragraph (not (string-blank-p line)))))
        (when source-offset
          ;; Each branch consumes a prefix of INPUT and emits one block.
          (let ((start source-offset))
            (while (not (eq before input))
              (cl-incf source-offset (1+ (length (pop before)))))
            (put-text-property 0 (length (car lines)) 'agent-chat-markdown-range
                               (cons start (1- source-offset)) (car lines))))))
    (apply #'concat (nreverse lines))))

(defun agent-chat--markdown (text &optional width source-offset)
  "Render TEXT as logical lines with native faces and display prefixes.
WIDTH controls layout of tables and nested blocks.  Incomplete streaming
fences retain literal contents.  SOURCE-OFFSET locates TEXT in the reply."
  (let ((rendered (agent-chat--markdown-blocks
                   (split-string text "\n" nil)
                   (or width agent-chat--markdown-width
                       (max 2 (- (agent-chat--window-columns (selected-window)) 2)))
                   0 source-offset)))
    (substring rendered 0 -1)))

(defun agent-chat--markdown-image-line (line)
  "Try to render a standalone image in LINE of a settled assistant entry."
  (when-let* ((agent-chat--markdown-image-context)
              (agent-chat--markdown-image-settled)
              (agent-chat--markdown-image-thumbnails)
              ((string-match "\\`[ \t]*!\\[" line))
              (start (- (match-end 0) 2))
              (link (agent-chat--markdown-link line (1+ start)))
              ((string-blank-p (substring line (car link)))))
    (concat (substring line 0 start)
            (agent-chat--markdown-image-text line start link t)
            (substring line (car link)))))

(defun agent-chat--entry-image-settled-p (entry)
  "Return non-nil if assistant ENTRY is ready for automatic previews."
  (and (eq (plist-get entry :role) 'assistant)
       (let ((turn (plist-get entry :image-turn)))
         (or (not turn) (not agent-chat--state)
             (not (eq turn (agent-chat--state-token agent-chat--state)))))))

(defun agent-chat--format-entry (entry index full)
  "Format ENTRY at INDEX, showing all details when FULL is non-nil."
  (if (eq (plist-get entry :role) 'permission)
      (agent-chat--format-permission entry)
    (let* ((role (plist-get entry :role))
         (prefix (pcase role ('user "› ") ('tool "  └ ")
                        ('reasoning "◇ Reasoning\n  ")
                        ('error "! Error\n  ") ('notice "— ") (_ "• ")))
         (source (plist-get entry :text))
         (text (let ((agent-chat--markdown-image-context
                      (and (eq role 'assistant)
                           (cons (plist-get entry :image-directory)
                                 (plist-get entry :image-restore-directory))))
                     (agent-chat--markdown-image-settled
                      (agent-chat--entry-image-settled-p entry)))
                 (pcase role
                   ('assistant
                    (let ((body (string-trim-left source "\\(?:[ \t\r]*\n\\)+")))
                      (agent-chat--markdown body nil (- (length source) (length body)))))
                   ('reasoning (agent-chat--markdown source))
                   (_ source))))
         ;; The native display prefix is styled independently of the text.
         (continuation (let ((indent (make-string (if (memq role '(reasoning error))
                                                     2 (string-width prefix)) ?\s)))
                         (if (eq role 'user)
                             (propertize indent 'face 'agent-chat-user)
                           indent)))
         (process (memq role '(reasoning tool subagent)))
         (expanded (or full (memq index agent-chat--expanded)))
         (detail (if (memq role '(tool subagent)) (or (plist-get entry :detail) text) text))
         (body
          (if (and process (not full))
              (concat
               (propertize
                (concat (if expanded "▾ " "▸ ")
                        (pcase role ('reasoning "Reasoning · ") ('tool "Tool · ") (_ ""))
                        (truncate-string-to-width
                         (replace-regexp-in-string "[\n\r\t ]+" " "
                                                   (string-trim (plist-get entry :text)))
                         (max 8 (min 72 (- (window-body-width) 10))) nil nil "…"))
                'agent-chat-entry index)
               (when (and expanded (not (string-empty-p detail)))
                 (concat "\n" (agent-chat--prefix-lines
                               (copy-sequence detail) "  " "  " "  "))))
            (let* ((text (agent-chat--prefix-lines
                          (copy-sequence
                           (if (and full (memq role '(tool subagent)) (plist-get entry :detail))
                               (concat text "\n" (plist-get entry :detail)) text))
                          (if (string-suffix-p "\n" prefix) continuation "")
                          continuation continuation))
                   (first-prefix (and (> (length text) 0)
                                      (get-text-property 0 'line-prefix text))))
              (concat (propertize prefix 'agent-chat-copy-decoration t
                                  'display (when (and first-prefix
                                                      (not (string-empty-p first-prefix))
                                                      (not (string-suffix-p "\n" prefix)))
                                             (concat prefix first-prefix)))
                      text)))))
    (when-let* ((face (pcase role
                        ('user 'agent-chat-user)
                        ('error 'agent-chat-error)
                        ('notice 'agent-chat-muted)
                        ('subagent 'font-lock-function-name-face)
                        ('tool (if (equal (plist-get entry :tool-status) "failed")
                                   'agent-chat-error 'agent-chat-muted))
                        ('reasoning 'agent-chat-muted))))
      (add-face-text-property 0 (length body) face t body))
    (when (and (eq role 'subagent) (not full))
      (put-text-property 0 (length body) 'agent-chat-fold-entry index body))
    body)))

(defun agent-chat--format-permission (entry)
  "Format permission ENTRY for history without response controls."
  (let ((resolved (plist-get entry :resolved)))
    (concat (propertize (format "%s %s%s"
                               (if resolved "✓" "? Approval required ·")
                               (plist-get entry :text)
                               (if resolved (format " · %s" resolved) ""))
                        'face (if resolved 'shadow 'warning))
            (unless resolved
              (when-let* ((detail (plist-get entry :detail))
                          ((not (string-empty-p detail))))
                (concat "\n  " (replace-regexp-in-string "\n" "\n  " detail t t)))))))

(defun agent-chat--entry-hidden-p (entry &optional full)
  "Return non-nil when ENTRY has no visible block.
FULL includes pending permission entries."
  (pcase (plist-get entry :role)
    ('assistant (string-blank-p (plist-get entry :text)))
    ('permission (and (not full) (not (plist-get entry :resolved))))))

(defun agent-chat--permission-approved-p (entry)
  "Whether ENTRY records an explicitly advertised allow decision.
Use the recorded option kinds, not the current bypass setting, so existing
history folds correctly without guessing whether a decision was automatic."
  (and (eq (plist-get entry :role) 'permission)
       (plist-get entry :resolved)
       (not (equal (plist-get entry :resolved) "cancelled"))
       (seq-some (lambda (option)
                   (and (equal (map-elt option 'optionId) (plist-get entry :resolved))
                        (member (map-elt option 'kind) '("allow_once" "allow_always"))))
                 (plist-get entry :options))))

(defun agent-chat--process-entry-p (entry)
  "Whether ENTRY belongs to a collapsible process group."
  (or (memq (plist-get entry :role) '(reasoning tool))
      (agent-chat--permission-approved-p entry)))

(defun agent-chat--process-group-expanded-p (start)
  "Return the effective expansion state of the group at START."
  (if-let* ((override (assq start agent-chat--process-group-overrides)))
      (cdr override)
    agent-chat-process-groups-expand-by-default))

(defun agent-chat--format-process-group (entries start)
  "Summarize consecutive process ENTRIES starting at START."
  (let* ((tools (seq-count (lambda (entry) (eq (plist-get entry :role) 'tool)) entries))
         (thoughts (seq-count (lambda (entry) (eq (plist-get entry :role) 'reasoning)) entries))
         (approvals (seq-count #'agent-chat--permission-approved-p entries))
         (failures (seq-count (lambda (entry) (equal (plist-get entry :tool-status) "failed")) entries))
         (expanded (agent-chat--process-group-expanded-p start))
         (summary (propertize
                   (concat (if expanded "▾ " "▸ ") "Activity · "
                           (string-join
                            (delq nil (list (when (> tools 0) (format "%d tool%s" tools (if (= tools 1) "" "s")))
                                            (when (> thoughts 0) (format "%d thought%s" thoughts (if (= thoughts 1) "" "s")))
                                            (when (> approvals 0) (format "%d approved" approvals))
                                            (when (> failures 0) (format "%d failed" failures))))
                            " · "))
                   'agent-chat-group start
                   'face (if (> failures 0) 'agent-chat-error 'agent-chat-muted))))
    (if (not expanded) summary
      (let ((index (1- start)))
        (concat summary "\n"
                (mapconcat
                 (lambda (entry)
                   (let ((text (agent-chat--prefix-lines
                                (agent-chat--format-entry entry (cl-incf index) nil)
                                "  " "  " "  ")))
                     (put-text-property 0 (length text) 'agent-chat-source-entry index text)
                     ;; Keep folding scope separate from clickable headings:
                     ;; selecting body text or following links must still work.
                     (when (memq (plist-get entry :role) '(reasoning tool))
                       (put-text-property 0 (length text) 'agent-chat-fold-entry index text))
                     text))
                 entries "\n"))))))

(defun agent-chat--transcript (state &optional full)
  "Format STATE, grouping consecutive tools, thoughts and granted approvals.
Blank assistant entries are omitted from the displayed transcript.
FULL includes pending approvals and details without grouping."
  (let ((entries (agent-chat--state-history state)) (index 0) parts)
    (while entries
      (cond
       ((agent-chat--entry-hidden-p (car entries) full)
        (pop entries)
        (cl-incf index))
       ((and (not full) (agent-chat--process-entry-p (car entries)))
        (let ((start index) group)
          (while (and entries (agent-chat--process-entry-p (car entries)))
            (push (pop entries) group)
            (cl-incf index))
          (push (agent-chat--format-process-group (nreverse group) start) parts)))
       (t
        (push (agent-chat--format-entry (pop entries) index full) parts)
        (cl-incf index))))
    ;; Message spacing belongs to this join.  An agent's final newline must
    ;; not add a second blank row before the next message or process group.
    ;; Trim trailing blank lines in the presentation, retaining source,
    ;; internal paragraphs, code spacing and spaces on the last content line.
    (mapconcat (lambda (part) (string-trim-right part "\n[ \t\r\n]*"))
               (nreverse parts) "\n\n")))

;;;; Standalone ACP core

(defcustom agent-chat-default-agent 'codex
  "Agent selected by default when opening a conversation."
  :type 'symbol :group 'agent-chat)

(defcustom agent-chat-new-same-window t
  "Whether `agent-chat-new' opens the new conversation in the selected window.
From either conversation pane, reuse both panes and focus the new draft.
If nil or the window is dedicated, let `pop-to-buffer' choose the window
according to `display-buffer-alist'."
  :type 'boolean :group 'agent-chat)

(defcustom agent-chat-codex-local-backend 'external
  "Backend for new Codex conversations and history in local projects.
`external' starts the configured `codex-acp' command; `emacs' uses
`codex-acp.el' and its Emacs workspace tools.  TRAMP projects and general
conversations always use `codex-acp.el'.  History opens saved sessions through
the configured backend regardless of their source.  Existing conversations
keep the backend with which they were started."
  :type '(choice (const :tag "External codex-acp" external)
                 (const :tag "Emacs codex-acp.el" emacs))
  :group 'agent-chat)

(defcustom agent-chat-agents
  '((codex :name "Codex" :command ("codex-acp")
           :handoff t
           :remote-client-maker agent-chat--codex-remote-client
           :general-client-maker agent-chat--codex-general-client)
    (magent :name "Magent" :client-maker agent-chat--magent-client
            :handoff t
            :remote t)
    (agy :name "Antigravity CLI" :client-maker agent-chat--agy-client
         :handoff t
         :remote t))
  "ACP agent configurations, independent of any other frontend.
Each value is a plist with :name and either :command (an argv list) or
:client-maker (a function taking the conversation buffer).
:remote-client-maker supplies a different factory for TRAMP projects;
:remote t declares that the ordinary client factory accepts TRAMP paths.
:general-client-maker overrides the factory for general conversations,
on either the local or a supported remote host.
External commands without a remote factory remain local-only.  Optional
:environment is a list of process environment overrides.  Commands are
passed as argv, never interpolated into a shell.  Credentials are left
to the agent's existing login and process environment.  Set :handoff t
for local agents whose normal file tools can read handoffs in their cwd."
  :type '(alist :key-type symbol :value-type plist) :group 'agent-chat)

(defcustom agent-chat-connect-timeout 30
  "Seconds allowed for initialization and session creation."
  :type 'number :group 'agent-chat)

(defcustom agent-chat-completion-auto t
  "Offer completion when / or $ is typed at a completion boundary.
Manual completion with TAB or `completion-at-point' is always available."
  :type 'boolean :group 'agent-chat)

(declare-function agy-acp-make-client "agy-acp" (&optional buffer))
(declare-function magent-acp-make-client "magent-acp" (&optional context-buffer))
(declare-function magent-runtime-ensure-initialized "magent-runtime" ())
(declare-function codex-acp-make-client "codex-acp" (&optional buffer scope))
(declare-function codex-acp-watch-background "codex-acp" (client observer))
(declare-function codex-acp-stop-background-terminal "codex-acp" (client id success failure))
(declare-function codex-acp-steer-ready-p "codex-acp" (client))
(declare-function codex-acp-steer "codex-acp" (client session-id prompt success failure))
(declare-function codex-acp-workspace-change-supported-p "codex-acp" (client))
(declare-function codex-acp-change-workspace "codex-acp" (client directory success failure))
(declare-function codex-acp-rename-session "codex-acp" (client session-id name success failure))

(cl-defstruct (agent-chat--session
               (:constructor agent-chat--session-create))
  buffer client agent cwd id (phase 'connecting) capabilities auth-methods
  model mode config-options commands title tools requests pending-updates
  busy cancelling emit stopped timers sentinel-installed startup replaying)

(cl-defstruct (agent-chat--activity (:constructor agent-chat--activity-create))
  pending-tools watching background children)

(defvar agent-chat--activities (make-hash-table :test #'eq :weakness 'key)
  "Work that outlives a prompt, keyed by the owning session object.")

(defun agent-chat--activity-for (session)
  "Get SESSION's activity without changing the layout of live sessions."
  (or (gethash session agent-chat--activities)
      (puthash session (agent-chat--activity-create) agent-chat--activities)))

(defvar agent-chat--session-archives (make-hash-table :test #'eq :weakness 'key)
  "Archive state owned by each session without changing its transport object.")

(defvar-local agent-chat--session nil)
(defvar-local agent-chat--workspace-candidate nil
  "Uncommitted replacement connection during a workspace fork.")
(defvar-local agent-chat--rename-pending nil
  "Session whose title rename is awaiting a response in this buffer.")
(defvar-local agent-chat--startup-pending nil
  "Whether this conversation is hidden until its initial session is chosen.")
(defvar-local agent-chat--handoff-pending nil
  "Identity of a cross-agent handoff starting from this buffer.")
(defvar-local agent-chat--handoff-view nil
  "Cached inherited history for the current handoff manifest and workspace.")
(defvar-local agent-chat--client-maker-override nil
  "Per-conversation backend override; `:external' uses the agent command.")
(defvar-local agent-chat--permission-bypass-session nil
  "Exact session whose allow_once requests the user chose to bypass.
Keeping the session identity prevents a replacement connection inheriting it.")
(defvar-local agent-chat--scope 'directory
  "Conversation scope: `directory' for a project, or `host' for general use.")
(defvar-local agent-chat--render-timer nil)
(defvar-local agent-chat--render-finished-at 0.0)
(defvar-local agent-chat--render-duration 0.0)

(defun agent-chat--agy-client (buffer)
  "Create Antigravity CLI's ACP client for BUFFER."
  (unless (require 'agy-acp nil t)
    (user-error "Install or update acp-collection for Antigravity CLI"))
  (let ((client (agy-acp-make-client buffer)))
    ;; Older adapters support the second-prompt transport too.
    (unless (or (map-contains-key client :steer) (map-elt client :acp-tramp-session))
      (nconc client (list (cons :steer 'prompt))))
    client))

(defun agent-chat--magent-client (buffer)
  "Create Magent's in-process ACP client for BUFFER, without its shell UI."
  (require 'magent-acp)
  (magent-runtime-ensure-initialized)
  (magent-acp-make-client buffer))

(defun agent-chat--codex-remote-client (buffer)
  "Create local Codex with Emacs project tools for BUFFER."
  (require 'codex-acp)
  (codex-acp-make-client buffer))

(defun agent-chat--codex-general-client (buffer)
  "Create local Codex with Emacs tools across BUFFER's host."
  (require 'codex-acp)
  (codex-acp-make-client buffer 'host))

(defun agent-chat--advertises-p (session key)
  "Check SESSION's ACP session capability KEY, including empty objects."
  (let ((value (map-elt (map-elt (agent-chat--session-capabilities session)
                                 'sessionCapabilities) key :absent)))
    (or (eq value t) (listp value) (hash-table-p value))))

(defun agent-chat--capability (session feature)
  "Resolve FEATURE to a flag or operation on SESSION's actual client.
Use ACP for negotiated features and client callbacks for extensions.
Read live state here, including capabilities changed after initialization."
  (when session
    (let* ((client (agent-chat--session-client session))
           (caps (agent-chat--session-capabilities session))
           (codex (map-elt client :codex-acp-state)))
      (pcase feature
        ('load (eq (map-elt caps 'loadSession) t))
        ((or 'list 'resume) (agent-chat--advertises-p session feature))
        ('fork (and (agent-chat--capability session 'load)
                    (agent-chat--advertises-p session 'fork)))
        ('image (eq (map-nested-elt caps '(promptCapabilities image)) t))
        ('rename
         (cond ((and codex (fboundp 'codex-acp-rename-session)) 'bridge)
               ((agent-chat--advertises-p session 'title) 'title)
               ((seq-some (lambda (cmd) (equal (map-elt cmd 'name) "rename"))
                          (agent-chat--session-commands session)) 'command)))
        ('quota (or (map-elt client :account-quota-reader)
                    (and (eq (map-nested-elt caps '(_meta codexRateLimits)) t)
                         (fboundp 'codex-acp-read-rate-limits))))
        ('suggest (or (map-elt client :prompt-suggestion)
                      (and codex (fboundp 'codex-acp-request-prompt-suggestion)
                           #'codex-acp-request-prompt-suggestion)))
        ('watch (or (map-elt client :watch-background)
                    (and (map-elt client :codex-acp-native-directory)
                         (fboundp 'codex-acp-watch-background) #'codex-acp-watch-background)))
        ('stop-terminal
         (or (map-elt client :stop-background-terminal)
             (and (map-elt client :codex-acp-native-directory)
                  (fboundp 'codex-acp-stop-background-terminal)
                  #'codex-acp-stop-background-terminal)))
        ((or 'steer 'steer-method)
         ;; An idle adapter may support Steer without an eligible turn.
         (if-let* ((method (map-elt client :steer)))
             (let ((ready (map-elt client :steer-ready-p)))
               (when (or (eq feature 'steer-method) (not ready)
                         (funcall ready client (agent-chat--session-id session)))
                 method))
           (and (fboundp 'codex-acp-steer-ready-p)
                (fboundp 'codex-acp-steer)
                (if (eq feature 'steer-method) codex (codex-acp-steer-ready-p client))
                #'codex-acp-steer)))
        ('workspace-blocker (map-elt client :workspace-blocker))
        ('workspace
         (or (map-elt client :change-workspace)
             (and (map-elt client :workspace-forker)
                  (agent-chat--capability session 'fork) 'fork)
             (and (fboundp 'codex-acp-workspace-change-supported-p)
                  (fboundp 'codex-acp-change-workspace)
                  (codex-acp-workspace-change-supported-p client)
                  #'agent-chat--codex-change-workspace)))))))

(defun agent-chat--codex-change-workspace (client _id directory success failure)
  "Move CLIENT to DIRECTORY and report SUCCESS or FAILURE."
  (codex-acp-change-workspace client directory success failure))

(defun agent-chat--workspace-candidate-p (session)
  "Whether SESSION is still the provisional connection for its buffer."
  (let ((buffer (agent-chat--session-buffer session)))
    (and (buffer-live-p buffer)
         (eq session (buffer-local-value 'agent-chat--workspace-candidate buffer)))))

(defun agent-chat--live-p (session)
  "Whether SESSION still belongs to its live conversation buffer."
  (and (not (agent-chat--session-stopped session))
       (buffer-live-p (agent-chat--session-buffer session))
       (eq session (buffer-local-value 'agent-chat--session
                                       (agent-chat--session-buffer session)))))

(defun agent-chat--refresh-session (session)
  "Refresh SESSION's view without modifying its draft."
  (when (agent-chat--live-p session)
    (with-current-buffer (agent-chat--session-buffer session)
      (when (memq (agent-chat--session-phase session) '(failed disconnected))
        (agent-chat-prompt-suggestions--clear)
        (agent-chat-quota--stop))
      (agent-chat--publish))))

(defun agent-chat--display-session (session &optional force)
  "Display SESSION after accepting its session choice.
FORCE also displays a reused, previously cancelled conversation."
  (when (agent-chat--live-p session)
    (with-current-buffer (agent-chat--session-buffer session)
      (when (or force agent-chat--startup-pending)
        (setq agent-chat--startup-pending nil)
        (let* ((startup (agent-chat--session-startup session))
               (origin (plist-get startup :origin-window)))
          (when (or (not origin)
                    (and (eq origin (selected-window)) (window-live-p origin)
                         (eq (window-buffer origin) (plist-get startup :origin-buffer))))
            (pop-to-buffer (current-buffer))
            (agent-chat--redraw)))))))

(defun agent-chat--notice (session text)
  "Show TEXT as a session diagnostic without terminating an active turn."
  (when (agent-chat--live-p session)
    (with-current-buffer (agent-chat--session-buffer session)
      (agent-chat--append agent-chat--state 'error text)
      (agent-chat--publish))))

(defun agent-chat--process-diagnostic (session diagnostic)
  "Display SESSION's unsolicited process DIAGNOSTIC without guessing severity.
ACP wraps raw stderr in a synthetic -32603 error, even for successful logs.
Keep that unstructured output as a notice; retain structured agent errors.
Request failures and process exits have separate, explicit error paths."
  (when (agent-chat--live-p session)
    (let ((text (agent-chat--error-text diagnostic)))
      (unless (string-blank-p text)
        (if (and (not (stringp diagnostic))
                 (eql (map-elt diagnostic 'code) -32603)
                 (not (map-contains-key diagnostic 'data))
                 (not (map-contains-key diagnostic 'type)))
            (with-current-buffer (agent-chat--session-buffer session)
              (agent-chat--append agent-chat--state 'notice (string-trim-right text))
              (agent-chat--publish))
          (agent-chat--notice session text))))))

(defun agent-chat--error-text (error-data)
  "Extract a readable message from ACP ERROR-DATA."
  (if (stringp error-data) error-data
    (format "%s" (or (map-elt error-data 'message) error-data))))

(defun agent-chat--reconnect-startup (session)
  "Return the action to restore SESSION without starting a new conversation."
  (when session
    (let ((id (agent-chat--session-id session))
          (phase (agent-chat--session-phase session))
          (startup (agent-chat--session-startup session)))
      (cond
       ((eq phase 'changing-workspace) nil)
       ;; Don't tear down a working connection that cannot be restored.
       ((and (eq phase 'ready) (not (agent-chat--restore-method session))) nil)
       ;; The process can die before a pending load receives its ID.
       ((and (or (null id) (eq phase 'failed))
             (eq (plist-get startup :action) 'load)
             (stringp (plist-get startup :id))
             (not (string-blank-p (plist-get startup :id))))
        startup)
       ;; A completed fork must not reapply its initial model settings.
       ((and (stringp id) (not (string-blank-p id)))
        (list :action 'load :id id :reconnect t))))))

(defun agent-chat--retry-load-startup (session)
  "Return the saved load action to retry when SESSION failed."
  (and session (eq (agent-chat--session-phase session) 'failed)
       (eq (plist-get (agent-chat--session-startup session) :action) 'load)
       (agent-chat--reconnect-startup session)))

(defun agent-chat--connection-error (session error-data)
  "Record a connection failure for SESSION using ERROR-DATA."
  (setf (agent-chat--session-phase session) 'failed)
  (setf (agent-chat--session-replaying session) nil
        (agent-chat--session-pending-updates session) nil)
  (if (and (eq (plist-get (agent-chat--session-startup session) :action) 'handoff)
           (buffer-local-value 'agent-chat--startup-pending (agent-chat--session-buffer session)))
      (agent-chat--handoff-failed session (agent-chat--error-text error-data))
    (agent-chat--display-session session)
    (agent-chat--notice session (agent-chat--error-text error-data))))

(defun agent-chat--archive-issue (session error-data)
  "Log an archive failure for SESSION without touching its transcript."
  (let* ((archive (agent-chat--session-archive session))
         ;; An arity error can contain a whole closure, including prompt data.
         (reason (if (eq (car error-data) 'wrong-number-of-arguments)
                     (format "Wrong number of arguments (%s)" (nth 2 error-data))
                   (error-message-string error-data))))
    (unless (and archive (equal reason (agent-chat-archive-error archive)))
      (when archive (setf (agent-chat-archive-error archive) reason))
      ;; Don't open a warning window in the middle of a streamed response.
      (let ((warning-minimum-level :error))
        (condition-case err
            (display-warning 'agent-chat (concat "History archive: " reason) :warning)
          (error (message "History archive: %s (could not log warning: %s)"
                          reason (error-message-string err))))))))

(defmacro agent-chat--with-archive-warning (session &rest body)
  "Run optional history work in BODY and warn on errors for SESSION.
Keep transport callbacks and required handoff checks outside this boundary."
  (declare (indent 1) (debug t))
  `(condition-case err
       (progn ,@body)
     (error (agent-chat--archive-issue ,session err))))

(defun agent-chat--session-archive (session)
  "Return the local archive associated with SESSION, if any."
  (gethash session agent-chat--session-archives))

(defun agent-chat--archive-open (session origin &optional id)
  "Attach SESSION's archive with history ORIGIN and optional load ID."
  (puthash session
           (agent-chat-archive-open (agent-chat--session-cwd session)
                                    (agent-chat--session-agent session)
                                    agent-chat--scope (or id (agent-chat--session-id session)) origin)
           agent-chat--session-archives))

(defun agent-chat--archive-flush (session)
  "Save SESSION's pending events while leaving failed writes available to retry."
  (when-let* ((archive (agent-chat--session-archive session)))
    (agent-chat--with-archive-warning session
      (agent-chat-archive-flush archive)
      (setf (agent-chat-archive-error archive) nil))))

(defun agent-chat--image-origin-key (entry)
  "Identify an assistant ENTRY across replays when its content and ID agree."
  (when (eq (plist-get entry :role) 'assistant)
    (let ((id (plist-get entry :message-id)) (text (plist-get entry :text)))
      (when (and (stringp id) (not (string-empty-p id)) (string-search "![" text))
        (secure-hash 'sha256 (prin1-to-string (list id text)))))))

(defun agent-chat--record-image-origins (session)
  "Record known origins of assistant image references in SESSION's active turn."
  (when-let* ((archive (agent-chat--session-archive session))
              ((agent-chat-archive-recording archive))
              (token (agent-chat--state-token agent-chat--state)))
    (dolist (entry (agent-chat--state-history agent-chat--state))
      (when-let* (((eq token (plist-get entry :image-turn)))
                  (directory (plist-get entry :image-directory))
                  (key (agent-chat--image-origin-key entry)))
        (agent-chat-archive-record-image-directory archive key directory)))))

(defun agent-chat--restore-image-origins (session)
  "Restore reliably recorded origins after SESSION has received its history."
  (with-current-buffer (agent-chat--session-buffer session)
    (let* ((archive (agent-chat--session-archive session))
           (directories (and archive (agent-chat-archive-image-directories archive))))
      (cl-loop for tail on (agent-chat--state-history agent-chat--state)
               for entry = (car tail)
               when (and (eq (plist-get entry :role) 'assistant)
                         (string-search "![" (plist-get entry :text)))
               do (setf (plist-get (car tail) :image-directory)
                        (cdr (assoc (agent-chat--image-origin-key entry) directories))
                        (plist-get (car tail) :image-restore-directory)
                        (agent-chat--session-cwd session))))))

(defun agent-chat--require-ready (session)
  "Require a ready SESSION, reporting its failure and applicable recovery."
  (unless (and session (agent-chat--live-p session)
               (eq (agent-chat--session-phase session) 'ready))
    (let* ((phase (and session (agent-chat--live-p session) (agent-chat--session-phase session)))
           (failure
            (when (and (eq phase 'failed)
                       (buffer-live-p (agent-chat--session-buffer session)))
              (with-current-buffer (agent-chat--session-buffer session)
                (cl-loop with reason for entry in (agent-chat--state-history agent-chat--state)
                         when (eq (plist-get entry :role) 'error)
                         do (setq reason (plist-get entry :text))
                         finally return reason)))))
      (user-error
       "%s; %s"
       (or failure (format "Agent is %s" (or phase 'disconnected)))
       (cond
        ((agent-chat--retry-load-startup session)
         (if (agent-chat--fork-supported-p session)
             "use C-c C-f to fork or ? r to retry the same session"
           "use ? r to retry the same session"))
        ((and (eq phase 'authentication-required)
              (length> (agent-chat--session-auth-methods session) 0))
         "open ? a to authenticate")
        ((memq phase '(connecting selecting authenticating))
         "wait for the current connection or session selection to finish")
        ((agent-chat--reconnect-startup session)
         "use ? r to reconnect to the same session")
        (t "open ? l to choose a saved session or ? n to start a new conversation"))))))

(defun agent-chat--process-exited (session status code)
  "Pause SESSION and report its process STATUS and exit or signal CODE."
  (when (agent-chat--live-p session)
    (let ((reason (format "Agent process exited (%s %d)"
                          (if (eq status 'signal) "signal" "exit code") code)))
      (with-current-buffer (agent-chat--session-buffer session)
        (agent-chat--drop-workspace-candidate)
        (agent-chat--queue-pause reason)
        (if (agent-chat--session-busy session)
            (agent-chat--finish-turn session (list :type 'error :text reason) t)
          (agent-chat--respond session 'text-choice)
          (agent-chat--append agent-chat--state 'error reason)))
      (setf (agent-chat--session-phase session) 'disconnected)
      (agent-chat--refresh-session session))))

(defun agent-chat--request (session request success &optional failure timeout)
  "Send REQUEST on SESSION; invoke SUCCESS or FAILURE exactly once.
TIMEOUT bounds connection operations, never a human approval or model turn.
Callbacks from closed/replaced sessions cannot modify the current session."
  (let ((done nil) timer)
    (cl-labels
        ((settle (callback value)
           (unless done
             (setq done t)
             (when timer
               (cancel-timer timer)
               (setf (agent-chat--session-timers session)
                     (delq timer (agent-chat--session-timers session))))
             (when (or (agent-chat--live-p session) (agent-chat--workspace-candidate-p session))
               (with-current-buffer (agent-chat--session-buffer session)
                 (funcall callback value)))))
         (failed (value &optional raw)
           ;; Emacs 30 testcover reads callback arguments and warns on `_raw'.
           (ignore raw)
           (settle (or failure
                       (lambda (err) (agent-chat--connection-error session err))) value)))
      (when timeout
        (setq timer (run-at-time timeout nil
                                 (lambda () (failed '((message . "ACP request timed out"))))))
        (push timer (agent-chat--session-timers session)))
      (condition-case err
          (progn
            (let ((default-directory (agent-chat--session-cwd session)))
              (acp-send-request
               :client (agent-chat--session-client session)
               :buffer (agent-chat--session-buffer session) :request request
               :on-success (lambda (value) (settle success value))
               :on-failure #'failed))
            ;; acp.el fails in-flight requests on exit.  Observe idle exits too.
            (when-let* ((process (map-elt (agent-chat--session-client session) :process))
                        ((processp process))
                        ((not (agent-chat--session-sentinel-installed session))))
              (setf (agent-chat--session-sentinel-installed session) t)
              (set-process-query-on-exit-flag process nil)
              (add-function :after (process-sentinel process)
                            (lambda (proc _event)
                              (when (memq (process-status proc) '(exit signal))
                                (agent-chat--process-exited
                                 session (process-status proc) (process-exit-status proc)))))))
        (error (failed (error-message-string err)))))))

(defun agent-chat--session-ready (session)
  "Mark SESSION ready and observe supported background work between prompts."
  (setf (agent-chat--session-phase session) 'ready)
  (let ((client (agent-chat--session-client session)))
    (when-let* ((watch (agent-chat--capability session 'watch)))
      (let ((activity (agent-chat--activity-for session))
            (id (agent-chat--session-id session)))
        (condition-case err
            (progn
              (funcall watch client
               (lambda (tasks)
                 (when (and (agent-chat--live-p session)
                            (equal id (agent-chat--session-id session))
                            (eq (agent-chat--session-phase session) 'ready))
                   (setf (agent-chat--activity-background activity)
                         (if (vectorp tasks) tasks 'unknown))
                   (agent-chat--refresh-session session))))
              (setf (agent-chat--activity-watching activity) watch))
          ;; A local project can also restore an older Emacs-tools thread.
          (user-error (message "Agent Chat: %s" (error-message-string err))))))))

(defun agent-chat--background-tasks (session)
  "Return SESSION's task vector, `unknown' or nil when not monitored."
  (when-let* ((activity (gethash session agent-chat--activities))
              ((eq (agent-chat--session-phase session) 'ready)))
    (agent-chat--activity-background activity)))

(defun agent-chat--new-session (session)
  "Create a new ACP session after SESSION's handshake/authentication."
  (let* ((startup (agent-chat--session-startup session))
         (handoff (plist-get startup :handoff)))
    (unless handoff (agent-chat--display-session session))
    (setf (agent-chat--session-phase session) 'connecting)
    (agent-chat--request
     session (acp-make-session-new-request :cwd (agent-chat--session-cwd session))
     (lambda (response)
       (if (not (stringp (map-elt response 'sessionId)))
           (agent-chat--connection-error session "Agent returned no session ID")
         (setf (agent-chat--session-id session) (map-elt response 'sessionId)
               (agent-chat--session-model session) (map-elt response 'models)
               (agent-chat--session-mode session) (map-elt response 'modes)
               (agent-chat--session-config-options session) (map-elt response 'configOptions))
         (condition-case err
             (progn
               (agent-chat--archive-open session 'new)
               (when handoff (agent-chat--handoff-accept session startup handoff)))
           (error
            (if handoff
                (agent-chat--connection-error session (error-message-string err))
              (agent-chat--archive-issue session err))))
         (unless (eq (agent-chat--session-phase session) 'failed)
           (agent-chat--session-ready session)
           (let ((pending (agent-chat--session-pending-updates session)))
             (setf (agent-chat--session-pending-updates session) nil)
             (dolist (notification (nreverse pending))
               (agent-chat--notification session notification)))
           (when handoff (agent-chat--display-session session))
           (agent-chat--refresh-session session))))
     (lambda (err)
       (if (and (not handoff) (agent-chat--session-auth-methods session)
                (or (equal (map-elt err 'code) -32000)
                    (string-match-p "[Aa]uth\\|[Ll]ogin\\|[Ss]ign.in"
                                    (agent-chat--error-text err))))
           (progn
             (setf (agent-chat--session-phase session) 'authentication-required)
             (agent-chat--notice session "Authentication required: open ? → Authenticate"))
         (agent-chat--connection-error session err)))
     agent-chat-connect-timeout)))

(defun agent-chat--parse-prompt-time (value)
  "Return the time of an explicit, zoned ISO 8601 timestamp VALUE."
  (when (and (stringp value)
             (string-match-p
              (rx bos (= 4 digit) "-" (= 2 digit) "-" (= 2 digit)
                  "T" (= 2 digit) ":" (= 2 digit) ":" (= 2 digit)
                  (? "." (+ digit)) (or "Z" (seq (or "+" "-") (= 2 digit) ":" (= 2 digit))) eos)
              value))
    (condition-case nil
        (let* ((parts (iso8601-parse value))
               (time (encode-time parts)))
          ;; Reject dates that encode-time silently normalizes.
          (when (equal (substring value 0 19)
                       (format-time-string "%FT%T" time (decoded-time-zone parts)))
            time))
      ((wrong-type-argument args-out-of-range) nil))))

(defun agent-chat--update-prompt-time (update)
  "Read an original message timestamp, if supplied in UPDATE."
  (or (agent-chat--parse-prompt-time (map-elt update 'timestamp))
      (agent-chat--parse-prompt-time (map-elt update 'createdAt))))

(defun agent-chat--archived-prompt-time (event)
  "Read the dispatch time of a recorded prompt EVENT.
Older Steer events were logged on acknowledgement, possibly much later."
  (agent-chat--parse-prompt-time
   (or (alist-get 'sentAt event)
       (and (equal (alist-get 'kind event) "user prompt") (alist-get 'time event)))))

(defun agent-chat--archived-prompt-text (event cwd)
  "Return the exact text of a text-only prompt EVENT recorded in CWD."
  (let ((blocks (agent-chat-archive-display-payload (alist-get 'payload event) cwd)))
    (cond ((stringp blocks) blocks)
          ((and (vectorp blocks)
                (seq-every-p (lambda (block) (equal (map-elt block 'type) "text")) blocks))
           (mapconcat (lambda (block) (map-elt block 'text)) blocks "")))))

(defun agent-chat--match-prompt-events (texts events cwd)
  "Align replayed TEXTS with prompt EVENTS in CWD, leaving uncertain matches nil."
  (let ((recorded (mapcar (lambda (event) (agent-chat--archived-prompt-text event cwd))
                          events)))
    (if (equal texts recorded) events
      ;; A partial archive may be missing earlier turns or contain gaps.
      ;; Require uniqueness on both sides, including prompts already dated.
      (let ((by-text (make-hash-table :test #'equal))
            (counts (make-hash-table :test #'equal)))
        (dolist (text texts) (cl-incf (gethash text counts 0)))
        (cl-loop for text in recorded for event in events
                 do (push event (gethash text by-text)))
        (cl-loop for text in texts for matches = (gethash text by-text)
                 collect (and (= (gethash text counts) 1) (not (cdr matches)) (car matches)))))))

(defun agent-chat--restore-prompt-times (session)
  "Fill missing times from unambiguous local prompt records for SESSION."
  (with-current-buffer (agent-chat--session-buffer session)
    (when-let* ((archive (agent-chat--session-archive session))
                (cwd (agent-chat--session-cwd session))
                (prompts (seq-filter (lambda (entry) (eq (plist-get entry :role) 'user))
                                     (agent-chat--state-history agent-chat--state)))
                ((seq-some (lambda (entry) (not (plist-get entry :sent-at))) prompts)))
      (let* ((texts (mapcar (lambda (entry) (plist-get entry :text)) prompts))
             (events (agent-chat-archive-prompt-events archive cwd))
             (matches (agent-chat--match-prompt-events texts events cwd)))
        (cl-loop for entry in prompts for event in matches
                 when (and event (not (plist-get entry :sent-at)))
                 do (setf (plist-get entry :sent-at) (agent-chat--archived-prompt-time event)))))))

(defun agent-chat--replay-update (session update)
  "Import historical ACP UPDATE into SESSION; render when loading finishes."
  (with-current-buffer (agent-chat--session-buffer session)
    (let* ((state agent-chat--state)
           (kind (map-elt update 'sessionUpdate))
           (role (pcase kind
                   ("user_message_chunk" 'user)
                   ("agent_message_chunk" 'assistant)
                   ("agent_thought_chunk" 'reasoning)))
           (id (map-elt update 'messageId)))
      (cond
       (role
        (let* ((text (agent-chat--content-text (map-elt update 'content) (eq role 'user)))
               (time (and (eq role 'user) (agent-chat--update-prompt-time update)))
               (last (car (last (agent-chat--state-history state)))))
          (if (and (eq (plist-get last :role) role)
                   (equal (plist-get last :message-id) id))
              (progn
                (setf (plist-get last :text) (concat (plist-get last :text) text))
                (when (and time (not (plist-get last :sent-at)))
                  (setf (plist-get last :sent-at) time)))
            (setf (agent-chat--state-history state)
                  (append (agent-chat--state-history state)
                          (list (append (list :role role :text text :message-id id)
                                        (when (eq role 'user) (list :sent-at time)))))))))
       ((member kind '("tool_call" "tool_call_update"))
        (when-let* ((tool-id (map-elt update 'toolCallId)))
          (let* ((tool (agent-chat--merge-tool
                        (alist-get tool-id (agent-chat--session-tools session) nil nil #'equal)
                        update))
                 (entry (seq-find (lambda (item) (equal (plist-get item :tool-id) tool-id))
                                  (agent-chat--state-history state))))
            (setf (alist-get tool-id (agent-chat--session-tools session) nil nil #'equal) tool)
            (unless entry
              (setq entry (list :role 'tool :text "" :tool-id tool-id
                                :tool-status nil :detail nil))
              (setf (agent-chat--state-history state)
                    (append (agent-chat--state-history state) (list entry))))
            (agent-chat--set-tool-entry entry (agent-chat--tool-event tool)))))))))

(defun agent-chat--restore-method (session)
  "Return SESSION's supported restore method, preferring history loading."
  (cond ((agent-chat--capability session 'load) 'load)
        ((agent-chat--capability session 'resume) 'resume)))

(defun agent-chat--load-session (session id &optional after-load)
  "Restore ACP session ID into SESSION, then optionally call AFTER-LOAD.
Prefer session/load with history replay; session/resume continues without
replaying earlier messages when loading is not advertised."
  ;; Keep one restore intent for history, deduplication and failed retries.
  (setf (agent-chat--session-startup session)
        (plist-put (plist-put (copy-sequence (agent-chat--session-startup session))
                              :action 'load) :id id))
  (unless after-load (agent-chat--display-session session))
  (let ((method (agent-chat--restore-method session))
        (reconnect (plist-get (agent-chat--session-startup session) :reconnect)))
    (if (not method)
        (agent-chat--connection-error session "Agent does not support session/load or session/resume")
      (setf (agent-chat--session-phase session) 'connecting
            (agent-chat--session-replaying session) (eq method 'load))
      (with-current-buffer (agent-chat--session-buffer session)
        (unless reconnect
          (setf (agent-chat--state-history agent-chat--state) nil))
        (setf (agent-chat--session-tools session) nil)
        (agent-chat--with-archive-warning session
          (agent-chat--archive-open session method id)))
      (agent-chat--request
       session (funcall (if (eq method 'load)
                            #'acp-make-session-load-request
                          #'acp-make-session-resume-request)
                        :session-id id :cwd (agent-chat--session-cwd session)
                        :mcp-servers [])
       (lambda (response)
         (if (and (map-elt response 'sessionId)
                  (not (equal (map-elt response 'sessionId) id)))
             (agent-chat--connection-error session "Agent restored a different session")
           ;; A replacement client queues updates until its ID is confirmed.
           ;; Keep the old transcript on failure or a replay-free resume.
           (when (and reconnect (eq method 'load))
             (with-current-buffer (agent-chat--session-buffer session)
               (setf (agent-chat--state-history agent-chat--state) nil)))
           (setf (agent-chat--session-id session) id
                 (agent-chat--session-model session) (map-elt response 'models)
                 (agent-chat--session-mode session) (map-elt response 'modes)
                 (agent-chat--session-config-options session) (map-elt response 'configOptions))
           (let ((pending (agent-chat--session-pending-updates session)))
             (setf (agent-chat--session-pending-updates session) nil)
             (dolist (notification (nreverse pending))
               (agent-chat--notification session notification)))
           (when (eq method 'load)
             (agent-chat--with-archive-warning session
               (agent-chat--restore-image-origins session))
             (agent-chat--with-archive-warning session
               (agent-chat--restore-prompt-times session)))
           (setf (agent-chat--session-replaying session) nil)
           (agent-chat--archive-flush session)
           (when (eq method 'resume)
             (with-current-buffer (agent-chat--session-buffer session)
               (agent-chat--append
                agent-chat--state 'notice
                (if reconnect "Reconnected to the same session"
                  "Session resumed · Earlier messages remain in the agent's context but are not replayed here"))))
           (if after-load (funcall after-load)
             (agent-chat--session-ready session)
             (agent-chat--refresh-session session))))
       (lambda (err) (agent-chat--connection-error session err))
       agent-chat-connect-timeout))))

(defun agent-chat--fork-supported-p (session)
  "Whether SESSION advertises forking and history loading."
  (agent-chat--capability session 'fork))

(defun agent-chat--capture-fork-settings (session)
  "Capture portable settings from SESSION in dependency order.
Permission modes and directory grants belong to the original workspace."
  (cl-loop for category in '("model" "thought_level")
           for option = (car (agent-chat--session-options session category))
           for value = (map-elt option 'currentValue)
           when (and (stringp value) (not (string-blank-p value)))
           collect (cons category value)))

(defun agent-chat--restore-fork-settings (session settings success failure)
  "Apply SETTINGS to SESSION, calling SUCCESS or FAILURE before publishing it."
  (if (null settings)
      (funcall success)
    (let* ((category (caar settings))
           (value (cdar settings))
           (option (car (agent-chat--session-options session category))))
      (cl-labels
          ((next ()
             ;; A model change can replace both the effort choices and their IDs.
             (if (equal value (map-elt (car (agent-chat--session-options session category))
                                       'currentValue))
                 (agent-chat--restore-fork-settings session (cdr settings) success failure)
               (funcall failure (format "Agent did not restore %s" category)))))
        (cond
         ((not option) (funcall failure (format "Fork setting unavailable: %s" category)))
         ((equal (map-elt option 'currentValue) value) (next))
         (t (condition-case err
                (agent-chat--set-option-value session (map-elt option 'id) value
                                              #'next failure 'connecting)
              (user-error (funcall failure (error-message-string err))))))))))

(defun agent-chat--fork-settings (session settings)
  "Restore captured model/effort SETTINGS, then finish SESSION's fork."
  (agent-chat--restore-fork-settings
   session settings
   (lambda ()
     (agent-chat--session-ready session)
     (agent-chat--display-session session)
     (agent-chat--refresh-session session))
   (lambda (err) (agent-chat--connection-error session err))))

(defun agent-chat--fork-session (session)
  "Fork SESSION's startup source using its newly initialized ACP client."
  (if (not (agent-chat--fork-supported-p session))
      (agent-chat--connection-error session "Agent must support session/fork and session/load")
    (let* ((startup (agent-chat--session-startup session))
           (source-id (plist-get startup :id)))
      (agent-chat--request
       session (acp-make-session-fork-request :session-id source-id
                                             :cwd (agent-chat--session-cwd session))
       (lambda (response)
         (let ((id (map-elt response 'sessionId)))
           (if (not (and (stringp id) (not (string-empty-p id)) (not (equal id source-id))))
               (agent-chat--connection-error session "Agent returned an invalid fork session ID")
             ;; Commit the new identity before loading.  A retry must never
             ;; issue another non-idempotent fork after this point.
             (setf (agent-chat--session-id session) id
                   (agent-chat--session-startup session)
                   (plist-put (plist-put (copy-sequence startup) :action 'load) :id id)
                   (agent-chat--session-pending-updates session) nil)
             (agent-chat--load-session
              session id (lambda () (agent-chat--fork-settings session (plist-get startup :settings)))))))
       nil agent-chat-connect-timeout))))

(defun agent-chat--session-title-label (title)
  "Return a plain single-line TITLE, or Untitled when it is absent."
  (let ((text (if (stringp title)
                  (string-trim
                   (replace-regexp-in-string "[[:space:][:cntrl:]]+" " "
                                             (substring-no-properties title)))
                "")))
    (if (string-empty-p text) "Untitled" text)))

(defun agent-chat--session-label (item)
  "Return a bounded, single-line history label for ITEM, retaining its ID."
  (format "%s · %s"
          (truncate-string-to-width (agent-chat--session-title-label (map-elt item 'title))
                                    60 nil nil "…")
          (map-elt item 'sessionId)))

(defun agent-chat--session-id-input (text)
  "Return a single session ID from TEXT, or signal a user error."
  (let ((id (and (stringp text) (string-trim (substring-no-properties text)))))
    (unless (and id (not (string-empty-p id)) (not (string-match-p "[[:cntrl:]]" id)))
      (user-error "Enter a nonblank, single-line session ID"))
    id))

(defun agent-chat--open-session-choice (session id)
  "Open the selected ID through SESSION's backend."
  (with-current-buffer (agent-chat--session-buffer session)
    (if (and (eq (plist-get (agent-chat--session-startup session) :action) 'browse)
             agent-chat--startup-pending (zerop (buffer-size)) (null agent-chat--queue)
             (agent-chat--reuse-saved-session (agent-chat--session-cwd session)
                                             (agent-chat--session-agent session)
                                             agent-chat--scope id))
        (kill-buffer (agent-chat--session-buffer session))
      (agent-chat--display-session session t)
      (agent-chat--load-session session id))))

(defun agent-chat--select-session (session sessions &optional include-new)
  "Offer SESSION's saved SESSIONS outside the ACP process callback.
With INCLUDE-NEW require a listed choice and include New session.
Otherwise accept a selection or a literal session ID."
  (let ((choices (mapcar (lambda (item) (cons (agent-chat--session-label item) item))
                         sessions)))
    (when include-new (push '("New session" . :new) choices))
    (setf (agent-chat--session-phase session) 'selecting)
    (agent-chat--refresh-session session)
    (run-at-time
     0 nil
     (lambda ()
       (when (agent-chat--live-p session)
         (condition-case err
             (let* ((table (lambda (input predicate action)
                             (if (eq action 'metadata)
                                 '(metadata (display-sort-function . identity)
                                            (cycle-sort-function . identity))
                               (complete-with-action action choices input predicate))))
                    (choice (completing-read
                             (if include-new "Session: " "Select session or enter ID: ")
                             table nil include-new nil nil (when include-new "New session")))
                    (item (cdr (assoc choice choices))))
               (when (agent-chat--live-p session)
                 (if (eq item :new)
                     (progn (agent-chat--display-session session t)
                            (agent-chat--new-session session))
                   (agent-chat--open-session-choice
                    session (or (map-elt item 'sessionId) (agent-chat--session-id-input choice))))))
           ((quit user-error)
            (when (agent-chat--live-p session)
              (with-current-buffer (agent-chat--session-buffer session)
                (if agent-chat--startup-pending
                    (kill-buffer (current-buffer))
                  (agent-chat--refresh-session session))))
            (when (eq (car err) 'user-error) (message "%s" (error-message-string err))))))))))

(defun agent-chat--list-history (session &optional cursor include-new sessions)
  "Collect all of SESSION's project history, then offer it in one picker.
CURSOR continues pagination; SESSIONS holds earlier pages.  INCLUDE-NEW
adds New session and falls back to it if session/list is unsupported."
  (if (not (agent-chat--capability session 'list))
      (cond (include-new (agent-chat--new-session session))
            ((agent-chat--restore-method session)
             (agent-chat--select-session session nil))
            (t (agent-chat--connection-error session "Agent does not support session/list")))
    (agent-chat--request
     session (acp-make-session-list-request :cwd (agent-chat--session-cwd session)
                                            :cursor cursor)
     (lambda (response)
       (let ((sessions (append sessions (append (map-elt response 'sessions) nil)))
             (next (map-elt response 'nextCursor)))
         (if next
             (agent-chat--list-history session next include-new sessions)
           (agent-chat--select-session session sessions include-new))))
     (when (or include-new (agent-chat--restore-method session))
       (lambda (error-data)
         (agent-chat--notice session (format "Could not list saved sessions: %s"
                                            (agent-chat--error-text error-data)))
         (agent-chat--select-session session sessions include-new)))
     agent-chat-connect-timeout)))

(defun agent-chat--load-startup-session (session)
  "Restore the saved ID and any pending fork settings for SESSION."
  (let ((startup (agent-chat--session-startup session)))
    (agent-chat--load-session
     session (plist-get startup :id)
     (when (plist-get startup :forked-from)
       (lambda () (agent-chat--fork-settings session (plist-get startup :settings)))))))

(defun agent-chat--initialize-request (_session)
  "Advertise child sessions and form questions to every ACP peer."
  (let ((request (acp-make-initialize-request
                  :protocol-version 1
                  :client-info '((name . "agent-chat") (version . "0.1.0")))))
    ;; Set both explicitly so clients using the minimum acp.el version
    ;; also send empty capability objects, with no URL support.
    (setf (alist-get 'elicitation (alist-get 'clientCapabilities (alist-get :params request)))
          (list (cons 'form (make-hash-table :test #'equal))))
    (setf (alist-get 'subagents (alist-get 'clientCapabilities (alist-get :params request)))
          (make-hash-table :test #'equal))
    request))

(defun agent-chat--subscribe (session)
  "Subscribe to SESSION and stage early metadata during a workspace fork."
  (let ((client (agent-chat--session-client session))
        (buffer (agent-chat--session-buffer session)))
    (acp-subscribe-to-notifications
     :client client :buffer buffer
     :on-notification (lambda (event)
                        (cond ((agent-chat--live-p session)
                               (agent-chat--notification session event))
                              ((and (agent-chat--workspace-candidate-p session)
                                    (agent-chat--session-id session)
                                    (equal (map-nested-elt event '(params sessionId))
                                           (agent-chat--session-id session))
                                    (member (map-nested-elt event '(params update sessionUpdate))
                                            '("available_commands_update" "session_info_update"
                                              "current_mode_update" "config_option_update")))
                               ;; Apply metadata in arrival order.  Replaying old
                               ;; load updates after setting the model loses edits.
                               (agent-chat--notification session event)))))
    (acp-subscribe-to-requests
     :client client :buffer buffer
     :on-request (lambda (request)
                   (when (agent-chat--live-p session)
                     (agent-chat--incoming-request session request))))
    (acp-subscribe-to-errors
     :client client :buffer buffer
     :on-error (lambda (err)
                 (agent-chat--process-diagnostic session err)))))

(defun agent-chat--connect (session)
  "Subscribe before initializing SESSION's ACP client."
  (agent-chat--subscribe session)
  (agent-chat--request
   session (agent-chat--initialize-request session)
   (lambda (response)
     (if (not (equal (map-elt response 'protocolVersion) 1))
         (agent-chat--connection-error session "Unsupported ACP protocol version")
       (setf (agent-chat--session-capabilities session) (map-elt response 'agentCapabilities)
             (agent-chat--session-auth-methods session) (map-elt response 'authMethods))
       (let ((client (agent-chat--session-client session)))
         (when (agent-chat--capability session 'quota)
           (with-current-buffer (agent-chat--session-buffer session)
             (agent-chat-quota--start client))))
       (let ((startup (agent-chat--session-startup session)))
         (pcase (plist-get startup :action)
           ('select
            (if (agent-chat--restore-method session)
                (agent-chat--list-history session nil t)
              (agent-chat--new-session session)))
           ('browse (agent-chat--list-history session))
           ('load (agent-chat--load-startup-session session))
           ('fork (agent-chat--fork-session session))
           (_ (agent-chat--new-session session))))))
   nil agent-chat-connect-timeout))

(defun agent-chat--content-text (content &optional inline-images)
  "Return literal display text for ACP CONTENT, without fetching resources.
With INLINE-IMAGES, retain valid image data in a previewable attachment."
  (pcase (map-elt content 'type)
    ("text" (substring-no-properties (or (map-elt content 'text) "")))
    ("resource" (or (map-nested-elt content '(resource text))
                    (format "[Resource: %s]" (map-nested-elt content '(resource uri)))))
    ("resource_link" (format "%s (%s)" (or (map-elt content 'name) "Resource")
                              (map-elt content 'uri)))
    ("image" (if inline-images
                 (condition-case nil (agent-chat--image-token content)
                   (user-error "[Invalid image]"))
               "[image content]"))
    ("audio" "[audio content]")
    (_ "")))

(defun agent-chat--tool-detail (tool)
  "Format ACP TOOL details, including text output and proposed diffs."
  (string-join
   (delq nil
         (append
          (when-let* ((input (map-elt tool 'rawInput)))
            (list (format "%S" input)))
          (mapcar
           (lambda (item)
             (pcase (map-elt item 'type)
               ("diff" (format "%s\n--- before\n%s\n+++ after\n%s"
                               (or (map-elt item 'path) "Diff")
                               (or (map-elt item 'oldText) "")
                               (or (map-elt item 'newText) "")))
               (_ (when-let* ((content (map-elt item 'content)))
                    (agent-chat--content-text content)))))
           (append (map-elt tool 'content) nil)))) "\n"))

(defun agent-chat--open-tool-p (tool)
  "Whether TOOL may still receive a final status."
  (member (map-elt tool 'status) '(nil "pending" "in_progress")))

(defun agent-chat--remember-open-tools (session)
  "Keep the original row and fields of SESSION's unfinished tools."
  (let ((token (agent-chat--state-token agent-chat--state)))
    (dolist (pair (agent-chat--session-tools session))
      (when-let* ((id (car pair))
                  ((agent-chat--open-tool-p (cdr pair)))
                  (entry (seq-find (lambda (row)
                                     (and (eq token (plist-get row :turn))
                                          (equal id (plist-get row :tool-id))))
                                   (agent-chat--state-history agent-chat--state))))
        (setf (alist-get id (agent-chat--activity-pending-tools
                             (agent-chat--activity-for session)) nil nil #'equal)
              (cons entry (cdr pair)))))))

(defun agent-chat--merge-tool (previous update)
  "Merge partial UPDATE into PREVIOUS without mutating archived events."
  (let ((tool (copy-tree previous)))
    (dolist (pair update) (setf (alist-get (car pair) tool) (cdr pair)))
    tool))

(defun agent-chat--tool-event (tool)
  "Return a display event for merged TOOL."
  (let ((status (map-elt tool 'status)))
    (when (and (equal status "failed") (eq t (map-nested-elt tool '(_meta codexCancelled))))
      (setq status "cancelled"))
    (list :type 'tool :id (map-elt tool 'toolCallId)
          :text (format "%s · %s" (or (map-elt tool 'title) "Tool")
                        (or status "pending"))
          :status status :detail (agent-chat--tool-detail tool))))

(defun agent-chat--tool-update (session update)
  "Route UPDATE to its original tool, even after SESSION starts another turn."
  (when-let* ((id (map-elt update 'toolCallId))
              (activity (agent-chat--activity-for session)))
    (let* ((pending (assoc id (agent-chat--activity-pending-tools activity)))
           (emit (agent-chat--session-emit session)))
      (cond
       ((and pending (equal (map-elt update 'sessionUpdate) "tool_call_update"))
        (pcase-let* ((`(,_ ,entry . ,previous) pending)
                     (tool (agent-chat--merge-tool previous update)))
          (agent-chat--set-tool-entry entry (agent-chat--tool-event tool))
          (if (agent-chat--open-tool-p tool)
              (setcdr pending (cons entry tool))
            (setf (agent-chat--activity-pending-tools activity)
                  (delq pending (agent-chat--activity-pending-tools activity)))
            (unless emit (agent-chat--archive-flush session)))
          (agent-chat--refresh-session session)))
       ((and emit (not (agent-chat--session-cancelling session)))
        ;; An explicit new tool_call can reuse an ID from an older prompt.
        (when pending
          (setf (agent-chat--activity-pending-tools activity)
                (delq pending (agent-chat--activity-pending-tools activity))))
        (let ((tool (agent-chat--merge-tool
                     (alist-get id (agent-chat--session-tools session) nil nil #'equal) update)))
          (setf (alist-get id (agent-chat--session-tools session) nil nil #'equal) tool)
          (funcall emit (agent-chat--tool-event tool))))))))

(cl-defstruct (agent-chat--child (:constructor agent-chat--child-create))
  parent title entry replay (phase "unknown") (state (agent-chat--state-create)))

(defun agent-chat--child-status (session parent update)
  "Create or refresh one child row announced by PARENT in SESSION from UPDATE."
  (let* ((activity (agent-chat--activity-for session))
         (id (map-elt update 'sessionId))
         (child (cdr (assoc id (agent-chat--activity-children activity))))
         (title (map-elt update 'title))
         (status (map-nested-elt update '(state state)))
         (job-status (map-nested-elt update '(_meta jobStatus)))
         (stop (map-nested-elt update '(state stopReason))))
    (when (and (stringp id) (not (string-empty-p id))
               (not (equal id (agent-chat--session-id session)))
               (not (equal id parent))
               (or (not child) (equal parent (agent-chat--child-parent child))))
      (unless child
        (let ((entry (list :role 'subagent :text "" :detail "" :session-id id)))
          (setq child (agent-chat--child-create
                       :parent parent :entry entry :title id
                       :replay (agent-chat--session-create :buffer (current-buffer) :id id)))
          (push (cons id child) (agent-chat--activity-children activity))
          (setf (agent-chat--state-history agent-chat--state)
                (append (agent-chat--state-history agent-chat--state) (list entry)))))
      (when (and (stringp title) (not (string-blank-p title)))
        (setf (agent-chat--child-title child) (agent-chat--session-title-label title)))
      (when (member status '("running" "idle" "unknown"))
        (setf (agent-chat--child-phase child)
              (if (equal stop "cancelled") "cancelled" status)))
      ;; A running announcement can precede the cancellable turn.  Give
      ;; each uninterrupted interval its own identity for minibuffer choices.
      (let ((entry (agent-chat--child-entry child))
            (cancel (map-elt (map-elt update 'capabilities) 'cancel :absent)))
        (when (or (map-contains-key update 'capabilities)
                  (not (equal (agent-chat--child-phase child) "running")))
          ;; Keep the same plist in the history and the child, including
          ;; entries created before this package was reloaded.
          (unless (plist-member entry :cancel-token)
            (nconc entry (list :cancel-token nil)))
          (setf (plist-get entry :cancel-token)
                (and (equal (agent-chat--child-phase child) "running")
                     (or (listp cancel) (hash-table-p cancel))
                     (or (plist-get entry :cancel-token) (make-symbol "child-turn"))))))
      ;; Job outcomes refine the displayed status only.  The ACP turn and
      ;; its cancellation capability remain authoritative for task control.
      (let ((phase (agent-chat--child-phase child)))
        (setf (plist-get (agent-chat--child-entry child) :text)
              (format "Subagent [%s] %s"
                      (cond ((and (equal phase "idle")
                                  (member job-status '("completed" "failed" "closed" "cancelled")))
                             job-status)
                            ((and (equal phase "running") (member job-status '("queued" "waiting")))
                             job-status)
                            (t phase))
                      (agent-chat--child-title child))))
      (when (equal stop "cancelled")
        (agent-chat--child-content child))
      (when-let* ((summary (map-nested-elt update '(_meta jobSummary)))
                  ((stringp summary)))
        (setf (plist-get (agent-chat--child-entry child) :detail) summary))
      child)))

(defun agent-chat--child-content (child &optional update)
  "Refresh CHILD's detail, merging UPDATE into its own history if present.
Reuse the replay reducer so no prompt token or parent tool IDs are involved."
  (let ((agent-chat--state (agent-chat--child-state child))
        (replay (agent-chat--child-replay child)))
    (when update (agent-chat--replay-update replay update))
    ;; Codex can interrupt a turn without sending final tool events.
    ;; Only change the display rows.  A late result still replaces the label.
    (when (equal (agent-chat--child-phase child) "cancelled")
      (dolist (row (agent-chat--state-history agent-chat--state))
        (when-let* ((id (plist-get row :tool-id))
                    (tool (alist-get id (agent-chat--session-tools replay) nil nil #'equal))
                    ((agent-chat--open-tool-p tool)))
          (setf (plist-get row :text)
                (format "%s (turn interrupted)" (or (map-elt tool 'title) "Tool"))))))
    (setf (plist-get (agent-chat--child-entry child) :detail)
          (mapconcat
           (lambda (row)
             (let ((text (plist-get row :text)) (detail (plist-get row :detail)))
               (pcase (plist-get row :role)
                 ('user (concat "Task  " text))
                 ('reasoning (concat "Reasoning  " text))
                 ('tool (concat text (when (and detail (not (string-empty-p detail)))
                                       (concat "\n" detail))))
                 (_ text))))
           (agent-chat--state-history agent-chat--state) "\n\n"))))

(defun agent-chat--child-notification (session source update)
  "Route UPDATE from SOURCE only within SESSION's announced child tree."
  (let* ((kind (map-elt update 'sessionUpdate))
         (activity (gethash session agent-chat--activities))
         (children (and activity (agent-chat--activity-children activity)))
         (child (cdr (assoc source children))))
    (when (and (stringp source) (or child (equal source (agent-chat--session-id session)))
               (agent-chat--live-p session))
      (with-current-buffer (agent-chat--session-buffer session)
        (when (cond
               ((equal kind "subagent_update")
                (agent-chat--child-status session source update))
               ((equal kind "session_message")
                (when-let* ((target (cdr (assoc (map-elt update 'recipientSessionId) children)))
                            ((equal (agent-chat--child-parent target) source))
                            ((equal (map-elt update 'senderSessionId) source)))
                  (agent-chat--child-content
                   target `((sessionUpdate . "user_message_chunk")
                            (messageId . ,(map-elt update 'messageId))
                            (content (type . "text")
                                     (text . ,(mapconcat #'agent-chat--content-text
                                                         (map-elt update 'content) "\n")))))))
               ((and child (member kind '("agent_message_chunk" "agent_thought_chunk"
                                          "tool_call" "tool_call_update")))
                (agent-chat--child-content child update)))
          (unless (agent-chat--session-replaying session)
            (agent-chat--refresh-session session)))))))

(defun agent-chat--notification (session notification)
  "Reduce NOTIFICATION for SESSION; ignore other sessions' updates."
  (when (agent-chat--live-p session)
    (with-current-buffer (agent-chat--session-buffer session)
      (agent-chat-quota--notification (agent-chat--session-client session)
                                     (map-elt notification 'method)
                                     (map-elt notification 'params))))
  (when (equal (map-elt notification 'method) "session/update")
    (let* ((params (map-elt notification 'params))
           (id (map-elt params 'sessionId))
           (update (map-elt params 'update))
           (kind (map-elt update 'sessionUpdate))
           (emit (agent-chat--session-emit session)))
      (cond
       ((and (not (agent-chat--session-id session))
             (eq (agent-chat--session-phase session) 'connecting))
        (push notification (agent-chat--session-pending-updates session)))
       ((or (member kind '("subagent_update" "session_message"))
            (not (equal id (agent-chat--session-id session))))
        (agent-chat--child-notification session id update))
       (t
        (let ((archive (agent-chat--session-archive session)))
          (when (and archive
                     (or (not (agent-chat--session-replaying session))
                         (agent-chat-archive-replay archive))
                     (member kind '("user_message_chunk" "agent_message_chunk" "agent_thought_chunk"
                                    "tool_call" "tool_call_update" "plan")))
            (agent-chat--with-archive-warning session
              (agent-chat-archive-record archive "session/update" update))))
        (when (agent-chat--session-replaying session)
          (agent-chat--replay-update session update))
        (pcase kind
          ((or "agent_message_chunk" "agent_thought_chunk")
           (when (and emit (not (agent-chat--session-cancelling session)))
             (funcall emit (list :type (if (equal kind "agent_thought_chunk") 'reasoning 'delta)
                                 :message-id (map-elt update 'messageId)
                                 :text (agent-chat--content-text (map-elt update 'content))))))
          ((or "tool_call" "tool_call_update")
           (when (and (agent-chat--live-p session) (not (agent-chat--session-replaying session)))
             (agent-chat--tool-update session update)))
          ("available_commands_update"
           (setf (agent-chat--session-commands session) (map-elt update 'availableCommands)))
          ("current_mode_update"
           (setf (alist-get 'currentModeId (agent-chat--session-mode session))
                 (map-elt update 'currentModeId)))
          ((or "_codex/permission_resolved" "_codex/elicitation_resolved")
           (let* ((id (map-elt update 'requestId))
                  (request (cdr (assoc id (agent-chat--session-requests session))))
                  (question (equal kind "_codex/elicitation_resolved")))
             (when (and request (if question (agent-chat-selection-p request)
                                  (not (agent-chat-selection-p request))))
               (setf (agent-chat--session-requests session)
                     (assoc-delete-all id (agent-chat--session-requests session)))
               (agent-chat-request-forget session request)
               (unless question (agent-chat--permission-entry session request "cancelled")))))
          ("config_option_update"
           (setf (agent-chat--session-config-options session) (map-elt update 'configOptions)))
          ("session_info_update"
           (when-let* ((title (map-elt update 'title)))
             (setf (agent-chat--session-title session) title)))
          ("plan"
           (when emit
             (funcall emit
                      (list :type 'tool :id "acp-plan" :text "Plan" :status "in_progress"
                            :detail (mapconcat
                                     (lambda (entry) (format "%s · %s"
                                                             (map-elt entry 'status)
                                                             (map-elt entry 'content)))
                                     (append (map-elt update 'entries) nil) "\n"))))))
        (unless (or (agent-chat--session-replaying session)
                    (member kind '("agent_message_chunk" "agent_thought_chunk"
                                   "tool_call" "tool_call_update" "plan")))
          (agent-chat--refresh-session session)))))))

(defun agent-chat--permission-entry (session request &optional resolved)
  "Update the visible permission REQUEST in SESSION; RESOLVED is its result."
  (with-current-buffer (agent-chat--session-buffer session)
    (let* ((id (map-elt request 'id))
           (requested (map-nested-elt request '(params toolCall)))
           (tool (or (alist-get (map-elt requested 'toolCallId) (agent-chat--session-tools session)
                                nil nil #'equal)
                     requested))
           (entry (seq-find (lambda (item) (and (eq (plist-get item :role) 'permission)
                                              (equal (plist-get item :request-id) id)))
                            (agent-chat--state-history agent-chat--state))))
      (unless entry
        (setq entry (list :role 'permission :request-id id :text "" :detail nil
                          :options nil :resolved nil))
        (setf (agent-chat--state-history agent-chat--state)
              (append (agent-chat--state-history agent-chat--state) (list entry))))
      (setf (plist-get entry :text) (or (map-elt requested 'title) "Approval required")
            (plist-get entry :detail) (agent-chat--tool-detail tool)
            (plist-get entry :options) (append (map-nested-elt request '(params options)) nil)
            (plist-get entry :resolved) resolved)
      (agent-chat--publish))))

(defun agent-chat--add-request (session id request)
  "Append REQUEST with ID to SESSION's ordered list of pending decisions."
  (setf (agent-chat--session-requests session)
        (nconc (agent-chat--session-requests session) (list (cons id request))))
  (if (agent-chat-selection-p request)
      (progn
        (agent-chat-request-enqueue session request)
        (agent-chat--refresh-session session))
    (agent-chat--with-archive-warning session
      (agent-chat-archive-record (agent-chat--session-archive session)
                                 "permission requested" (map-elt request 'params)))
    (agent-chat--tool-update session (map-nested-elt request '(params toolCall)))
    (agent-chat--permission-entry session request)
    (unless (agent-chat--permission-maybe-bypass session request)
      (agent-chat-request-enqueue session request))))

(defun agent-chat--incoming-request (session request)
  "Handle an incoming REQUEST using SESSION's explicitly supported capabilities."
  (let* ((id (map-elt request 'id))
         (method (map-elt request 'method))
         (params (map-elt request 'params))
         (form (equal method "elicitation/create"))
         (client (agent-chat--session-client session)))
    (cl-flet ((reject (code message)
                (acp-send-response
                 :client client :response
                 `((:request-id . ,id) (:error . ,(acp-make-error :code code :message message))))))
      (cond
       ((not (or form (equal method "session/request_permission")))
        (reject -32601 "Client method not supported"))
       ((or (not (or (integerp id) (stringp id)))
            (not (and (listp params) (stringp (map-elt params 'sessionId))))
            (and form (or (map-contains-key params 'requestId)
                          (not (equal (map-elt params 'mode) "form")))))
        (reject -32602 "Expected a session-scoped request in a supported mode"))
       ((or (not (equal (map-elt params 'sessionId) (agent-chat--session-id session)))
            (not (agent-chat--session-busy session))
            (agent-chat--session-cancelling session))
        (acp-send-response
         :client client :response
         (if form `((:request-id . ,id) (:result (action . "cancel")))
           (acp-make-session-request-permission-response :request-id id :cancelled t))))
       ((assoc id (agent-chat--session-requests session)) nil)
       ((not form) (agent-chat--add-request session id request))
       (t (if-let* ((question (agent-chat-selection-from-form params)))
              (agent-chat--add-request session id question)
            (reject -32602 "Expected a choice form with supported fields")))))))

(defun agent-chat--response (id request answer)
  "Encode ANSWER to pending REQUEST with ID, cancelling for nil."
  (if (agent-chat-selection-p request)
      `((:request-id . ,id)
        (:result . ,(pcase answer
                      ('accept `((action . "accept")
                                 (content . ,(agent-chat-selection-content request))))
                      ('decline '((action . "decline")))
                      ('nil '((action . "cancel")))
                      (_ (user-error "Unknown question response")))))
    (when (and answer
               (not (seq-find (lambda (item) (equal answer (map-elt item 'optionId)))
                              (map-nested-elt request '(params options)))))
      (user-error "Unknown permission option"))
    (acp-make-session-request-permission-response
     :request-id id :option-id answer :cancelled (not answer))))

(defun agent-chat--respond (session id &optional answer)
  "Answer pending request ID in SESSION with ANSWER, or cancel it.
A text choice uses a local ID and starts a new turn only on submission."
  (when-let* ((entry (assoc id (agent-chat--session-requests session)))
              (request (cdr entry)))
    (let* ((local (eq id 'text-choice))
           (response (unless local (agent-chat--response id request answer)))
           (reply (when (and local (eq answer 'accept))
                    (alist-get 'reply (agent-chat-selection-content request)))))
      ;; Remove before delivery: an in-process agent can finish synchronously
      ;; from its response handler and must not answer this request twice.
      (setf (agent-chat--session-requests session)
            (delq entry (agent-chat--session-requests session)))
      (condition-case err
          (cond (response
                 (acp-send-response :client (agent-chat--session-client session) :response response))
                (reply
                 (with-current-buffer (agent-chat--session-buffer session)
                   (agent-chat--submit agent-chat--state agent-chat--adapter
                                       reply (agent-chat--session-cwd session)))))
        (error
         (if (and (agent-chat--live-p session)
                  (not (agent-chat--session-cancelling session))
                  (or local (agent-chat--session-busy session))
                  (not (assoc id (agent-chat--session-requests session))))
             (push entry (agent-chat--session-requests session))
           (agent-chat-request-forget session request))
         (signal (car err) (cdr err))))
      (agent-chat-request-forget session request)
      (when (agent-chat--live-p session)
        (if (agent-chat-selection-p request)
            (agent-chat--refresh-session session)
          (agent-chat--with-archive-warning session
            (agent-chat-archive-record (agent-chat--session-archive session) "permission decided"
                                       `((requestId . ,id) (optionId . ,(or answer "cancelled")))))
          (agent-chat--permission-entry session request (or answer "cancelled")))))))

(defun agent-chat--cancel-requests (session)
  "Cancel SESSION's pending requests even if the transport has gone away."
  (dolist (entry (copy-sequence (agent-chat--session-requests session)))
    (condition-case err
        (agent-chat--respond session (car entry))
      (error
       ;; Teardown cannot leave controls for an expired turn or prevent
       ;; cancellation of the other requests on this connection.
       (setf (agent-chat--session-requests session)
             (delq entry (agent-chat--session-requests session)))
       (agent-chat-request-forget session (cdr entry))
       (message "Could not cancel an Agent Chat request (%s)" (car err))))))

(defun agent-chat--offer-text-choice (session)
  "Offer explicit choices from SESSION's last completed assistant reply."
  (when-let* (((not (or agent-chat--queue (agent-chat--session-requests session)
                        (agent-chat--session-replaying session))))
              (last (car (last (agent-chat--state-history agent-chat--state))))
              ((eq (plist-get last :role) 'assistant))
              (question (agent-chat-selection-from-text (plist-get last :text))))
    (agent-chat--add-request session 'text-choice question)
    t))

(defun agent-chat--finish-turn (session event &optional disconnected codex-turn-id)
  "Finish SESSION's active turn with EVENT when its prompts have settled.
DISCONNECTED finishes immediately after transport exit.
CODEX-TURN-ID identifies the completed Codex turn for prompt suggestions."
  (when (and (agent-chat--live-p session) (agent-chat--session-busy session))
    (with-current-buffer (agent-chat--session-buffer session)
      (if-let* (((not disconnected))
                (steering (plist-get agent-chat--agy-steer-entry :steering)))
          ;; Join both session/prompt replies before releasing the next prompt.
          (if-let* ((finish (plist-get steering :finish)))
              (funcall finish event)
            (setf (plist-get steering :initial-end) event))
        (let ((emit (agent-chat--session-emit session))
              (normal (and (eq (plist-get event :type) 'done)
                           (equal (plist-get event :stop-reason) "end_turn")
                           (not (agent-chat--session-cancelling session)))))
          (when normal (agent-chat--remember-open-tools session))
          ;; Close the turn before cancelling requests.  In-process clients may
          ;; invoke completion again synchronously from their response handler.
          (setf (agent-chat--session-busy session) nil
                (agent-chat--session-cancelling session) nil
                (agent-chat--session-emit session) nil)
          (unless normal
            (agent-chat--queue-pause
             (or (plist-get event :text) (plist-get event :stop-reason)
                 "Turn stopped")))
          (agent-chat--cancel-requests session)
          (agent-chat--with-archive-warning session
            (agent-chat--record-image-origins session))
          (agent-chat--with-archive-warning session
            (agent-chat-archive-record (agent-chat--session-archive session) "turn ended"
                                       `((status . ,(symbol-name (plist-get event :type)))
                                         (reason . ,(or (plist-get event :stop-reason) "")))))
          (when emit (funcall emit event))
          (agent-chat--queue-changed)
          (when normal
            (agent-chat--queue-schedule)
            (unless (and emit (agent-chat--offer-text-choice session))
              (agent-chat-prompt-suggestions--schedule session codex-turn-id)))
          (agent-chat--archive-flush session))))))

(defun agent-chat--cancel-turn (session)
  "Cancel SESSION without allowing another turn until cancellation settles."
  (when (and (agent-chat--live-p session) (agent-chat--session-busy session)
             (not (agent-chat--session-cancelling session)))
    (setf (agent-chat--session-cancelling session) t)
    (agent-chat--cancel-requests session)
    (acp-send-notification
     :client (agent-chat--session-client session)
     :notification (acp-make-session-cancel-notification
                    :session-id (agent-chat--session-id session)))
    (agent-chat--refresh-session session)))

(defun agent-chat--send (session request emit)
  "Submit REQUEST through SESSION and deliver semantic events through EMIT."
  (agent-chat--require-ready session)
  (when (agent-chat--session-busy session)
    (user-error "Previous turn is still active; wait or reconnect"))
  (when-let* ((directory (plist-get request :directory)))
    (unless (equal (agent-chat--workspace-key directory)
                   (agent-chat--workspace-key (agent-chat--session-cwd session)))
      (user-error "Queued prompt belongs to a different workspace")))
  (agent-chat--check-images (plist-get request :prompt) session)
  (let* ((prompt (plist-get request :prompt))
         (control (or (plist-get request :control)
                      (and (stringp prompt)
                           (string-match-p (rx bos (* space) "/rename" (or space eos)) prompt)
                           (seq-some (lambda (cmd) (equal (map-elt cmd 'name) "rename"))
                                     (agent-chat--session-commands session)))))
         (archive (unless control (agent-chat--session-archive session)))
         (handoff (agent-chat-archive-undelivered-handoff archive))
         (blocks (agent-chat--prompt-content prompt)))
    (when handoff
      (agent-chat-archive-check-handoff handoff (agent-chat--session-cwd session)))
    (agent-chat--respond session 'text-choice)
    (agent-chat-prompt-suggestions--clear)
    (setf (agent-chat--session-busy session) t
          (agent-chat--session-tools session) nil
          (agent-chat--session-emit session) emit)
    (agent-chat--with-archive-warning session
      (agent-chat-archive-record archive "user prompt" (vconcat blocks)))
    (agent-chat--request
     session (acp-make-session-prompt-request
              :session-id (agent-chat--session-id session)
              :prompt (if handoff
                          (cons `((type . "text")
                                  (text . ,(format
                                            (concat "Continue this task using the workspace handoff manifest at %s. "
                                                    "Read its batches and parent manifests as needed. "
                                                    "dataFile and textFile point to preserved attachments and long text. "
                                                    "Earlier messages and tool results are historical context.\n\n")
                                            (json-encode-string handoff))))
                                blocks)
                        blocks))
     (lambda (response)
       (when (and handoff (equal (map-elt response 'stopReason) "end_turn"))
         (agent-chat--with-archive-warning session
           (agent-chat-archive-mark-delivered archive)))
       (agent-chat--finish-turn
        session (list :type 'done :stop-reason (map-elt response 'stopReason))
        nil
        (when (and agent-chat-prompt-suggestions (not control))
          (or (map-nested-elt response '(_meta turnId))
              (map-nested-elt response '(_meta codexTurnId))))))
     (lambda (err)
       (agent-chat--finish-turn
        session (list :type 'error :text (agent-chat--error-text err))))))
  (lambda () (agent-chat--cancel-turn session)))

(defun agent-chat--disconnect (session)
  "Release SESSION's callbacks, approvals, timers and owned ACP client."
  (when (and session (not (agent-chat--session-stopped session)))
    (agent-chat--permission-clear-bypass session)
    (when (agent-chat--live-p session)
      (with-current-buffer (agent-chat--session-buffer session)
        (agent-chat--drop-workspace-candidate)
        (agent-chat-prompt-suggestions--clear)
        (agent-chat--archive-flush session)
        (agent-chat-quota--stop)
        (when agent-chat--agy-steer-entry
          (agent-chat--restore-agy-steer))
        (agent-chat--queue-pause "Disconnected")
        (dolist (entry agent-chat--queue)
          (when-let* ((steering (plist-get entry :steering)))
            (setf (agent-chat--state-history agent-chat--state)
                  (delq (plist-get steering :message)
                        (agent-chat--state-history agent-chat--state)))
            (setf (plist-get entry :steering) nil)))
        (when (buffer-live-p agent-chat--queue-view)
          (with-current-buffer agent-chat--queue-view (agent-chat--queue-refresh)))))
    (setf (agent-chat--session-stopped session) t
          (agent-chat--session-phase session) 'disconnected)
    (when-let* ((activity (gethash session agent-chat--activities)))
      (remhash session agent-chat--activities)
      (when-let* ((watch (agent-chat--activity-watching activity)))
        (funcall (if (eq watch t) #'codex-acp-watch-background watch)
                 (agent-chat--session-client session) nil)))
    (agent-chat-request-forget session)
    (agent-chat--cancel-requests session)
    (when (and (agent-chat--session-busy session) (agent-chat--session-id session)
               (not (agent-chat--session-cancelling session)))
      (ignore-errors
        (acp-send-notification
         :client (agent-chat--session-client session)
         :notification (acp-make-session-cancel-notification
                        :session-id (agent-chat--session-id session)))))
    (mapc #'cancel-timer (agent-chat--session-timers session))
    (setf (agent-chat--session-timers session) nil
          (agent-chat--session-emit session) nil)
    (when (agent-chat--session-client session)
      (acp-shutdown :client (agent-chat--session-client session)))))

(defun agent-chat--config-label (session category)
  "Return SESSION's current value label for config CATEGORY."
  (when session
    (let* ((option (seq-find (lambda (item) (equal (map-elt item 'category) category))
                             (agent-chat--session-config-options session)))
           (value (map-elt option 'currentValue))
           (choices (agent-chat--option-values option))
           (choice (seq-find (lambda (item) (equal (map-elt item 'value) value)) choices)))
      (or (map-elt choice 'name) value))))

(defun agent-chat--model-label (session)
  "Return SESSION's current model label, preferring modern config options."
  (when session
    (or (agent-chat--config-label session "model")
        (map-elt (agent-chat--session-model session) 'currentModelId))))

(defun agent-chat--permission-mode-label (session &optional backend-only)
  "Return SESSION's effective permission label, or nil if unavailable.
With BACKEND-ONLY, show the agent's mode independently of frontend bypass."
  (when session
    (or (when (and (not backend-only) (agent-chat--permission-bypass-p session))
          "Bypass (session)")
        (agent-chat--config-label session "mode")
        (let* ((modes (agent-chat--session-mode session))
               (id (map-elt modes 'currentModeId))
               (mode (seq-find (lambda (item) (equal (map-elt item 'id) id))
                               (map-elt modes 'availableModes))))
          (or (map-elt mode 'name) id)))))

(defun agent-chat--spinner-running-p ()
  "Whether this conversation should animate its running indicator."
  (and (derived-mode-p 'agent-chat-prompt-mode)
       agent-chat--state
       (eq (agent-chat--state-status agent-chat--state) 'running)
       (or (null agent-chat--session)
           (and (not (agent-chat--session-stopped agent-chat--session))
                (eq (agent-chat--session-phase agent-chat--session) 'ready)
                (not (agent-chat--session-requests agent-chat--session))
                (not (agent-chat--session-cancelling agent-chat--session))))))

(defun agent-chat--stop-spinner ()
  "Stop this buffer's header animation and reset its frame."
  (when (timerp agent-chat--spinner-timer)
    (cancel-timer agent-chat--spinner-timer))
  (setq agent-chat--spinner-timer nil agent-chat--spinner-index 0))

(defun agent-chat--spinner-tick (buffer)
  "Advance BUFFER's header only, leaving transcript and draft untouched."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (agent-chat--spinner-running-p)
          (setq agent-chat--spinner-index
                (mod (1+ agent-chat--spinner-index) (length agent-chat--spinner-frames)))
        (agent-chat--stop-spinner))
      (force-mode-line-update t))))

(defun agent-chat--sync-spinner ()
  "Keep exactly one header timer while this conversation is running."
  (if (agent-chat--spinner-running-p)
      (unless (timerp agent-chat--spinner-timer)
        (setq agent-chat--spinner-timer
              (run-at-time 0.12 0.12 #'agent-chat--spinner-tick (current-buffer))))
    (agent-chat--stop-spinner)))

(defun agent-chat--background-label (session)
  "Describe SESSION's background work without changing foreground readiness."
  (let ((tasks (agent-chat--background-tasks session)))
    (cond
     ((eq tasks 'unknown)
      (propertize "  BG ?" 'face 'shadow 'help-echo "Background status unavailable"))
     ((and (vectorp tasks) (> (length tasks) 0))
      (propertize
       (format "  BG %d" (length tasks)) 'face 'font-lock-function-name-face
       'help-echo
       (mapconcat
        (lambda (task)
          (if (equal (map-elt task 'type) "subagent")
              (let* ((id (map-elt task 'sessionId))
                     (children (agent-chat--activity-children (agent-chat--activity-for session)))
                     (child (cdr (assoc id children))))
                (format "Subagent %s" (if child (agent-chat--child-title child) id)))
            (format "Terminal %s" (map-elt task 'command))))
        tasks "\n"))))))

(defun agent-chat--conversation-status (&optional text-only omit-queue)
  "Return this conversation's styled status.
With TEXT-ONLY, omit its icon.  OMIT-QUEUE keeps the top header focused on
execution; the draft header displays the pending queue."
  (cl-flet ((label (icon text &optional face)
              (let ((value (if text-only text (concat icon " " text))))
                (if face (propertize value 'face face) value))))
    (concat
     (let ((session agent-chat--session))
       (cond
        ((and session (agent-chat--session-requests session))
         (let* ((pending (agent-chat--session-requests session))
                (questions (cl-count-if #'agent-chat-selection-p pending :key #'cdr))
                (kind (cond ((zerop questions) "Approval")
                            ((= questions (length pending)) "Question")
                            (t "Request"))))
           (propertize
            (label "?" (format "%s %d" kind (length pending)) '(warning bold))
            'help-echo (if (zerop questions)
                           "Press C-c C-p to reopen the permission menu"
                         "Press C-c C-p to reopen pending requests"))))
        ((and session (agent-chat--session-cancelling session))
         (label "■" "Cancelling" '(warning bold)))
        ((and session (not (eq (agent-chat--session-phase session) 'ready)))
         (label "○" (symbol-name (agent-chat--session-phase session))))
        ((null agent-chat--state) (label "○" "Not connected" 'shadow))
        (t (pcase (agent-chat--state-status agent-chat--state)
             ('running (label (aref agent-chat--spinner-frames agent-chat--spinner-index)
                              "Running" '(font-lock-function-name-face bold)))
             ('cancelled (label "■" "Interrupted" '(warning bold)))
             ('failed (label "!" "Failed" 'agent-chat-error))
             (_ (label "○" "Ready" '(success bold)))))))
     (agent-chat--background-label agent-chat--session)
     (when (and (not omit-queue) agent-chat--queue)
       (propertize
        (format " · Queue %d%s" (length agent-chat--queue)
                (if agent-chat--queue-paused " paused" ""))
        'face 'agent-chat-queue-title)))))

(defun agent-chat--header-text (text)
  "Make dynamic TEXT safe for header-line percent expansion, keeping properties."
  (replace-regexp-in-string "%" (lambda (match) (concat match match)) text t t))

(defun agent-chat--directory-label ()
  "Return a short workspace label while retaining the remote host."
  (let* ((directory (directory-file-name default-directory))
         (name (file-name-nondirectory (file-local-name directory)))
         (host (file-remote-p directory 'host)))
    (concat (when (eq agent-chat--scope 'host) "General · ")
            (when host (concat host ":"))
            (if (string-empty-p name) "/" name))))

(defun agent-chat--header-line ()
  "Show execution context and status using cached session information."
  (let* ((session agent-chat--session)
         (model (agent-chat--model-label session))
         (permission-mode (agent-chat--permission-mode-label session))
         (effort (and session
                      (map-elt
                       (seq-find (lambda (option)
                                   (equal (map-elt option 'category) "thought_level"))
                                 (agent-chat--session-config-options session))
                       'currentValue)))
         (status (agent-chat--conversation-status nil t))
         (width (max 1 (window-body-width)))
         (status (if (< width 28)
                     (truncate-string-to-width
                      (concat (truncate-string-to-width status 1)
                              (agent-chat--background-label session))
                      (max 1 (- width 4)))
                   status))
         (left (string-join
                (delq nil
                      (list agent-chat--label
                            (when model
                              (concat model (when (and effort (not (string-empty-p effort)))
                                              (concat " / " effort))))
                            (when permission-mode
                              (propertize permission-mode
                                          'face (if (agent-chat--permission-bypass-p session)
                                                    '(warning bold)
                                                  '(font-lock-keyword-face bold))))
                            (agent-chat--directory-label))) " · "))
         (text (concat " " (truncate-string-to-width
                            left (max 1 (- width (string-width status) 4)) nil nil "…"))))
    (add-face-text-property 0 (length text) 'agent-chat-header t text)
    (list (agent-chat--header-text
           (propertize text 'help-echo (concat left "\n" default-directory)))
          (propertize " " 'display `(space :align-to (- right ,(+ 1 (string-width status)))))
          status " ")))

;;;; Native draft and paired message window

(defcustom agent-chat-prompt-height 6
  "Maximum native screen lines reserved for a growing prompt."
  :type 'integer :group 'agent-chat)

(defcustom agent-chat-prompt-min-height 2
  "Minimum native screen lines reserved for the prompt."
  :type 'integer :group 'agent-chat)

(defvar-local agent-chat--drawing nil)
(defvar-local agent-chat--history-buffer nil
  "The read-only message buffer owned by this conversation.")
(defvar-local agent-chat--owner nil
  "Conversation buffer owning this message buffer.")
(defvar-local agent-chat--history-start 1)
(defvar-local agent-chat--history-follow t)
(defvar-local agent-chat--history-render-key nil)
(defvar-local agent-chat--displayed-blocks nil
  "Source snapshots for the layout last applied to this reading buffer.")
(defvar-local agent-chat--history-face-remapping nil)
(defvar agent-chat--source-buffer nil
  "Read-only source snapshot opened from the history pane.")
(defvar-local agent-chat--queue-preview nil
  "Display-only queue preview before the native draft.")

;;;; Native prompt attachments

(defvar agent-chat--draft-image-link-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-chat--image-link-click)
    map)
  "Mouse actions for image links in a draft.")

(defvar agent-chat--image-link-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agent-chat--draft-image-link-map)
    (define-key map (kbd "RET") #'agent-chat-preview-image)
    (define-key map (kbd "<return>") #'agent-chat-preview-image)
    map))

(defun agent-chat--image-link-click (event)
  "Open the attachment clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when (get-text-property (point) 'agent-chat-image)
    (agent-chat-preview-image)))

(defun agent-chat--image-token (content &optional draft)
  "Make one editable attachment character for validated image CONTENT.
With DRAFT, display a text link and let the draft keymap handle Return.
Its text property owns the bytes, so native deletion, undo and queue editing
share the ordinary draft lifecycle without a separate attachment registry."
  (let* ((data (unless draft (acp-image-data content)))
         (mime (map-elt content 'mimeType))
         (label (format "[Image · %s]" (upcase (substring mime 6))))
         (thumbnail (when (and data (not (equal mime "image/png")) (display-images-p))
                      (create-image data (cdr (assoc mime acp-image-mime-types)) t
                                    :max-width 200 :max-height 64 :ascent 'center))))
    (propertize
     "\ufffc" 'agent-chat-image
     (list (cons 'type "image") (cons 'mimeType mime) (cons 'data (map-elt content 'data)))
     'display (if thumbnail (list thumbnail label) label)
     'face 'link
     'keymap (if draft agent-chat--draft-image-link-map agent-chat--image-link-map)
     'mouse-face 'highlight
     'pointer 'hand
     'help-echo (if draft "Click or C-c C-v to preview image"
                  "Click, RET or C-c C-v to preview image")
     'rear-nonsticky t)))

(defun agent-chat--display-png-attachments (text)
  "Use bounded cached PNGs in history TEXT, leaving attachment data intact."
  (let ((i 0)
        (graphic (and (window-live-p agent-chat--math-window)
                      (display-images-p (window-frame agent-chat--math-window)))))
    (while (setq i (text-property-not-all i (length text) 'agent-chat-image nil text))
      (let* ((content (get-text-property i 'agent-chat-image text))
             (encoded (map-elt content 'data)))
        (when (equal (map-elt content 'mimeType) "image/png")
          (let ((image (and graphic agent-chat--markdown-image-thumbnails
                            (agent-chat--png-thumbnail
                             (cons 'attachment encoded) '(200 . 64)
                             (lambda () (acp-image-data content)))))
                (label (copy-sequence "[Image · PNG]")))
            ;; Replace even an original-image spec retained by an old transcript.
            (put-text-property i (1+ i) 'display (if image (list image label) label) text))))
      (cl-incf i))))

(defun agent-chat--prompt-parts (prompt)
  "Return ordered plain strings, notes and validated images in PROMPT."
  (let ((pos 0) (limit (length prompt)) parts)
    (while (< pos limit)
      (let ((image (get-text-property pos 'agent-chat-image prompt))
            (note (get-text-property pos 'agent-chat-note prompt)))
        (cond
         ((or image note)
          (unless (and (= (aref prompt pos) #xfffc)
                       (if note (and (not image) (agent-chat-note-p note))
                         (acp-image-data image)))
            (user-error "Invalid prompt attachment"))
          (push (or note image) parts)
          (cl-incf pos))
         (t
          (let* ((end (min (next-single-property-change pos 'agent-chat-image prompt limit)
                           (next-single-property-change pos 'agent-chat-note prompt limit)))
                 (text (substring-no-properties prompt pos end)))
            (when (string-search "\ufffc" text)
              (user-error "Attachment lost its data, remove it and attach again"))
            (push text parts)
            (setq pos end))))))
    (nreverse parts)))

(defun agent-chat--prompt-content (prompt)
  "Expand PROMPT into ACP text and image blocks at delivery time."
  (mapcar (lambda (part)
            (cond ((stringp part) (list '(type . "text") (cons 'text part)))
                  ((agent-chat-note-p part)
                   (list '(type . "text") (cons 'text (agent-chat-note-text part))))
                  (t (copy-tree part))))
          (agent-chat--prompt-parts prompt)))

(defun agent-chat--prompt-copy (prompt &optional draft)
  "Copy PROMPT with only its text and owned attachments.
With DRAFT, render editable attachment links."
  (mapconcat (lambda (part)
               (cond ((stringp part) part)
                     ((agent-chat-note-p part) (agent-chat-note-token part draft))
                     (t (agent-chat--image-token part draft))))
             (agent-chat--prompt-parts prompt) ""))

(defun agent-chat--check-images (prompt session)
  "Validate PROMPT and require SESSION to support any image attachments."
  (let ((parts (agent-chat--prompt-parts prompt)))
    (when (and session (seq-some #'consp parts)
               (not (agent-chat--capability session 'image)))
      (user-error "This agent has not advertised image input support"))))

(defvar agent-chat--image-paste-count 1)
(defvar agent-chat--image-paste-after nil)

(defun agent-chat--insert-image (type data)
  "Handle native `yank-media' image TYPE and binary DATA in this draft."
  (unless (derived-mode-p 'agent-chat-prompt-mode)
    (user-error "Not in an Agent Chat draft"))
  (let* ((token (agent-chat--image-token
                 (acp-image-from-data (symbol-name type) data) t))
         (display (get-text-property 0 'display token)))
    (agent-chat--check-images token agent-chat--session)
    (atomic-change-group
      (cond ((use-region-p) (delete-region (region-beginning) (region-end)))
            ((and agent-chat--image-paste-after (not (eolp))) (forward-char)))
      ;; Distinct display objects keep adjoining attachments independently editable.
      (dotimes (_ agent-chat--image-paste-count)
        (insert (propertize token 'display (copy-sequence display)))))))

(defun agent-chat--refresh-draft-image-links ()
  "Refresh attachments already in the draft after a source reload."
  (save-restriction
    (widen)
    (with-silent-modifications
      (let ((position (point-min)))
        (while (setq position (text-property-not-all position (point-max)
                                                     'agent-chat-image nil))
          (when (eq (get-text-property position 'keymap) agent-chat--image-link-map)
            (let ((link (agent-chat--image-token
                         (get-text-property position 'agent-chat-image) t)))
              (dolist (property '(display keymap help-echo))
                (put-text-property position (1+ position) property
                                   (get-text-property 0 property link)))))
          (cl-incf position))))))

(defun agent-chat--enable-images ()
  "Register native clipboard image support in a composer."
  ;; Refresh already-created keymaps on source reload as well.
  (local-set-key (kbd "C-c C-y") #'agent-chat-paste-image)
  (local-set-key (kbd "C-c C-v") #'agent-chat-preview-attachment)
  (yank-media-handler (mapcar (lambda (item) (intern (car item))) acp-image-mime-types)
                      #'agent-chat--insert-image)
  (setq-local yank-media-preferred-types
              (mapcar (lambda (item) (intern (car item))) acp-image-mime-types)))

(defun agent-chat--clipboard-png ()
  "Read the local macOS clipboard as PNG bytes using `pngpaste'.
This is the converter used by Org and agent-shell for TIFF-only clipboards.
Run locally even for a remote workspace, without creating a file."
  (let ((program (executable-find "pngpaste")))
    (unless program
      (user-error "TIFF clipboard images require pngpaste to convert them to PNG"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let* ((default-directory temporary-file-directory)
             (coding-system-for-read 'binary)
             (coding-system-for-write 'binary)
             (status (call-process program nil '(t nil) nil "-")))
        (unless (eq status 0)
          (user-error "pngpaste could not read the clipboard image (%s)" status)))
      (buffer-string))))

(defmacro agent-chat--with-command-buffer (buffer &rest body)
  "Run BODY in BUFFER, honoring any explicit window selection it makes."
  (declare (indent 1) (debug t))
  (cl-with-gensyms (window shown)
    `(let ((,window (selected-window)) (,shown (window-buffer (selected-window))))
       (unwind-protect
           (with-current-buffer ,buffer ,@body)
         (unless (and (eq ,window (selected-window))
                      (eq ,shown (window-buffer (selected-window))))
           (set-buffer (window-buffer (selected-window))))))))

(defmacro agent-chat--with-conversation (&rest body)
  "Run BODY in the owning conversation, without selecting its window."
  (declare (indent 0) (debug t))
  `(agent-chat--with-command-buffer (agent-chat--require-conversation) ,@body))

(defun agent-chat--require-conversation (&optional allow-outside)
  "Resolve this command's conversation, rejecting stale menu contexts.
ALLOW-OUTSIDE also accepts ordinary buffers for global startup commands."
  (let* ((context (and (eq transient-current-command 'agent-chat-help)
                       (transient-scope 'agent-chat-help)))
         (owner (if context (car context) (agent-chat--conversation-buffer))))
    (when (and allow-outside (not context) (not owner)
               (not (derived-mode-p 'agent-chat-prompt-mode 'agent-chat-view-mode
                                    'agent-chat-queue-mode)))
      (setq owner (current-buffer)))
    (unless (and (buffer-live-p owner)
                 (or allow-outside (with-current-buffer owner (derived-mode-p 'agent-chat-prompt-mode))))
      (user-error "Not in a live Agent Chat conversation"))
    (when (and context
               (not (eq (cdr context) (buffer-local-value 'agent-chat--session owner))))
      (user-error "This conversation has reconnected; reopen the menu"))
    owner))

(defun agent-chat--native-image-target-p (types)
  "Return non-nil when clipboard TYPES include a supported native image."
  (seq-some (lambda (item) (seq-contains-p types (intern (car item))))
            acp-image-mime-types))

(defun agent-chat--tiff-target-p (types)
  "Whether clipboard TYPES offer the macOS TIFF fallback."
  (and (eq system-type 'darwin) (seq-contains-p types 'image/tiff)))

(defun agent-chat--draft-image-targets ()
  "Return clipboard targets if the writable draft can paste an image."
  (when (and (derived-mode-p 'agent-chat-prompt-mode) (not buffer-read-only) (display-graphic-p))
    (let ((types (gui-get-selection 'CLIPBOARD 'TARGETS)))
      (when (or (agent-chat--native-image-target-p types) (agent-chat--tiff-target-p types))
        types))))

(defun agent-chat--paste-clipboard-image (types)
  "Paste an image in the current draft using clipboard TYPES."
  (if (and (agent-chat--tiff-target-p types) (not (agent-chat--native-image-target-p types)))
      (agent-chat--insert-image 'image/png (agent-chat--clipboard-png))
    (yank-media)))

(defun agent-chat-paste-image ()
  "Paste a clipboard image into this draft without sending it.
Use native `yank-media', or `pngpaste' for a macOS TIFF-only clipboard.
Neither path creates a temporary file."
  (interactive)
  (agent-chat--require-conversation)
  (agent-chat-focus-prompt)
  (unless (display-graphic-p) (user-error "Clipboard images require a graphical frame"))
  (agent-chat--paste-clipboard-image (gui-get-selection 'CLIPBOARD 'TARGETS)))

(defun agent-chat--yank-a (yank &optional arg)
  "Paste a clipboard image on an unprefixed YANK in the draft."
  (if-let* (((or (null arg) (eq arg 1)))
            (types (agent-chat--draft-image-targets)))
      (progn
        (agent-chat--paste-clipboard-image types)
        ;; Yank-pop must not reuse the mark and undo function of a text yank.
        (setq this-command 'agent-chat-paste-image))
    (funcall yank arg)))

(defun agent-chat--evil-paste (after paste count register args)
  "Handle an image for Evil PASTE, retaining COUNT and AFTER placement."
  (if-let* (((and (null register) (not (car args))
                  (not (memq real-this-command '(evil-paste-pop evil-paste-pop-next)))
                  (> (prefix-numeric-value count) 0)))
            (types (agent-chat--draft-image-targets))
            ((not (and (evil-visual-state-p) (eq (evil-visual-type) 'block)))))
      (let ((agent-chat--image-paste-count (prefix-numeric-value count))
            (agent-chat--image-paste-after after)
            (cursor-after evil--cursor-after))
        (setq evil--cursor-after nil)
        (agent-chat--paste-clipboard-image types)
        (setq evil-last-paste nil)
        (when (evil-visual-state-p) (evil-normal-state))
        (when (and (evil-normal-state-p) evil-move-cursor-back (not cursor-after))
          (backward-char)))
    (apply paste count register args)))

(defun agent-chat--evil-paste-after-a (paste count &optional register &rest args)
  "Handle clipboard images when Evil pastes after point."
  (agent-chat--evil-paste t paste count register args))

(defun agent-chat--evil-paste-before-a (paste count &optional register &rest args)
  "Handle clipboard images when Evil pastes before point."
  (agent-chat--evil-paste nil paste count register args))

(advice-add 'yank :around #'agent-chat--yank-a)
(with-eval-after-load 'evil
  (advice-add 'evil-paste-after :around #'agent-chat--evil-paste-after-a)
  (advice-add 'evil-paste-before :around #'agent-chat--evil-paste-before-a))

(defun agent-chat--attachment-position ()
  "Prefer an attachment under point over one just before point."
  (if (or (bobp) (cl-some (lambda (key) (get-text-property (point) key))
                          '(agent-chat-note agent-chat-image
                            agent-chat-preview-data agent-chat-file-image)))
      (point)
    (1- (point))))

(defun agent-chat-preview-attachment ()
  "Preview the note, image or diagram at or just before point."
  (interactive)
  (let ((position (agent-chat--attachment-position)))
    (if (get-text-property position 'agent-chat-note)
        (agent-chat-preview-note position)
      (agent-chat-preview-image))))

(defun agent-chat-preview-image ()
  "Open the attachment, diagram or referenced image at point.
Use C-+ or C-= to enlarge and C-- to shrink."
  (interactive)
  (let* ((position (agent-chat--attachment-position))
         (diagram (get-text-property position 'agent-chat-preview-data))
         (image (get-text-property position 'agent-chat-image))
         (reference (get-text-property position 'agent-chat-file-image)))
    (cond (reference (agent-chat--open-file-image reference))
          ((or diagram image)
           (agent-chat--show-image-data (or diagram (acp-image-data image))))
          (t (user-error "No image at point")))))

(defun agent-chat--open-file-image (reference)
  "Resolve REFERENCE and open the current image after explicit activation."
  (let* ((destination (agent-chat--image-destination reference t))
         (file (plist-get destination :file))
         (type (and file (not (plist-get destination :line))
                    (agent-chat--raster-file-type file))))
    (if (not type)
        (agent-chat--visit-link destination)
      (unless (display-images-p) (user-error "This display cannot preview images"))
      (agent-chat--show-image-data
       (image-property (agent-chat--read-raster-file file type) :data)))))

(defun agent-chat--show-image-data (data)
  "Open image DATA in a native zoomable buffer without writing it to disk."
  (unless (display-images-p) (user-error "This display cannot preview images"))
  (let ((buffer (generate-new-buffer "*Agent image*")) ready)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (set-buffer-multibyte nil)
            (insert data)
            (image-mode)
            (goto-char (point-min))
            ;; Keep zoom aliases local to this preview, including Evil.
            (use-local-map (copy-keymap (current-local-map)))
            (local-set-key (kbd "C-+") #'image-increase-size)
            (local-set-key (kbd "C-=") #'image-increase-size)
            (local-set-key (kbd "C--") #'image-decrease-size)
            (setq buffer-read-only t)
            (set-buffer-modified-p nil))
          (setq ready t)
          (pop-to-buffer buffer))
      (unless ready (kill-buffer buffer)))))

(defvar agent-chat-prompt-mode-map (make-sparse-keymap)
  "Conversation actions; native editing and movement remain inherited.")

(defvar agent-chat-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'agent-chat--history-activate)
    (define-key map (kbd "?") #'agent-chat-help)
    (define-key map (kbd "C-c ?") #'agent-chat-help)
    (define-key map (kbd "C-c C-c") #'agent-chat-interrupt)
    (define-key map (kbd "C-c C-p") #'agent-chat-requests)
    (define-key map (kbd "C-c C-v") #'agent-chat-preview-attachment)
    map))

(defvar agent-chat--reading-control-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'agent-chat--reading-click)
    map)
  "Controls on real message text; ordinary selection stays native.")

(defun agent-chat--install-history-bindings ()
  "Bind block navigation and folding in the reading pane, including Evil."
  (agent-chat--install-conversation-bindings agent-chat-view-mode-map)
  (define-key agent-chat-view-mode-map (kbd "?") #'agent-chat-help)
  (define-key agent-chat-view-mode-map (kbd "C-n") #'agent-chat-history-next-block)
  (define-key agent-chat-view-mode-map (kbd "C-p") #'agent-chat-history-previous-block)
  (define-key agent-chat-view-mode-map "i" #'agent-chat-edit-note)
  (define-key agent-chat-view-mode-map (kbd "C-c C-e") #'agent-chat-edit-note)
  (define-key agent-chat-view-mode-map (kbd "TAB") #'agent-chat-history-toggle-fold)
  (define-key agent-chat-view-mode-map (kbd "<tab>") #'agent-chat-history-toggle-fold)
  (when (bound-and-true-p evil-local-mode)
    (evil-define-key* '(normal motion) agent-chat-view-mode-map
      "i" #'agent-chat-edit-note)
    (evil-define-key* '(normal motion visual emacs) agent-chat-view-mode-map
      (kbd "?") #'agent-chat-help
      (kbd "C-c C-e") #'agent-chat-edit-note
      (kbd "C-n") #'agent-chat-history-next-block
      (kbd "C-p") #'agent-chat-history-previous-block
      (kbd "TAB") #'agent-chat-history-toggle-fold
      (kbd "<tab>") #'agent-chat-history-toggle-fold)
    (evil-normalize-keymaps)))

(defun agent-chat--install-conversation-bindings (map)
  "Install shared conversation commands in MAP."
  (dolist (binding '(("C-c C-c" . agent-chat-interrupt)
                     ("C-c C-k" . agent-chat-stop-task)
                     ("C-c C-y" . agent-chat-paste-image)
                     ("C-c C-v" . agent-chat-preview-attachment)
                     ("C-c ?" . agent-chat-help)
                     ("C-c RET" . agent-chat-set-option)
                     ("C-c <return>" . agent-chat-set-option)
                     ("C-c C-p" . agent-chat-requests)
                     ("C-c C-n" . agent-chat-new)
                     ("C-c C-f" . agent-chat-fork)
                     ("C-c C-r" . agent-chat-rename-session)
                     ("C-c C-j" . agent-chat-submit)
                     ("C-c C-q" . agent-chat-queue)
                     ("C-c C-s" . agent-chat-queue-steer-next)
                     ("C-c C-w" . agent-chat-change-workspace)))
    (define-key map (kbd (car binding)) (cdr binding))))

(defun agent-chat--install-editing-bindings ()
  "Install application actions without replacing native movement commands."
  (agent-chat--install-conversation-bindings agent-chat-prompt-mode-map)
  (define-key agent-chat-prompt-mode-map (kbd "TAB") #'completion-at-point)
  (when (bound-and-true-p evil-local-mode)
    (evil-define-key* '(insert replace visual emacs) agent-chat-prompt-mode-map
      (kbd "C-g") #'evil-force-normal-state)
    (evil-define-key* 'normal agent-chat-prompt-mode-map
      (kbd "?") #'agent-chat-help
      (kbd "RET") #'agent-chat-submit
      (kbd "<return>") #'agent-chat-submit)))

(defun agent-chat--install-prompt-completion ()
  "Give recognized prompt commands priority over general completions."
  ;; A snippet provider enabled later can match even a bare dollar sign.
  ;; Re-register to update the depth in prompts open during a reload.
  (remove-hook 'completion-at-point-functions #'agent-chat--complete-command t)
  (add-hook 'completion-at-point-functions #'agent-chat--complete-command -50 t)
  (add-hook 'post-self-insert-hook #'agent-chat--trigger-completion nil t))

(define-derived-mode agent-chat-prompt-mode text-mode "Agent/Prompt"
  "Edit this conversation's draft in its native lower window."
  (buffer-enable-undo)
  (agent-chat--enable-images)
  (agent-chat--enable-embark)
  (agent-chat--install-copy-filter)
  (setq-local revert-buffer-function #'agent-chat-revert-buffer
              truncate-lines nil
              left-margin-width 0
              scroll-margin 0
              scroll-conservatively 101
              header-line-format '(:eval (agent-chat--prompt-header)))
  (when (bound-and-true-p evil-mode) (evil-local-mode 1))
  (agent-chat--install-editing-bindings)
  (add-hook 'after-change-functions #'agent-chat-prompt-suggestions--draft-changed nil t)
  (add-hook 'post-command-hook #'agent-chat--redraw nil t)
  (agent-chat--install-prompt-completion)
  (add-hook 'window-size-change-functions #'agent-chat--window-change nil t)
  ;; After a draft is replaced, its buffer-local hooks cannot release the pair.
  (add-hook 'window-buffer-change-functions #'agent-chat-view-maintain-frame)
  (add-hook 'window-buffer-change-functions #'agent-chat--window-change nil t)
  (add-hook 'kill-buffer-query-functions #'agent-chat--queue-confirm-close nil t)
  (add-hook 'change-major-mode-hook #'agent-chat--stop-spinner nil t)
  (add-hook 'kill-buffer-hook #'agent-chat--cleanup nil t))

(define-derived-mode agent-chat-view-mode special-mode "Agent/View"
  "Read live messages with native movement, selection and scrolling."
  (setq-local truncate-lines nil
              truncate-partial-width-windows nil
              word-wrap t
              revert-buffer-function #'agent-chat-revert-buffer
              mode-line-format nil
              left-margin-width 0
              scroll-margin 0
              scroll-conservatively 101
              buffer-undo-list t
              font-lock-defaults
              '(nil nil nil nil nil
                (font-lock-fontify-region-function . agent-chat--history-fontify)
                (font-lock-unfontify-region-function . ignore))
              font-lock-fontify-region-function #'agent-chat--history-fontify
              font-lock-unfontify-region-function #'ignore
              header-line-format
              '(:eval (when (buffer-live-p agent-chat--owner)
                        (with-current-buffer agent-chat--owner
                          (agent-chat--header-line)))))
  (agent-chat--install-copy-filter)
  (agent-chat--enable-embark)
  (add-hook 'evil-local-mode-hook #'agent-chat--install-history-bindings nil t)
  (when (bound-and-true-p evil-mode)
    (evil-local-mode 1)
    (evil-define-key* '(visual emacs) agent-chat-view-mode-map
      (kbd "C-g") #'evil-force-normal-state)
    (evil-define-key* '(normal motion) agent-chat-view-mode-map
      (kbd "RET") #'agent-chat--history-activate
      (kbd "<return>") #'agent-chat--history-activate
      (kbd "?") #'agent-chat-help)
    (evil-normal-state))
  (agent-chat--install-history-bindings)
  (add-hook 'post-command-hook #'agent-chat--history-post-command nil t)
  (add-hook 'window-scroll-functions #'agent-chat--history-scroll nil t)
  (add-hook 'window-size-change-functions #'agent-chat--window-change nil t)
  (add-hook 'kill-buffer-query-functions #'agent-chat--history-close-owner nil t))

(defun agent-chat--history-fontify (beg end _loudly)
  "Keep the renderer's faces between BEG and END through native JIT passes."
  `(jit-lock-bounds ,beg . ,end))

(defun agent-chat-owner (&optional buffer)
  "Return the live conversation owning BUFFER, or nil if it has none.
BUFFER defaults to the current buffer.  Draft, message and queue buffers
share the same owner, regardless of visibility or display rules.  A dead
buffer or a view whose owner has been killed has no owner."
  (let ((buffer (if buffer (get-buffer buffer) (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((owner (cond ((derived-mode-p 'agent-chat-prompt-mode) (current-buffer))
                           ((derived-mode-p 'agent-chat-view-mode) agent-chat--owner)
                           ((derived-mode-p 'agent-chat-queue-mode)
                            agent-chat--queue-owner))))
          (and (buffer-live-p owner)
               (with-current-buffer owner (derived-mode-p 'agent-chat-prompt-mode)) owner))))))

(defalias 'agent-chat--conversation-buffer #'agent-chat-owner)

(defun agent-chat--message-buffer ()
  "Return or create this conversation's private message buffer."
  (unless (buffer-live-p agent-chat--history-buffer)
    (let ((owner (current-buffer)) (directory default-directory)
          (faces (copy-tree face-remapping-alist)))
      (setq agent-chat--history-buffer
            (generate-new-buffer (format " *Agent Chat messages: %s*" (buffer-name))))
      (with-current-buffer agent-chat--history-buffer
        (agent-chat-view-mode)
        (setq agent-chat--owner owner default-directory directory
              face-remapping-alist faces))))
  agent-chat--history-buffer)

(defvar agent-chat--queue-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1]
                (lambda (event)
                  (interactive "e")
                  (agent-chat--with-command-buffer (window-buffer (posn-window (event-start event)))
                    (agent-chat-queue))))
    map))

(defun agent-chat--prompt-header ()
  "Show the draft's destination, queue, suggestion and remaining quota."
  (let* ((width (max 1 (window-body-width)))
         (title (agent-chat--session-title-label
                 (and agent-chat--session (agent-chat--session-title agent-chat--session))))
         (queue (when agent-chat--queue
                  (format "Queue %d%s" (length agent-chat--queue)
                          (if agent-chat--queue-paused " paused" ""))))
         (quota (agent-chat-quota--label))
         (quota (if (and quota (> (string-width quota) (/ width 2)))
                    (agent-chat-quota--label t) quota))
         (quota (when quota (truncate-string-to-width quota (max 1 (- width 3)) nil nil "…")))
         (available (max 0 (- width (if quota (+ 3 (string-width quota)) 2))))
         (queue (when queue (truncate-string-to-width queue available nil nil "…")))
         (suggestion (agent-chat-prompt-suggestions--current))
         (preview (when (and suggestion (>= available 24))
                    (truncate-string-to-width (concat " · Suggestion: " suggestion)
                                              (max 18 (/ (* 2 available) 3)) nil nil "…")))
         (title-width (max 0 (- available (if queue (+ 3 (string-width queue)) 0)
                                (string-width (or preview "")))))
         (short (truncate-string-to-width title title-width nil nil "…"))
         (left (concat " " (when (> title-width 0)
                             (propertize short 'face 'agent-chat-header 'help-echo title))
                       (when queue
                         (concat (when (> title-width 0) " · ")
                                 (propertize queue 'face 'agent-chat-queue-title
                                             'local-map agent-chat--queue-header-map
                                             'mouse-face 'highlight
                                             'help-echo (format "%s · Click or ? Q to manage"
                                                                (or agent-chat--queue-paused
                                                                    "Auto-send")))))
                       (when preview
                         (propertize preview 'face 'shadow
                                     'help-echo (concat suggestion "\nC-c ? y to insert"))))))
    (if (not quota) (agent-chat--header-text left)
      (list (agent-chat--header-text left)
            (propertize " " 'display `(space :align-to (- right ,(1+ (string-width quota)))))
            (agent-chat--header-text quota) " "))))

(defun agent-chat--window-columns (window)
  "Return safe native text columns in WINDOW, including buffer font scaling."
  (max 1 (1- (floor (window-max-chars-per-line window)))))

(defvar agent-chat--measurement-fonts nil
  "Last frame and resolved face fonts used by Ebox's shared width cache.")

(defun agent-chat--measurement-font-key (window)
  "Invalidate stale Ebox metrics for WINDOW and return the current font key.
Ebox keys widths by face names and buffer remapping, but named faces can
change fonts without changing either key.  Clear once on a font or frame
change; streamed updates with unchanged fonts retain their measurement cache."
  (let* ((frame (window-frame window))
         (fonts (cons frame
                      (mapcar (lambda (face) (face-font face frame))
                              '(default shadow bold italic link agent-chat-code
                                agent-chat-user agent-chat-muted agent-chat-error)))))
    (unless (equal fonts agent-chat--measurement-fonts)
      (ebox-clear-cache)
      (setq agent-chat--measurement-fonts fonts))
    fonts))

(defun agent-chat--history-key (window)
  "Return the geometry and styling that determine history layout in WINDOW."
  (list (max 20 (ebox-viewport-window-width window))
        (max 2 (- (agent-chat--window-columns window) 2))
        (copy-tree face-remapping-alist)
        (copy-sequence agent-chat-prompt-time-format)
        agent-chat-process-groups-expand-by-default
        agent-chat-render-math
        (and agent-chat-render-math (agent-chat--math-settings))
        agent-chat--math-generation
        agent-chat-render-mermaid
        (and agent-chat--markdown-image-thumbnails
             (display-images-p (window-frame window))
             (window-body-height window t))
        default-directory
        (face-foreground 'default (window-frame window) t)
        (agent-chat--measurement-font-key window)
        ;; Invalidate earlier cache formats when reloading the frontend.
        'native-blocks))

(defun agent-chat--native-history-lines (rendered)
  "Remove Ebox's trailing pixel fill from RENDERED before native display.
Each line already contains its text and spacing.  Retaining the renderer's
viewport filler lets Emacs wrap it again after a font or window size change."
  (mapcar
   (lambda (line)
     (let ((end (length line)))
       (while (and (> end 0) (= (aref line (1- end)) ?\s)
                   (eq (car-safe (get-text-property (1- end) 'display line)) 'space)
                   (not (get-text-property (1- end) 'ebox-node line)))
         (setq end (1- end)))
       (setq line (substring line 0 end))
       ;; Retain native faces, links and glyph fitting, but no mounted UI state.
       (remove-text-properties
        0 end '(keymap nil local-map nil field nil read-only nil cursor nil ebox-node nil) line)
       line))
   (split-string rendered "\n" nil)))

;; Ebox 3.0 supplies the buffer-aware measurement on Emacs 30 and uses
;; native `string-pixel-width' on 31+.  Keep its private API in one place.
(defalias 'agent-chat--string-pixel-width #'ebox--buffer-string-pixel-width)

(defun agent-chat--prompt-row-end (line start prefix width buffer)
  "Fit LINE from START with PREFIX into WIDTH pixels using BUFFER's fonts.
Measure actual display strings, including tabs and image attachments."
  (let* ((low start)
         (high (min (length line) (+ start width)))
         (mid high))
    (while (< low high)
      (if (<= (agent-chat--string-pixel-width
               (concat prefix (substring line start mid)) buffer)
              width)
          (setq low mid)
        (setq high (1- mid)))
      (setq mid (/ (+ low high 1) 2)))
    (if (= low (length line)) low
      (let ((space (cl-position ?\s line :from-end t :start start :end low)))
        (if (and space (> space (+ start 1))
                 (not (string-blank-p (substring line start space))))
            (1+ space)
          (max (1+ start) low))))))

(defun agent-chat--wrap-prompt (text width suffix buffer)
  "Wrap TEXT within WIDTH pixels in BUFFER, adding SUFFIX to its first row.
Only inserted line breaks and the time column are copy decorations."
  (let ((hard (propertize "\n" 'face 'agent-chat-user))
        (soft (propertize "\n" 'face 'agent-chat-user 'agent-chat-copy-decoration t))
        rows)
    (dolist (line (split-string text "\n" nil))
      (when rows (push hard rows))
      (let ((start 0))
        (while (< start (length line))
          (let* ((prefix (get-text-property start (if (zerop start) 'line-prefix 'wrap-prefix) line))
                 (end (agent-chat--prompt-row-end line start prefix width buffer))
                 (row (substring line start end)))
            (when (> start 0)
              (push soft rows)
              (put-text-property 0 (length row) 'line-prefix prefix row))
            (push row rows)
            (when suffix (push suffix rows) (setq suffix nil))
            (setq start end)))))
    (apply #'concat (nreverse rows))))

(defun agent-chat--timed-prompt (text time window)
  "Reserve a right column for TIME throughout prompt TEXT in WINDOW."
  (let* ((unit (window-font-width window))
         (buffer (window-buffer window))
         (width (window-body-width window t)))
    (or (cl-loop for format in (ensure-list agent-chat-prompt-time-format)
                 for stamp = (propertize (format-time-string format time)
                                         'face '((:weight normal) shadow agent-chat-user)
                                         'agent-chat-copy-decoration t)
                 unless (or (string-blank-p stamp) (string-match-p "[\t\r\n]" stamp))
                 thereis
                 (let* ((offset (+ unit (agent-chat--string-pixel-width stamp buffer)))
                        (body (- width offset (* 2 unit))))
                   ;; Two columns for the prompt prefix and 24 for its text.
                   (when (>= body (* 26 unit))
                     (agent-chat--wrap-prompt
                      text body
                      (concat (propertize " " 'face 'agent-chat-user
                                          'agent-chat-copy-decoration t
                                          'display `(space :align-to (- right (,offset))))
                              stamp)
                      buffer))))
        text)))

(defun agent-chat--format-history-block (entries index group)
  "Format ENTRIES starting at INDEX, grouping activity when GROUP is set."
  (let* ((agent-chat--preview-block-index index)
         (formatted (if group (agent-chat--format-process-group entries index)
                      (agent-chat--format-entry (car entries) index nil)))
         (text (string-trim-right formatted "\n[ \t\r\n]*"))
         (end (length text))
         (newline (if (< end (length formatted)) (substring formatted end (1+ end))
                    (copy-sequence "\n"))))
    (agent-chat--display-png-attachments text)
    (when (> end 0)
      (put-text-property 0 1 'agent-chat-block-start index text)
      (dolist (property '(agent-chat-copy-decoration agent-chat-fold-entry line-height))
        (when-let* ((value (get-text-property (1- end) property text)))
          (put-text-property 0 1 property value newline)))
      (let ((face (get-text-property (1- end) 'face text)))
        (when (memq 'agent-chat-user (ensure-list face))
          (put-text-property 0 1 'face 'agent-chat-user newline))))
    (unless group
      (when-let* ((agent-chat-prompt-time-format)
                  ((eq (plist-get (car entries) :role) 'user))
                  (time (plist-get (car entries) :sent-at))
                  ((window-live-p agent-chat--math-window)))
        (setq text (agent-chat--timed-prompt text time agent-chat--math-window)))
      (put-text-property 0 (length text) 'agent-chat-source-entry index text)
      (put-text-property 0 1 'agent-chat-source-entry index newline))
    (concat text newline)))

(defun agent-chat--archived-message-text (content cwd)
  "Display recorded CONTENT in CWD, linking to saved attachments on disk."
  (if-let* ((file (map-elt content 'dataFile))
            (type (map-elt content 'type))
            ((member type '("image" "audio"))))
      (progn
        (agent-chat-archive--check-path file cwd)
        (propertize (if (equal type "image") "[Archived image]" "[Archived audio]")
                    'face 'link 'agent-chat-link file))
    (agent-chat--content-text content t)))

(defun agent-chat--handoff-batch-history (batch cwd)
  "Convert BATCH from CWD to read-only history entries."
  (let ((agent-chat--state (agent-chat--state-create))
        (replay (agent-chat--session-create :buffer (current-buffer)))
        sent-user)
    (dolist (event (agent-chat-archive-read-batch batch cwd))
      (let ((payload (alist-get 'payload event)))
        (pcase (alist-get 'kind event)
          ("coverage"
           (when (member payload '("History before resume is unavailable"
                                   "Reopened; intervening history may be unavailable"
                                   "Recording paused" "Recording enabled"))
             (agent-chat--append agent-chat--state 'notice payload)))
          ((or "user prompt" "steered prompt")
           (setq sent-user t)
           (let ((content (agent-chat-archive-display-payload payload cwd)))
             (setf (agent-chat--state-history agent-chat--state)
                   (append (agent-chat--state-history agent-chat--state)
                           (list (list :role 'user
                                       :sent-at (agent-chat--archived-prompt-time event)
                                       :text (if (stringp content) content
                                               (mapconcat (lambda (block)
                                                            (agent-chat--archived-message-text block cwd))
                                                          content ""))))))))
          ("session/update"
           (let ((kind (alist-get 'sessionUpdate payload)))
             (unless (and sent-user (equal kind "user_message_chunk"))
               (let* ((tool (member kind '("tool_call" "tool_call_update")))
                      (update (agent-chat-archive-display-payload payload cwd tool)))
                 (if (and (equal kind "user_message_chunk")
                          (map-nested-elt update '(content dataFile)))
                     (setf (agent-chat--state-history agent-chat--state)
                           (append (agent-chat--state-history agent-chat--state)
                                   (list (list :role 'user :sent-at (agent-chat--update-prompt-time update)
                                               :text
                                               (agent-chat--archived-message-text
                                                (map-elt update 'content) cwd)))))
                   (agent-chat--replay-update replay update))))))
          ("turn ended"
           (setq sent-user nil)
           (setf (agent-chat--session-tools replay) nil)))))
    (agent-chat--state-history agent-chat--state)))

(defun agent-chat--visible-history ()
  "Return the inherited handoff followed by this conversation's own entries."
  (let* ((session agent-chat--session)
         (archive (and session (agent-chat--session-archive session)))
         (manifest (and archive (agent-chat-archive-parent archive))))
    (if (not manifest)
        ;; Keep an already displayed handoff across a live workspace move.
        ;; The receiving archive never acquires a foreign parent reference.
        (append (and archive (eq archive (car agent-chat--handoff-view))
                     (cdr agent-chat--handoff-view))
                (and agent-chat--state (agent-chat--state-history agent-chat--state)))
      (let* ((cwd (agent-chat--session-cwd session)) (key (cons manifest cwd)))
        (unless (equal key (car agent-chat--handoff-view))
          (setq agent-chat--handoff-view
                (cons key
                      (condition-case err
                          (let ((entries
                                 (mapcan (lambda (batch) (agent-chat--handoff-batch-history batch cwd))
                                         (agent-chat-archive-handoff-batches manifest cwd))))
                            (cons (list :role 'notice :text
                                        (if entries "Inherited handoff history"
                                          "No messages were recorded for this handoff"))
                                  (nconc entries (list '(:role notice :text "Current conversation")))))
                        ((file-error json-error wrong-type-argument)
                         (list (list :role 'notice :text
                                     (format "Inherited history unavailable: %s"
                                             (error-message-string err)))))))))
        (append (cdr agent-chat--handoff-view)
                (and agent-chat--state (agent-chat--state-history agent-chat--state)))))))

(defvar-local agent-chat--visible-text-choice nil
  "Text question currently displayed in this conversation's reply menu.")

(defun agent-chat--history-for-display ()
  "Omit a visible reply menu's choices without changing the source history."
  (let* ((entries (agent-chat--visible-history))
         (choice agent-chat--visible-text-choice)
         (reply (and choice (car (last entries)))))
    (if (and reply (eq (plist-get reply :text) (agent-chat-selection-source choice)))
        (let ((copy (copy-sequence reply)))
          (setf (plist-get copy :text) (agent-chat-selection-context choice))
          (nconc (butlast entries) (list copy)))
      entries)))

(defun agent-chat--history-layout (window)
  "Return WINDOW's layout key and vector of blocks, reusing unchanged blocks.
An ACP delta changes only its message or process group.  Completed messages
retain their parsed markup, native code faces and table layout."
  (let* ((key (agent-chat--history-key window))
         (width (car key)) (columns (cadr key)))
    (unless (equal key (car agent-chat--render-cache))
      (let* ((ebox-viewport-width width)
             (ebox-viewport-height 1)
             (ebox--measure-buffer (current-buffer))
             (agent-chat--math-window window)
             (agent-chat--markdown-width columns)
             (previous (and (equal key (car agent-chat--render-block-cache))
                            (cdr agent-chat--render-block-cache)))
             (cache (make-hash-table :test #'eql))
             (entries (agent-chat--history-for-display))
             (has-history entries)
             (index 0) parts)
        (while entries
          (if (agent-chat--entry-hidden-p (car entries))
              (progn
                (pop entries)
                (cl-incf index))
            (let* ((start index)
                   (group (agent-chat--process-entry-p (car entries)))
                   block)
              (push (pop entries) block)
              (cl-incf index)
              (when group
                (while (and entries (agent-chat--process-entry-p (car entries)))
                  (push (pop entries) block)
                  (cl-incf index)))
              (setq block (nreverse block))
              (let* ((input (list block
                                  (agent-chat--entry-image-settled-p (car block))
                                  (and group (agent-chat--process-group-expanded-p start))
                                  (seq-filter (lambda (i) (and (>= i start) (< i index)))
                                              agent-chat--expanded)))
                     (cached (and previous (gethash start previous)))
                     (result (if (equal input (car cached)) cached
                               (cons (copy-tree input)
                                     (agent-chat--format-history-block block start group)))))
                (puthash start result cache)
                (when parts (push "\n" parts))
                (push (cdr result) parts)))))
        (unless has-history
          (push (propertize "Send a prompt below to begin.\n"
                            'face 'agent-chat-muted) parts))
        (setq agent-chat--render-block-cache (cons key cache)
              agent-chat--render-cache (cons key (vconcat (nreverse parts))))))
    agent-chat--render-cache))

(defun agent-chat--history-text (window)
  "Return a complete history snapshot for WINDOW."
  (mapconcat #'identity (cdr (agent-chat--history-layout window)) ""))

(defun agent-chat--history-change (key)
  "Return (BEG END TEXT) to bring the displayed history up to KEY, or nil.
Compare against the last applied render, even after deferred updates.
Keep separators as separate parts so appends and removals need no special
handling.  Check text properties too, since controls can change in place."
  (let* ((old (when (equal (car key) (car agent-chat--history-render-key))
                (cdr agent-chat--history-render-key)))
         (new (cdr key))
         (first 0) (from (length old)) (to (length new))
         (beg (point-min)) (end (point-max)))
    (while (and (< first from) (< first to)
                (equal-including-properties (aref old first) (aref new first)))
      (cl-incf beg (length (aref old first)))
      (cl-incf first))
    (while (and (< first from) (< first to)
                (equal-including-properties (aref old (1- from)) (aref new (1- to))))
      (cl-decf from)
      (cl-decf to)
      (cl-decf end (length (aref old from))))
    (unless (and (= beg end) (= first to))
      (list beg end (mapconcat #'identity (substring new first to) "")))))

(defvar agent-chat--queue-control-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] #'ignore)
    (define-key map [mouse-1] #'agent-chat--queue-click)
    map))

(defun agent-chat--queue-click (event)
  "Activate the queue preview control in EVENT without moving the draft."
  (interactive "e")
  (let* ((position (event-start event))
         (window (posn-window position))
         (string (posn-string position))
         (action (and string (get-text-property (cdr string) 'agent-chat-queue-action
                                                (car string)))))
    (when (and action (window-live-p window))
      (agent-chat--with-command-buffer (window-buffer window)
        (apply (car action) (cdr action))))))

(defun agent-chat--queue-control (label action help)
  "Display LABEL for ACTION with HELP, dimming it when ACTION is nil."
  (propertize label 'face (if action 'agent-chat-queue-control 'shadow)
              'mouse-face (and action 'highlight)
              'keymap (and action agent-chat--queue-control-map)
              'agent-chat-queue-action action 'help-echo help))

(defun agent-chat--queue-preview-text (summary)
  "Shorten a leading absolute file reference in SUMMARY for the draft preview."
  (if (string-match
       (rx string-start
           (or (seq "@\"" (group (? "~") "/" (* (not (in "\"\n"))) "/") (not (in "\"\n")))
               (seq "@" (group (? "~") "/" (* (not (in "\" \t\n"))) "/") (not (in "\" \t\n")))))
       summary)
      (replace-match "" t t summary (if (match-beginning 1) 1 2))
    summary))

(defun agent-chat--queue-lines (columns rows)
  "Show up to ROWS pending prompts, with each summary and its actions in COLUMNS."
  (let ((steer-ready (and agent-chat--queue (agent-chat--queue-steer-ready-p)))
        (index 0) lines)
    (dolist (entry (seq-take agent-chat--queue rows) (nreverse lines))
      (cl-incf index)
      (let* ((full (agent-chat--queue-summary entry))
             (summary (agent-chat--queue-preview-text full))
             (prefix (if (cdr agent-chat--queue)
                         (propertize (format "%d. " index) 'face 'agent-chat-muted)
                       ""))
             (steering (plist-get entry :steering))
             (primary
              (cond
               (steering (propertize "Steering…" 'face 'agent-chat-muted))
               ((and (= index 1) agent-chat--queue-paused)
                (agent-chat--queue-control
                 (if steer-ready "Steer next" "Send next")
                 (and (or steer-ready (agent-chat--queue-ready-p t))
                      (list #'agent-chat-queue-steer-next))
                 (concat agent-chat--queue-paused " · C-c C-s")))
               (steer-ready (agent-chat--queue-control "Steer" (list #'agent-chat--queue-steer entry)
                                                       "Add to the active turn"))))
             (all-actions
              (if steering primary
                (string-join
                 (delq nil (list primary
                                 (agent-chat--queue-control
                                  "Edit" (list #'agent-chat--queue-edit entry) "Move into the draft")
                                 (agent-chat--queue-control
                                  "Withdraw" (list #'agent-chat--queue-withdraw entry) "Remove from the queue")))
                 "  ")))
             (room (max 0 (- columns (string-width prefix))))
             ;; Keep space to identify the message before offering extra actions.
             (actions (cond ((<= (+ 2 (string-width all-actions) (min 24 (string-width summary))) room)
                             all-actions)
                            ((and primary (<= (+ 2 (string-width primary) 1) room)) primary)))
             (suffix (if actions (concat "  " actions) ""))
             (text-width (- room (string-width suffix)))
             (text (if (> text-width 0)
                       (truncate-string-to-width summary text-width nil nil "…")
                     "")))
        (push (concat (truncate-string-to-width prefix columns)
                      (propertize text 'help-echo full)
                      suffix)
              lines)))))

(defun agent-chat--render-queue (window)
  "Show the queue above WINDOW's draft without adding editable text."
  (if (null agent-chat--queue)
      (when (overlayp agent-chat--queue-preview)
        (delete-overlay agent-chat--queue-preview)
        (setq agent-chat--queue-preview nil))
    (let* ((history (window-parameter window 'agent-chat-history-window))
           (total (window-total-height
                   (if (window-live-p history) (window-parent window) window)))
           (chrome (- (window-total-height window) (window-body-height window)))
           (rows (max 1 (min 4 (- (/ total 3) chrome agent-chat-prompt-min-height))))
           (lines (agent-chat--queue-lines (agent-chat--window-columns window) rows))
           (text (concat (string-join lines "\n") "\n")))
      ;; Extend the face on each newline to the window edge at redisplay time.
      (add-face-text-property 0 (length text) '(:inherit agent-chat-queue-panel :extend t) t text)
      (unless (overlayp agent-chat--queue-preview)
        (setq agent-chat--queue-preview (make-overlay (point-min) (point-min))))
      (move-overlay agent-chat--queue-preview (point-min) (point-min))
      (unless (equal-including-properties
               text (overlay-get agent-chat--queue-preview 'before-string))
        (overlay-put agent-chat--queue-preview 'before-string text))
      (overlay-put agent-chat--queue-preview 'agent-chat-rows (length lines)))))

(defun agent-chat--reading-text (rendered)
  "Make RENDERED text selectable with working controls."
  (let ((text (copy-sequence rendered)) (pos 0) next)
    (add-text-properties 0 (length text) '(rear-nonsticky t fontified t) text)
    (while (< pos (length text))
      (setq next (next-property-change pos text (length text)))
      (when (cl-some (lambda (property) (get-text-property pos property text))
                    '(agent-chat-group agent-chat-entry agent-chat-link
                      agent-chat-note agent-chat-image agent-chat-preview-data agent-chat-file-image))
        (put-text-property pos next 'keymap agent-chat--reading-control-map text))
      (when (get-text-property pos 'agent-chat-image text)
        (add-text-properties pos next
                             '(mouse-face highlight
                               help-echo "Click, RET or C-c C-v: preview image") text))
      (setq pos next))
    text))

(defun agent-chat--reading-anchor (position)
  "Remember POSITION by nearby text and a fallback fractional location."
  (save-excursion
    (goto-char position)
    (let ((start (max (point-min) (- (point) 24)))
          (end (min (point-max) (+ (point) 24))))
      (list (buffer-substring-no-properties start end) (- position start)
            (/ (float (- position (point-min))) (max 1 (- (point-max) (point-min))))
            (length (replace-regexp-in-string
                     "[ \t\r\n]" "" (buffer-substring-no-properties (point-min) position)))
            (and (char-after) (not (memq (char-after) '(?\s ?\t ?\r ?\n))))))))

(defun agent-chat--reading-anchor-position (anchor)
  "Locate ANCHOR after reflow, preferring its closest matching text."
  (let* ((fallback (+ (point-min) (round (* (nth 2 anchor) (- (point-max) (point-min))))))
         (text (car anchor)) best)
    (save-excursion
      (goto-char (point-min))
      (unless (string-blank-p text)
        (while (search-forward text nil t)
          (let ((candidate (+ (- (point) (length text)) (cadr anchor))))
            (when (or (not best) (< (abs (- candidate fallback)) (abs (- best fallback))))
              (setq best candidate))))))
    (or best
        ;; Reflow inserts/removes visual newlines inside the old context.
        ;; Match without whitespace, using the old logical character index
        ;; to distinguish repeated passages even when new output was appended.
        (let* ((plain (replace-regexp-in-string
                       "[ \t\r\n]" "" (buffer-substring-no-properties (point-min) (point-max))))
               (needle (replace-regexp-in-string "[ \t\r\n]" "" text))
               (within (length (replace-regexp-in-string
                                "[ \t\r\n]" "" (substring text 0 (cadr anchor)))))
               (target (or (nth 3 anchor) (round (* (nth 2 anchor) (length plain)))))
               (scan 0) logical)
          (unless (string-empty-p needle)
            (while (string-match (regexp-quote needle) plain scan)
              (let ((candidate (+ (match-beginning 0) within)))
                (when (or (not logical) (< (abs (- candidate target)) (abs (- logical target))))
                  (setq logical candidate)))
              (setq scan (1+ (match-beginning 0)))))
          (when logical
            (save-excursion
              (goto-char (point-min))
              (while (and (> logical 0) (re-search-forward "[^ \t\r\n]+" nil t))
                (let ((count (- (match-end 0) (match-beginning 0))))
                  (when (< logical count) (goto-char (+ (match-beginning 0) logical)))
                  (setq logical (max 0 (- logical count)))))
              (when (nth 4 anchor) (skip-chars-forward " \t\r\n"))
              (point))))
        fallback)))

(defun agent-chat--prompt-window-size (window total)
  "Return WINDOW's desired total height within a group of TOTAL lines."
  (let* ((chrome (- (window-total-height window) (window-body-height window)))
         (queue (if (overlayp agent-chat--queue-preview)
                    (overlay-get agent-chat--queue-preview 'agent-chat-rows) 0))
         (maximum (max 1 (min agent-chat-prompt-height
                              (- (/ total 3) chrome queue))))
         (rows (save-excursion
                 (goto-char (point-min))
                 (1+ (vertical-motion maximum window)))))
    (+ chrome queue (min maximum (max agent-chat-prompt-min-height rows)))))

(defun agent-chat--history-at-end-p (window)
  "Whether WINDOW is displaying the end of its message buffer."
  (with-current-buffer (window-buffer window)
    (or (>= (window-point window) (max (point-min) (1- (point-max))))
        (pos-visible-in-window-p (point-max) window))))

(defun agent-chat--history-scroll (window start)
  "Remember the native scroll START of message WINDOW."
  (unless agent-chat--drawing
    (setq agent-chat--history-start start
          agent-chat--history-follow
          (and (not (memq this-command '(agent-chat-history-next-block
                                        agent-chat-history-previous-block
                                        agent-chat-history-toggle-fold)))
               (agent-chat--history-at-end-p window)))))

(defun agent-chat--history-post-command ()
  "Remember reading position and refresh any deferred selection update."
  (agent-chat--history-scroll (selected-window) (window-start))
  ;; Window changes and new output already request redraws.  On a normal
  ;; read command, only catch up with a skipped render or a local font change.
  (when (and (buffer-live-p agent-chat--owner)
             (not (use-region-p))
             (or (not (eq agent-chat--history-render-key
                          (buffer-local-value 'agent-chat--render-cache agent-chat--owner)))
                 (not (equal face-remapping-alist agent-chat--history-face-remapping))))
    (with-current-buffer agent-chat--owner (agent-chat--redraw))))

(defun agent-chat--replace-history (beg end rendered)
  "Update history from BEG to END with RENDERED, preserving reading positions."
  (let* ((text (agent-chat--reading-text rendered))
         (after (+ beg (length text)))
         (inhibit-read-only t)
         (agent-chat--drawing t))
    (cl-labels
        ((remember (pos)
           ;; Outside the edit, exact offsets beat searching for repeated text.
           (cond ((<= pos beg) pos)
                 ((>= pos end) (+ pos (- after end)))
                 (t (save-excursion
                      (save-restriction
                        (narrow-to-region beg end)
                        (agent-chat--reading-anchor pos))))))
         (restore (anchor)
           (if (integerp anchor) anchor
             (save-excursion
               (save-restriction
                 (narrow-to-region beg after)
                 (agent-chat--reading-anchor-position anchor))))))
      (let ((at (remember (point)))
            (views (mapcar (lambda (win)
                             (if agent-chat--history-follow (list win nil nil)
                               (list win (remember (window-point win))
                                     (remember (window-start win)))))
                           (get-buffer-window-list (current-buffer) nil t))))
        (replace-region-contents beg end (lambda () text) 0.05)
        ;; The diff preserves old properties on matching characters.  Restore
        ;; the new controls and faces only inside the changed blocks.
        (let ((pos 0) next)
          (while (< pos (length text))
            (setq next (next-property-change pos text (length text)))
            (set-text-properties (+ beg pos) (+ beg next) (text-properties-at pos text))
            (setq pos next)))
        (goto-char (restore at))
        (dolist (view views)
          (pcase-let ((`(,win ,point-at ,start) view))
            (if point-at
                (progn
                  (set-window-point win (restore point-at))
                  (set-window-start win (restore start) t))
              (set-window-point win (point-max))
              (with-selected-window win (recenter -1))))))
      (setq agent-chat--history-face-remapping (copy-tree face-remapping-alist))
      (set-buffer-modified-p nil))))

(defun agent-chat--render-history (window)
  "Update real message text for WINDOW without moving the draft or focus."
  (let* ((buffer (window-buffer window))
         (face-remapping-alist (buffer-local-value 'face-remapping-alist buffer))
         (key (agent-chat--history-layout window))
         (blocks (cdr agent-chat--render-block-cache)))
    (with-current-buffer buffer
      (unless (or (eq key agent-chat--history-render-key) (use-region-p))
        (when-let* ((change (agent-chat--history-change key)))
          (apply #'agent-chat--replace-history change)
          (setq agent-chat--history-start (window-start window)))
        ;; A fresh publish can produce the same view.  Acknowledge it so
        ;; the post-command hook can compare by identity.
        (setq agent-chat--history-render-key key
              agent-chat--displayed-blocks blocks)))))

(defun agent-chat--redraw ()
  "Maintain the native view and render the latest conversation."
  (when (and (derived-mode-p 'agent-chat-prompt-mode)
             agent-chat--state (not agent-chat--drawing))
    (let ((agent-chat--drawing t))
      (agent-chat-view-refresh (current-buffer)))))

(defun agent-chat--window-change (window)
  "Refit the native conversation containing WINDOW after layout changes."
  (when (window-live-p window)
    (when-let* ((owner (agent-chat--conversation-buffer (window-buffer window))))
      (with-current-buffer owner
        (agent-chat--redraw)
        (agent-chat-quota--maybe-refresh)))))

(defun agent-chat--math-refresh ()
  "Refresh completed previews, deferring reading reflow during selection."
  (cl-incf agent-chat--math-generation)
  (when (derived-mode-p 'agent-chat-prompt-mode)
    (setq agent-chat--render-cache nil)
    (agent-chat--redraw)))

(defun agent-chat-revert-buffer (&optional _ignore-auto _noconfirm)
  "Rebuild this conversation's view and refresh its previews.
Used by `revert-buffer'.  Retain the ACP session, messages, native draft and
undo history.  Reload file thumbnails and retry failed formula and diagram
previews.  Successful compilations and active jobs stay cached.
An active selection defers message refresh until the next ordinary command."
  (agent-chat--with-conversation
    (unless (derived-mode-p 'agent-chat-prompt-mode)
      (user-error "Not an Agent Chat buffer"))
    ;; Also recover from metrics populated before this frontend tracked fonts.
    (ebox-clear-cache)
    ;; Reset only failures used by this conversation.  The next request creates
    ;; a fresh job, retaining subscribers and the normal bounded retry policy.
    (maphash (lambda (_key entry)
               (when (and (eq (plist-get entry :status) 'failed)
                          (memq (current-buffer) (plist-get entry :buffers)))
                 (setf (plist-get entry :attempt) 0)))
             agent-chat--math-cache)
    (let (failed)
      (maphash (lambda (key entry)
                 (when (and (eq (plist-get entry :status) 'failed)
                            (memq (current-buffer) (plist-get entry :buffers)))
                   (push key failed)))
               agent-chat--mermaid-cache)
      (dolist (key failed) (remhash key agent-chat--mermaid-cache)))
    (agent-chat--reset-png-file-thumbnails t)
    (setq agent-chat--code-cache nil
          agent-chat--file-image-cache nil
          agent-chat--handoff-view nil
          agent-chat--render-cache nil
          agent-chat--render-block-cache nil)
    (cl-incf agent-chat--math-generation)
    (agent-chat--flush-render)))

(defun agent-chat--flush-render (&optional buffer)
  "Render the latest history in BUFFER, cancelling any pending refresh."
  (when (buffer-live-p (or buffer (current-buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when (timerp agent-chat--render-timer)
        (cancel-timer agent-chat--render-timer))
      (setq agent-chat--render-timer nil
            agent-chat--render-cache nil)
      (let ((start (float-time)))
        (agent-chat--redraw)
        (setq agent-chat--render-finished-at (float-time)
              agent-chat--render-duration
              (- agent-chat--render-finished-at start)))
      (force-mode-line-update t))))

(defun agent-chat--publish ()
  "Publish state immediately, batching expensive streamed history redraws."
  (agent-chat--sync-spinner)
  (if (and (> agent-chat-stream-refresh-interval 0)
           (eq (agent-chat--state-status agent-chat--state) 'running)
           (get-buffer-window (current-buffer) t)
           (not (and agent-chat--session
                     (agent-chat--session-requests agent-chat--session))))
      (let ((delay (- (+ agent-chat--render-finished-at
                         (max agent-chat-stream-refresh-interval
                              (* 2 agent-chat--render-duration)))
                      (float-time))))
        (if (<= delay 0)
            (agent-chat--flush-render)
          ;; Retain the displayed cache until the flush.  Typing and scrolling
          ;; can still lay out the prompt without re-rendering all messages.
          (unless (timerp agent-chat--render-timer)
            (setq agent-chat--render-timer
                  (run-at-time delay nil #'agent-chat--flush-render
                               (current-buffer))))))
    (agent-chat--flush-render)))



(defun agent-chat--reading-click (event)
  "Use native mouse positioning before activating a history control."
  (interactive "e")
  (mouse-set-point event)
  (when (cl-some (lambda (property) (get-text-property (point) property))
                '(agent-chat-group agent-chat-entry agent-chat-link
                  agent-chat-note agent-chat-image agent-chat-preview-data agent-chat-file-image))
    (agent-chat--history-activate)))

(defun agent-chat--history-activate ()
  "Activate the image, link or folding control at point."
  (interactive)
  (let ((group (get-text-property (point) 'agent-chat-group))
        (index (get-text-property (point) 'agent-chat-entry))
        (link (get-text-property (point) 'agent-chat-link)))
    (cond ((get-text-property (point) 'agent-chat-note) (agent-chat-preview-note))
          ((or (get-text-property (point) 'agent-chat-image)
               (get-text-property (point) 'agent-chat-preview-data)
               (get-text-property (point) 'agent-chat-file-image))
           (agent-chat-preview-image))
          (link (agent-chat--open-link link))
          (t
           (when-let* ((owner (agent-chat--conversation-buffer)))
             (with-current-buffer owner
               (cond ((integerp group) (agent-chat--toggle-process-group group))
                     ((integerp index) (agent-chat-toggle-details index)))))))))

(defun agent-chat-history-next-block (&optional count)
  "Move to the next COUNT message or process-group block starts.
Negative COUNT moves backward, first to the current block's start when
inside it.  Folded and expanded process groups each form one block."
  (interactive "p")
  (unless (derived-mode-p 'agent-chat-view-mode)
    (user-error "Not in an Agent Chat message buffer"))
  (let ((count (or count 1)))
    (dotimes (_ (abs count))
      (let ((position (point)))
        (if (> count 0)
            (setq position (text-property-not-all
                            (min (1+ position) (point-max)) (point-max)
                            'agent-chat-block-start nil))
          (while (and (> position (point-min))
                      (null (get-text-property (1- position) 'agent-chat-block-start)))
            (setq position (previous-single-property-change
                            position 'agent-chat-block-start nil (point-min))))
          (setq position (and (> position (point-min)) (1- position))))
        (unless position
          (user-error "No %s message block" (if (> count 0) "next" "previous")))
        (goto-char position)
        (setq agent-chat--history-follow nil)))))

(defun agent-chat-history-previous-block (&optional count)
  "Move backward COUNT block starts, first to this block's start if inside."
  (interactive "p")
  (agent-chat-history-next-block (- (or count 1))))

(defun agent-chat--note-window ()
  "Find the current conversation's upper pane, rejecting an active preview."
  (let* ((window (selected-window))
         (history (cadr (agent-chat-view--panes window)))
         (owner (agent-chat-owner)))
    (unless (and owner (eq (current-buffer) (window-buffer window))
                 (window-live-p history)
                 (eq (window-buffer history)
                     (buffer-local-value 'agent-chat--history-buffer owner)))
      (user-error "Return to the conversation view first"))
    history))

(defun agent-chat--note-restore (window)
  "Return a callback to catch up deferred renders after restoring WINDOW."
  (let ((origin (selected-window))
        (buffer (current-buffer))
        (messages (window-buffer window))
        (owner (agent-chat-owner)))
    (lambda ()
      (when (and (window-live-p window) (eq messages (window-buffer window))
                 (eq owner (agent-chat-owner messages)))
        (when (and (window-live-p origin) (eq buffer (window-buffer origin)))
          (select-window origin))
        ;; Reading a reply should not jump to a newly streamed tail.
        (with-current-buffer messages
          (let ((agent-chat--history-follow nil))
            (with-current-buffer owner (agent-chat--redraw))))))))

(defun agent-chat--note-save (window old)
  "Capture the destination for a new note or a replacement for OLD in WINDOW."
  (let* ((owner (agent-chat-owner))
         (prompt (agent-chat-view-window window))
         (state (buffer-local-value 'agent-chat--state owner))
         (session (buffer-local-value 'agent-chat--session owner))
         (id (and session (agent-chat--session-id session)))
         ;; Opposite insertion types exclude adjacent edits.  Deleting the
         ;; original collapses the range even if its neighbor is a copy.
         (target (and old (copy-marker (point) t)))
         (limit (and old (copy-marker (1+ (point))))))
    (lambda (note)
      (unless (and (window-live-p window) (eq (window-buffer window) (current-buffer))
                   (window-live-p prompt) (eq (window-buffer prompt) owner)
                   (eq (agent-chat-view-window window) prompt)
                   (eq owner (agent-chat-owner owner))
                   (eq state (buffer-local-value 'agent-chat--state owner))
                   (eq session (buffer-local-value 'agent-chat--session owner))
                   (or (not session) (equal id (agent-chat--session-id session))))
        (user-error "Conversation changed, keeping the edit open"))
      (with-current-buffer owner
        (save-restriction
          (widen)
          (save-excursion
            (goto-char (or target (point-max)))
            (when (and target
                       (not (and (= limit (1+ (point)))
                                 (eq old (get-text-property (point) 'agent-chat-note)))))
              (user-error "Draft note changed, keeping the edit open"))
            (undo-boundary)
            (atomic-change-group
              (when target (delete-char 1))
              (insert (agent-chat-note-token note t)))
            (undo-boundary)))))))

(defun agent-chat--note-context (window begin end)
  "Copy visible neighbors of the reply between BEGIN and END in WINDOW."
  (let ((start (min begin (window-start window)))
        (finish (max end (window-end window t))))
    (cons (buffer-substring start begin) (buffer-substring end finish))))

(defun agent-chat-edit-note ()
  "Annotate the displayed assistant reply or revise the draft note at point."
  (interactive)
  (let* ((window (agent-chat--note-window))
         (restore (agent-chat--note-restore window)))
    (if (derived-mode-p 'agent-chat-prompt-mode)
        (let ((old (get-text-property (point) 'agent-chat-note)))
          (unless old (user-error "No draft note at point"))
          (agent-chat-note-open window (agent-chat-note-revision old) nil restore
                                (agent-chat-note-source old)
                                (agent-chat--note-save window old)))
      (let* ((pos (min (point) (max (point-min) (1- (point-max)))))
             (index (get-text-property pos 'agent-chat-source-entry))
             ;; The latest layout may be ahead of the screen during selection.
             (block (and index agent-chat--displayed-blocks
                         (gethash index agent-chat--displayed-blocks)))
             (entry (caaar block))
             (source (plist-get entry :text)))
        (unless (and (eq (plist-get entry :role) 'assistant) (stringp source))
          (user-error "Place point on an assistant reply"))
        (let* ((begin (previous-single-property-change
                       (1+ pos) 'agent-chat-source-entry nil (point-min)))
               (end (next-single-property-change pos 'agent-chat-source-entry nil (point-max)))
               (anchor (cons (cdr block) (- (point) begin)))
               (context (agent-chat--note-context window begin end)))
          (deactivate-mark)
          (agent-chat-note-open window source context restore source
                                (agent-chat--note-save window nil) anchor))))))

(defun agent-chat-preview-note (&optional position)
  "Preview a draft or sent note at POSITION, defaulting to point."
  (interactive)
  (let ((note (get-text-property (or position (point)) 'agent-chat-note))
        (window (agent-chat--note-window)))
    (unless note (user-error "No note at point"))
    (agent-chat-note-open window (agent-chat-note-diff note) nil
                          (agent-chat--note-restore window))))

(defun agent-chat-history-show-source ()
  "Open the message at point as a read-only snapshot of its original text.
Expand a process group to choose the thought or tool entry within it."
  (interactive)
  (unless (and (derived-mode-p 'agent-chat-view-mode)
               (buffer-live-p agent-chat--owner))
    (user-error "Not in an Agent Chat message buffer"))
  (when (get-text-property (point) 'agent-chat-group)
    (user-error "Expand the process group to choose an entry"))
  (let* ((at (if (eobp) (max (point-min) (1- (point))) (point)))
         (index (get-text-property at 'agent-chat-source-entry))
         (source (when (integerp index)
                   (with-current-buffer agent-chat--owner
                     (let ((entry (nth index (agent-chat--visible-history))))
                       (or (plist-get entry :detail) (plist-get entry :text)))))))
    (unless (stringp source)
      (user-error "No message source at point"))
    (unless (buffer-live-p agent-chat--source-buffer)
      (setq agent-chat--source-buffer (generate-new-buffer "*Agent Chat Source*"))
      (with-current-buffer agent-chat--source-buffer (special-mode)))
    (with-current-buffer agent-chat--source-buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (substring-no-properties source))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (pop-to-buffer agent-chat--source-buffer
                   '((display-buffer-reuse-window display-buffer-pop-up-window)
                     (inhibit-same-window . t)))))

(defun agent-chat-history-toggle-fold ()
  "Toggle the innermost process or detail at point without activating links."
  (interactive)
  (let* ((group (get-text-property (point) 'agent-chat-group))
         (entry (or (get-text-property (point) 'agent-chat-entry)
                    (get-text-property (point) 'agent-chat-fold-entry)))
         (owner (agent-chat--conversation-buffer))
         (property (if (integerp group) 'agent-chat-group 'agent-chat-entry))
         (index (if (integerp group) group entry)))
    (unless (and (derived-mode-p 'agent-chat-view-mode) owner
                 (or (integerp group) (integerp entry)))
      (user-error "No process or detail at point"))
    (let* ((heading (text-property-any (point-min) (point-max) property index))
           (window (and (eq (current-buffer) (window-buffer)) (selected-window)))
           (row (when (and window heading (pos-visible-in-window-p heading window))
                  (count-screen-lines
                   (window-start window)
                   (save-excursion (goto-char heading) (line-beginning-position))
                   nil window))))
      ;; An explicit fold ends a selection; otherwise render-history defers
      ;; the change and later restores an anchor from the disappearing body.
      (when (and (bound-and-true-p evil-local-mode)
                 (eq (bound-and-true-p evil-state) 'visual))
        (evil-normal-state))
      (deactivate-mark)
      (setq agent-chat--history-follow nil)
      (when heading (goto-char heading))
      (with-current-buffer owner
        (if (integerp group) (agent-chat--toggle-process-group group)
          (agent-chat-toggle-details entry)))
      (when-let* ((target (text-property-any (point-min) (point-max) property index)))
        (goto-char target)
        ;; Keep a visible heading on its screen row.  When collapsing from
        ;; deep inside a body, bring its own heading to the top of the pane.
        (when window
          (let ((agent-chat--drawing t)) (recenter (or row 0)))
          (setq agent-chat--history-start (window-start window)))))))

(defun agent-chat--toggle-process-group (start)
  "Toggle the process group at START without changing the draft."
  (setf (alist-get start agent-chat--process-group-overrides)
        (not (agent-chat--process-group-expanded-p start)))
  ;; Folding is a direct UI action, even while stream updates are throttled.
  (agent-chat--flush-render))

(defun agent-chat--process-group-start (index)
  "Find the group containing process entry INDEX in the current state."
  (let ((number 0) start)
    (seq-find (lambda (entry)
                (setq start (and (agent-chat--process-entry-p entry)
                                 (or start number)))
                (prog1 (= number index) (cl-incf number)))
              (agent-chat--visible-history))
    start))

(defun agent-chat-toggle-details (&optional index)
  "Toggle process entry INDEX, or select one interactively.
This changes only presentation; native prompt editing keys remain inherited."
  (interactive)
  (agent-chat--with-conversation
    (unless (integerp index)
      (let ((number -1) choices)
        (dolist (entry (agent-chat--visible-history))
          (cl-incf number)
          (when (memq (plist-get entry :role) '(reasoning tool subagent))
            (push (cons (format "%d · %s" (1+ number)
                                (truncate-string-to-width (plist-get entry :text) 70 nil nil "…"))
                        number) choices)))
        (unless choices (user-error "No process details yet"))
        (setq choices (nreverse choices))
        (setq index (cdr (assoc (completing-read "Details: " choices nil t) choices)))))
    (if (memq index agent-chat--expanded)
        (setq agent-chat--expanded (delq index agent-chat--expanded))
      (push index agent-chat--expanded)
      (when-let* ((start (agent-chat--process-group-start index)))
        (setf (alist-get start agent-chat--process-group-overrides) t)))
    (agent-chat--flush-render)))

(defun agent-chat-browse-history ()
  "Select this conversation's native message window."
  (interactive)
  (when-let* ((owner (agent-chat--require-conversation))
              (history
               (with-current-buffer owner
                 (unless (get-buffer-window owner) (pop-to-buffer owner))
                 (agent-chat--redraw)
                 (get-buffer-window agent-chat--history-buffer))))
    (select-window history)))

(defun agent-chat-focus-prompt ()
  "Select the native draft without changing either window's position."
  (interactive)
  (agent-chat-view-select-prompt (agent-chat--require-conversation)))

(defun agent-chat--history-close-owner ()
  "Kill the owning conversation when its private message buffer is killed."
  (if (buffer-live-p agent-chat--owner)
      (kill-buffer agent-chat--owner)
    t))

;;;; Conversation-owned input queue

(defun agent-chat--queue-steering-p ()
  "Return the in-flight Steer state, or nil if no prompt is steering."
  (or (plist-get agent-chat--agy-steer-entry :steering)
      (seq-some (lambda (entry) (plist-get entry :steering)) agent-chat--queue)))

(defun agent-chat--restore-agy-steer ()
  "Return the dispatched Antigravity prompt to its place among surviving entries."
  (let* ((entry agent-chat--agy-steer-entry)
         (steering (plist-get entry :steering))
         (previous (seq-find (lambda (item) (memq item agent-chat--queue))
                             (plist-get steering :predecessors))))
    (if previous
        (push entry (cdr (memq previous agent-chat--queue)))
      (push entry agent-chat--queue))
    (setf (agent-chat--state-history agent-chat--state)
          (delq (plist-get steering :message) (agent-chat--state-history agent-chat--state))
          (plist-get entry :steering) nil)
    (setq agent-chat--agy-steer-entry nil)))

(defun agent-chat--queue-steer-ready-p ()
  "Whether this conversation can steer its current turn."
  (and agent-chat--session (agent-chat--live-p agent-chat--session)
       (eq (agent-chat--session-phase agent-chat--session) 'ready)
       (agent-chat--session-busy agent-chat--session)
       (not (agent-chat--session-cancelling agent-chat--session))
       (not (agent-chat--queue-steering-p))
       (agent-chat--capability agent-chat--session 'steer)))

(defun agent-chat--agy-steer (session prompt steering success failure)
  "Send PROMPT to Antigravity SESSION using STEERING, then call SUCCESS or FAILURE."
  ;; Antigravity's ACP server steers on a second session/prompt.  If the
  ;; initial prompt has already replied, this request owns completion.
  (agent-chat--request
   session (acp-make-session-prompt-request
            :session-id (agent-chat--session-id session) :prompt prompt)
   (lambda (response)
     (let ((finish
            (lambda (event)
              (funcall success nil)
              (agent-chat--finish-turn
               session (if (equal (plist-get event :stop-reason) "end_turn")
                           (list :type 'done :stop-reason (map-elt response 'stopReason))
                         event)))))
       (if-let* ((event (plist-get steering :initial-end)))
           (funcall finish event)
         (setf (plist-get steering :finish) finish))))
   (lambda (err)
     (funcall failure err)
     (when-let* ((event (plist-get steering :initial-end)))
       (agent-chat--finish-turn session event)))))

(defun agent-chat--queue-steer (entry)
  "Send pending ENTRY to the current turn."
  (unless (memq entry agent-chat--queue) (user-error "This prompt is no longer queued"))
  (unless (agent-chat--queue-steer-ready-p)
    (user-error "Steer needs a supported active turn and no pending Steer"))
  (let* ((session agent-chat--session)
         (prompt (plist-get entry :prompt))
         (method (agent-chat--capability session 'steer))
         (agy (eq method 'prompt))
         (message (agent-chat--prompt-entry prompt))
         (steering (list :message message :initial-end nil :finish nil :predecessors nil)))
    (unless (equal (agent-chat--workspace-key (plist-get entry :directory))
                   (agent-chat--workspace-key (agent-chat--session-cwd session)))
      (user-error "Queued prompt belongs to a different workspace"))
    (agent-chat--check-images prompt session)
    ;; Keep the identity shared by the queue, its list view and mouse controls.
    (unless (plist-member entry :steering) (nconc entry (list :steering nil)))
    (setf (plist-get entry :steering) steering)
    ;; Antigravity replies at turn completion.  Track the dispatched request
    ;; outside the FIFO while streaming, retaining its place in case it fails.
    (when agy
      (setf (plist-get steering :predecessors)
            (nreverse (seq-take-while (lambda (item) (not (eq item entry))) agent-chat--queue)))
      (setq agent-chat--agy-steer-entry entry
            agent-chat--queue (delq entry agent-chat--queue))
      (setf (agent-chat--state-history agent-chat--state)
            (append (agent-chat--state-history agent-chat--state) (list message))))
    (agent-chat--queue-changed)
    (cl-labels
        ((settle (accepted error-data)
           (when (and (agent-chat--live-p session)
                      (eq steering (plist-get entry :steering)))
             (with-current-buffer (agent-chat--session-buffer session)
               (when (or (eq entry agent-chat--agy-steer-entry) (memq entry agent-chat--queue))
                 (if accepted
                     (progn
                       (if agy
                           (setq agent-chat--agy-steer-entry nil)
                         (setq agent-chat--queue (delq entry agent-chat--queue))
                         (setf (agent-chat--state-history agent-chat--state)
                               (append (agent-chat--state-history agent-chat--state) (list message))))
                       (agent-chat--with-archive-warning session
                         (agent-chat-archive-record (agent-chat--session-archive session) "steered prompt"
                                                    (vconcat (agent-chat--prompt-content prompt))
                                                    (plist-get message :sent-at))))
                   (when agy (agent-chat--restore-agy-steer))
                   ;; A timeout may leave delivery uncertain.  Never resend
                   ;; automatically as a new turn after a failed Steer.
                   (agent-chat--queue-pause "Steer failed")
                   (let ((text (concat "Steer failed; prompt remains queued: "
                                       (agent-chat--error-text error-data))))
                     (agent-chat--notice session text)
                     (message "%s" text)))
                 (setf (plist-get entry :steering) nil)
                 (agent-chat--queue-changed)
                 (when accepted (agent-chat--queue-schedule)))))))
      (condition-case err
          (let ((blocks (agent-chat--prompt-content prompt))
                (success (lambda (_turn) (settle t nil)))
                (failure (lambda (error-data) (settle nil error-data))))
            (if agy
                (agent-chat--agy-steer session blocks steering success failure)
              (funcall method (agent-chat--session-client session) (agent-chat--session-id session)
                       blocks success failure)))
        (error (settle nil `((message . ,(error-message-string err)))))))))

(defun agent-chat--queue-pause (reason)
  "Pause pending prompts for REASON and cancel scheduled delivery."
  (when (timerp agent-chat--queue-timer)
    (cancel-timer agent-chat--queue-timer))
  (setq agent-chat--queue-timer nil)
  (when agent-chat--queue
    (setq agent-chat--queue-paused reason)))

(defun agent-chat--queue-ready-p (&optional manual)
  "Whether this conversation can send a pending prompt, explicitly if MANUAL."
  (and agent-chat--queue (or manual (not agent-chat--queue-paused))
       (not (agent-chat--queue-steering-p))
       (not agent-chat--queue-confirming)
       agent-chat--session (agent-chat--live-p agent-chat--session)
       (eq (agent-chat--session-phase agent-chat--session) 'ready)
       (not (agent-chat--session-busy agent-chat--session))
       (not (agent-chat--session-cancelling agent-chat--session))
       (not (eq (agent-chat--state-status agent-chat--state) 'running))))

(defun agent-chat--queue-schedule ()
  "Schedule at most one delivery after the current callback unwinds."
  (when (and (agent-chat--queue-ready-p) (not agent-chat--queue-timer))
    (let ((buffer (current-buffer)) (session agent-chat--session))
      (setq agent-chat--queue-timer
            (run-at-time
             0 nil
             (lambda ()
               (when (and (buffer-live-p buffer) (agent-chat--live-p session))
                 (with-current-buffer buffer
                   (setq agent-chat--queue-timer nil)
                   (agent-chat--queue-send-next)))))))))

(defun agent-chat--queue-send-next (&optional manual)
  "Send one pending prompt, even while paused when MANUAL is non-nil."
  (when (agent-chat--queue-ready-p manual)
    (let ((entry (pop agent-chat--queue)))
      (agent-chat--submit agent-chat--state agent-chat--adapter
                          (plist-get entry :prompt) (plist-get entry :directory))
      ;; A synchronous transport failure must leave the input recoverable.
      ;; Asynchronous failures are already recorded as a sent turn in history.
      (when (eq (agent-chat--state-status agent-chat--state) 'failed)
        (push entry agent-chat--queue)
        (agent-chat--queue-pause "Send failed"))
      (agent-chat--queue-changed))))

(defun agent-chat--queue-changed ()
  "Refresh pending-prompt controls and any open queue list."
  (unless (or agent-chat--queue agent-chat--agy-steer-entry)
    (setq agent-chat--queue-paused nil))
  (when (buffer-live-p agent-chat--queue-view)
    (with-current-buffer agent-chat--queue-view
      (agent-chat--queue-refresh)))
  (agent-chat--publish))

(defun agent-chat--enqueue (draft)
  "Capture DRAFT as a pending prompt belonging to this conversation."
  (setq agent-chat--queue
        (nconc agent-chat--queue
               (list (list :id (make-symbol "queued-prompt") :draft draft
                           :prompt (agent-chat--prompt-for-agent draft)
                           :directory default-directory))))
  (when (agent-chat--session-cancelling agent-chat--session)
    (agent-chat--queue-pause "Interrupted"))
  (agent-chat--queue-changed)
        (agent-chat--queue-schedule))

(defun agent-chat-queue-steer-next ()
  "Steer the first queued prompt into the active turn, or send it when idle."
  (interactive)
  (agent-chat--with-conversation
    (unless agent-chat--queue (user-error "No queued prompts"))
    (agent-chat--require-ready agent-chat--session)
    (cond
     ((agent-chat--queue-ready-p t) (agent-chat--queue-send-next t))
     ((agent-chat--queue-steer-ready-p) (agent-chat--queue-steer (car agent-chat--queue)))
     ((agent-chat--session-cancelling agent-chat--session)
      (user-error "Wait for cancellation to finish before sending the next prompt"))
     ((agent-chat--queue-steering-p) (user-error "Wait for the Steer acknowledgement"))
     (t (user-error "Wait for the current turn to finish before sending the next prompt")))))

(defun agent-chat--queue-withdraw (entry)
  "Withdraw still-pending ENTRY without changing the current draft."
  (unless (memq entry agent-chat--queue)
    (user-error "This prompt is no longer queued; interrupt if it is running"))
  (when (plist-get entry :steering) (user-error "Wait for the Steer acknowledgement"))
  (setq agent-chat--queue (delq entry agent-chat--queue))
  (agent-chat--queue-changed))

(defun agent-chat-queue-clear ()
  "Withdraw all pending prompts without interrupting the active turn."
  (interactive)
  (agent-chat--with-conversation
    (when (agent-chat--queue-steering-p) (user-error "Wait for the Steer acknowledgement"))
    (agent-chat--queue-pause "Cleared")
    (setq agent-chat--queue nil agent-chat--queue-paused nil)
    (agent-chat--queue-changed)))

(defvar agent-chat-queue-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "d") #'agent-chat-queue-withdraw)
    (define-key map (kbd "e") #'agent-chat-queue-edit)
    (define-key map (kbd "s") #'agent-chat-queue-steer)
    (define-key map (kbd "c") #'agent-chat-queue-clear)
    (define-key map (kbd "C-c C-s") #'agent-chat-queue-steer-next)
    map))

(define-derived-mode agent-chat-queue-mode tabulated-list-mode "Agent Queue"
  "Manage pending prompts and send or steer the queue head with C-c C-s."
  (setq tabulated-list-format [("#" 4 nil) ("Prompt" 70 nil)]
        tabulated-list-padding 1
        tabulated-list-sort-key nil)
  (setq-local revert-buffer-function (lambda (&rest _) (agent-chat--queue-refresh)))
  (when (bound-and-true-p evil-mode)
    (evil-local-mode 1)
    (evil-normal-state))
  (when (bound-and-true-p evil-local-mode)
    (evil-define-key* '(normal motion) agent-chat-queue-mode-map
      (kbd "d") #'agent-chat-queue-withdraw
      (kbd "e") #'agent-chat-queue-edit
      (kbd "s") #'agent-chat-queue-steer
      (kbd "c") #'agent-chat-queue-clear
      (kbd "q") #'quit-window)
    (evil-normalize-keymaps))
  (tabulated-list-init-header))

(defun agent-chat--queue-summary (entry)
  "Return a single-line preview of pending ENTRY."
  ;; Redrawing a queue should not decode the images in it.
  (let ((text (replace-regexp-in-string
               "\ufffc" (lambda (token)
                          (if-let* ((note (get-text-property 0 'agent-chat-note token)))
                              (agent-chat-note-label note)
                            "[Image]"))
               (plist-get entry :draft) t t)))
    (string-trim (replace-regexp-in-string "[\n\r\t]+" " " (substring-no-properties text)))))

(defun agent-chat--queue-refresh ()
  "Refresh this queue list from its owning conversation."
  (let ((entries (and (buffer-live-p agent-chat--queue-owner)
                      (buffer-local-value 'agent-chat--queue agent-chat--queue-owner)))
        (index 0))
    (setq tabulated-list-entries
          (mapcar (lambda (entry)
                    (list entry (vector (number-to-string (cl-incf index))
                                        (agent-chat--queue-summary entry)))) entries))
    (setq header-line-format
          (format " %d queued · d withdraw · e edit · s steer · c clear · C-c C-s next · q quit%s"
                  (length entries)
                  (if (and (buffer-live-p agent-chat--queue-owner)
                           (buffer-local-value 'agent-chat--queue-paused agent-chat--queue-owner))
                      " · Paused" "")))
    (tabulated-list-print t)))

(defun agent-chat-queue ()
  "Show the current conversation's pending prompts and queue actions."
  (interactive)
  (agent-chat--with-conversation
    (let ((owner (current-buffer)))
      (unless (buffer-live-p agent-chat--queue-view)
        (setq agent-chat--queue-view
              (generate-new-buffer (format "*Queue: %s*" (buffer-name))))
        (with-current-buffer agent-chat--queue-view
          (agent-chat-queue-mode)
          (setq agent-chat--queue-owner owner)))
      (pop-to-buffer agent-chat--queue-view)
      (agent-chat--queue-refresh))))

(defun agent-chat--queue-list-action (action &optional needs-entry)
  "Apply ACTION to the queue owner, optionally requiring NEEDS-ENTRY."
  (let ((entry (tabulated-list-get-id)) (owner agent-chat--queue-owner))
    (unless (buffer-live-p owner) (user-error "Conversation is closed"))
    (when (and needs-entry (not entry)) (user-error "No queued prompt on this row"))
    (agent-chat--with-command-buffer owner
      (if needs-entry (funcall action entry) (funcall action)))))

(defun agent-chat-queue-withdraw ()
  "Withdraw the pending prompt on the current queue row."
  (interactive)
  (agent-chat--queue-list-action #'agent-chat--queue-withdraw t))

(defun agent-chat-queue-edit ()
  "Take this queue row back into the empty prompt for editing."
  (interactive)
  (agent-chat--queue-list-action #'agent-chat--queue-edit t))

(defun agent-chat-queue-steer ()
  "Add this queue row to the conversation's active turn."
  (interactive)
  (agent-chat--queue-list-action #'agent-chat--queue-steer t))

(defun agent-chat--queue-edit (entry)
  "Take pending ENTRY back into the empty draft without holding the queue.
Resubmission uses ordinary send/queue behavior and does not retain its slot."
  (unless (memq entry agent-chat--queue) (user-error "This prompt is no longer queued"))
  (when (plist-get entry :steering) (user-error "Wait for the Steer acknowledgement"))
  (unless (zerop (buffer-size))
    (user-error "Prompt already has content; send or clear it before editing a queued message"))
  (let ((draft (agent-chat--prompt-copy (plist-get entry :draft) t)))
    (agent-chat-focus-prompt)
    ;; Remove the queued copy only after insertion succeeds.
    (atomic-change-group (insert draft))
    (setq agent-chat--queue (delq entry agent-chat--queue))
    (agent-chat--queue-changed)
    (agent-chat--queue-schedule)))

(defun agent-chat--queue-confirm-close ()
  "Ask before discarding pending prompts when closing this conversation."
  (or (null agent-chat--queue)
      (agent-chat--queue-confirm-discard
       (format "Discard %d queued prompts and close this conversation? "
               (length agent-chat--queue)))))

(defun agent-chat--queue-confirm-discard (prompt)
  "Ask PROMPT while holding automatic delivery until the dialog finishes."
  (unwind-protect
      (let ((agent-chat--queue-confirming t)) (yes-or-no-p prompt))
    ;; A turn may finish while the minibuffer is waiting.  Reconsider those
    ;; queues after leaving the dialog; a confirmed close cancels its timer.
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'agent-chat-prompt-mode) (agent-chat--queue-schedule))))))

(defun agent-chat--queue-confirm-exit ()
  "Ask before exiting Emacs with pending in-memory prompts."
  (let ((count 0))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (derived-mode-p 'agent-chat-prompt-mode)
          (cl-incf count (length agent-chat--queue)))))
    (or (= count 0)
        (agent-chat--queue-confirm-discard
         (format "Discard %d queued prompts and exit Emacs? " count)))))

(defun agent-chat-insert-prompt-suggestion ()
  "Insert the available suggestion into this conversation's empty draft."
  (interactive)
  (agent-chat--with-conversation
    (let ((text (agent-chat-prompt-suggestions--current)))
      (unless text (user-error "No prompt suggestion is available"))
      (agent-chat-focus-prompt)
      (atomic-change-group (insert text))
      (agent-chat--redraw))))

(defun agent-chat-submit ()
  "Run a local command, send the draft or queue it while a turn is active."
  (interactive)
  (agent-chat--require-conversation)
  (agent-chat-focus-prompt)
  (let ((draft (agent-chat--prompt-copy (buffer-substring (point-min) (point-max)) t)))
    (agent-chat--check-images draft agent-chat--session)
    (unless (agent-chat--dispatch-command draft)
      (when agent-chat--session
        (agent-chat--require-ready agent-chat--session)
        (when (string-blank-p draft) (user-error "Prompt is empty")))
      (if (and agent-chat--session
               (or (agent-chat--session-busy agent-chat--session)
                   agent-chat--queue agent-chat--queue-paused))
          (progn
            (agent-chat--enqueue draft)
            (atomic-change-group (delete-region (point-min) (point-max))))
        (agent-chat--submit agent-chat--state agent-chat--adapter
                            (agent-chat--prompt-for-agent draft) default-directory)
        (unless (eq (agent-chat--state-status agent-chat--state) 'failed)
          (atomic-change-group (delete-region (point-min) (point-max)))))
      (agent-chat--redraw))))

(defun agent-chat--stoppable-tasks (session)
  "List current stop targets for SESSION as (LABEL TYPE ID IDENTITY).
A child can be interrupted even while its parent is waiting for it."
  (let* ((activity (gethash session agent-chat--activities))
         (tasks (agent-chat--background-tasks session))
         choices)
    (dolist (pair (and activity (eq (agent-chat--session-phase session) 'ready)
                       (agent-chat--activity-children activity)))
      (let* ((child (cdr pair))
             (entry (agent-chat--child-entry child))
             (token (plist-get entry :cancel-token)))
        (when (and token (equal (agent-chat--child-phase child) "running")
                   (not (equal (car pair) (agent-chat--session-id session))))
          (push (list (format "Subagent  %s" (agent-chat--child-title child))
                      'subagent (car pair) token)
                choices))))
    (when (and (vectorp tasks) (agent-chat--capability session 'stop-terminal))
      (seq-doseq (task tasks)
        (when-let* (((equal (map-elt task 'type) "terminal"))
                    (id (map-elt task 'terminalId))
                    ((stringp id)))
          (push (list (format "Terminal %s  %s" id
                              (agent-chat--session-title-label (map-elt task 'command)))
                      'terminal id (map-elt task 'toolCallId))
                choices))))
    (nreverse choices)))

(defun agent-chat--pick-stop-target (choices entry)
  "Choose a task from CHOICES, restricting an explicit history ENTRY to itself."
  (pcase (plist-get entry :role)
    ('subagent
     (or (seq-find (lambda (choice)
                     (and (eq (nth 1 choice) 'subagent)
                          (eq (nth 3 choice) (plist-get entry :cancel-token))))
                   choices)
         (user-error "This subagent has no cancellable turn")))
    ('tool
     (or (and (plist-get entry :tool-id)
              (member (plist-get entry :tool-status) '(nil "pending" "in_progress"))
              (memq entry (agent-chat--state-history agent-chat--state))
              (seq-find (lambda (choice)
                          (and (eq (nth 1 choice) 'terminal)
                               (equal (nth 3 choice) (plist-get entry :tool-id))))
                        choices))
         (user-error "This tool has no running background terminal")))
    (_
     (unless choices (user-error "No stoppable background tasks or subagents"))
     (let ((items (cl-loop for choice in choices for n from 1
                           collect (cons (format "%d  %s" n (car choice)) choice))))
       (or (cdr (assoc (completing-read "Stop task: " items nil t) items))
           (user-error "No task selected"))))))

(defun agent-chat-stop-task (&optional choose)
  "Stop the subagent or background terminal at point.
In the draft, elsewhere in history or with prefix CHOOSE, select one
task from this conversation.  Leave the parent turn and queue alone."
  (interactive "P")
  (let ((index (and (not choose) (derived-mode-p 'agent-chat-view-mode)
                    (get-text-property (point) 'agent-chat-source-entry))))
    (agent-chat--with-conversation
      (let ((session agent-chat--session))
        (agent-chat--require-ready session)
        (let* ((client (agent-chat--session-client session))
               (id (agent-chat--session-id session))
               (entry (and (integerp index) (nth index (agent-chat--visible-history))))
               (target (agent-chat--pick-stop-target
                        (agent-chat--stoppable-tasks session) entry)))
          ;; Process filters run while completing-read is active.
          (unless (and (agent-chat--live-p session)
                       (eq (agent-chat--session-phase session) 'ready)
                       (eq client (agent-chat--session-client session))
                       (equal id (agent-chat--session-id session))
                       (member (cdr target) (mapcar #'cdr (agent-chat--stoppable-tasks session))))
            (user-error "Task or session changed. Select again"))
          (pcase-let ((`(,label ,type ,task-id ,_) target))
            (pcase type
              ('subagent
               (acp-send-notification
                :client client
                :notification (acp-make-session-cancel-notification :session-id task-id))
               (message "Sent interrupt to %s" label))
              ('terminal
               (funcall (agent-chat--capability session 'stop-terminal) client task-id
                (lambda (_reply) (message "Stopped terminal %s" task-id))
                (lambda (err)
                  (message "Could not stop terminal %s: %s"
                           task-id (agent-chat--error-text err))))))))))))

(defun agent-chat-interrupt ()
  "Interrupt this conversation's active turn and stop queued delivery.
Pending prompts stay queued until explicitly continued."
  (interactive)
  (agent-chat--with-conversation
    (agent-chat--queue-pause "Interrupted")
    (agent-chat--cancel agent-chat--state)
    (agent-chat--queue-changed)))

(defun agent-chat--continue-ready-p ()
  "Whether this conversation can continue its interrupted task."
  (let ((session agent-chat--session))
    (and agent-chat--state
         (eq (agent-chat--state-status agent-chat--state) 'cancelled)
         session (agent-chat--live-p session)
         (eq (agent-chat--session-phase session) 'ready)
         (not (agent-chat--session-busy session))
         (not (agent-chat--session-cancelling session)))))

(defun agent-chat-continue ()
  "Ask the connected agent to continue the interrupted task in a new turn."
  (interactive)
  (agent-chat--with-conversation
    (agent-chat--require-ready agent-chat--session)
    (when (agent-chat--session-cancelling agent-chat--session)
      (user-error "Wait for cancellation to finish before continuing"))
    (unless (agent-chat--continue-ready-p)
      (user-error "No interrupted task to continue"))
    (agent-chat--submit agent-chat--state agent-chat--adapter
                        "Continue the interrupted task from where you left off."
                        (agent-chat--session-cwd agent-chat--session))))

(defun agent-chat--cleanup ()
  "Release only resources owned by this conversation buffer."
  ;; Keep the window slots before killing the paired buffers.
  ;; A failed replacement must stop closing before session cleanup begins.
  (agent-chat-view-release (current-buffer))
  (let ((owner (current-buffer)))
    (setq agent-chat--png-queue
          (cl-delete owner agent-chat--png-queue :key #'agent-chat--png-job-owner)))
  (when (timerp agent-chat--png-refresh-timer)
    (cancel-timer agent-chat--png-refresh-timer))
  (when (and agent-chat--png-running
             (eq (current-buffer) (agent-chat--png-job-owner agent-chat--png-running)))
    (agent-chat--png-finish agent-chat--png-running nil))
  (agent-chat--queue-pause "Closed")
  (setq agent-chat--queue nil)
  (when (buffer-live-p agent-chat--queue-view)
    (with-current-buffer agent-chat--queue-view
      (setq agent-chat--queue-owner nil)
      (set-buffer-modified-p nil))
    (kill-buffer agent-chat--queue-view))
  (when (timerp agent-chat--render-timer)
    (cancel-timer agent-chat--render-timer))
  (setq agent-chat--render-timer nil)
  (when agent-chat--state
    (setf (agent-chat--state-changed agent-chat--state) nil)
    (ignore-errors (agent-chat--cancel agent-chat--state)))
  (agent-chat--disconnect agent-chat--session)
  (agent-chat--stop-spinner)
  (when (buffer-live-p agent-chat--history-buffer)
    (with-current-buffer agent-chat--history-buffer
      (setq agent-chat--owner nil)
      (kill-buffer (current-buffer)))))

(defun agent-chat--attach (state adapter label)
  "Attach semantic STATE and ADAPTER to this composer with LABEL."
  (setq agent-chat--state state agent-chat--adapter adapter
        agent-chat--label label)
  (let ((buffer (current-buffer)))
    (setf (agent-chat--state-changed state)
          (lambda ()
            (when (buffer-live-p buffer)
              (with-current-buffer buffer (agent-chat--publish)))))))

(defun agent-chat--configured-client-maker (agent config remote scope)
  "Return AGENT's client maker from CONFIG for REMOTE and SCOPE."
  (or (and (eq scope 'host) (plist-get config :general-client-maker))
      (and remote (plist-get config :remote-client-maker))
      (and (eq agent 'codex) (not remote) (eq scope 'directory)
           (eq agent-chat-codex-local-backend 'emacs)
           #'agent-chat--codex-remote-client)
      (plist-get config :client-maker)))

(defun agent-chat--begin-connection (agent &optional startup)
  "Create AGENT's client using the explicit STARTUP action plist.
Actions are new, select, browse, load and fork; load/fork also carry :id."
  (let* ((previous (and (plist-get startup :reconnect) agent-chat--session
                        (agent-chat--session-client agent-chat--session)))
         (config (alist-get agent agent-chat-agents))
         (remote (file-remote-p default-directory))
         (maker (unless (eq agent-chat--client-maker-override :external)
                  (or agent-chat--client-maker-override
                      (agent-chat--configured-client-maker agent config remote agent-chat--scope))))
         (session (agent-chat--session-create
                   :buffer (current-buffer) :agent agent :cwd default-directory
                   :startup (or startup '(:action new)))))
    (agent-chat-quota--clear)
    (setq agent-chat--client-maker-override (or maker :external)
          agent-chat--session session
          agent-chat--adapter
          (lambda (request emit) (agent-chat--send session request emit)))
    (condition-case err
        (progn
          (when (and remote (eq agent-chat--client-maker-override :external))
            (user-error "External command agents require a TRAMP client factory"))
          (when (and remote (not (or (plist-get config :remote-client-maker)
                                    (and maker (plist-get config :remote)))))
            (user-error "Agent %s does not support TRAMP projects" agent))
          (setf (agent-chat--session-client session)
                (if maker
                    (funcall maker (current-buffer))
                  (let ((argv (plist-get config :command)))
                    (unless (and (consp argv) (cl-every #'stringp argv))
                      (error "Agent :command must be a nonempty argv list"))
                    (acp-make-client :context-buffer (current-buffer)
                                     :command (car argv) :command-params (cdr argv)
                                     :environment-variables (plist-get config :environment)))))
          (when-let* (previous
                      (client (agent-chat--session-client session))
                      (prepare (map-elt client :prepare-reconnect)))
            (funcall prepare previous client (plist-get startup :id)))
          (agent-chat--connect session))
      (error (agent-chat--connection-error session (error-message-string err))))))

(defun agent-chat--read-agent ()
  "Choose a configured agent for a new conversation."
  (intern (completing-read "Agent: " agent-chat-agents nil t nil nil
                           (symbol-name agent-chat-default-agent))))

(defun agent-chat--remote-prefix (path)
  "Return PATH's full TRAMP prefix, including explicitly supplied hops."
  (when (file-remote-p path)
    ;; `file-local-name' expands ~ on connected hosts, so its length cannot
    ;; locate the prefix in the original path.  Parse the unexpanded suffix.
    (let ((local (tramp-file-name-localname (tramp-dissect-file-name path t))))
      (substring path 0 (- (length path) (length local))))))

(defun agent-chat--normalize-directory (directory)
  "Normalize DIRECTORY while preserving an explicit TRAMP connection prefix."
  (let ((remote (agent-chat--remote-prefix directory)))
    (if remote
        (concat remote (file-name-as-directory (file-local-name (expand-file-name directory))))
      (file-name-as-directory (expand-file-name directory)))))

(defun agent-chat--workspace-file (file directory)
  "Resolve FILE in DIRECTORY without crossing its local or remote host."
  (let ((remote (agent-chat--remote-prefix directory))
        (file-remote (agent-chat--remote-prefix file)))
    (when (and file-remote (not (equal remote file-remote)))
      (user-error "File belongs to a different host"))
    (if remote
        (progn
          (when (string-prefix-p "~" (file-local-name file))
            (user-error "Use a project-relative or absolute remote path"))
          (concat remote (expand-file-name (file-local-name file) (file-local-name directory))))
      (expand-file-name file directory))))

(defun agent-chat--workspace-key (directory &optional scope)
  "Return DIRECTORY's identity for SCOPE without remote filesystem queries.
SCOPE `host' ignores the directory but retains the complete connection prefix."
  (let ((remote (agent-chat--remote-prefix directory)))
    (cond
     ((eq scope 'host) (list 'host (or remote 'local)))
     (remote (list remote (file-name-as-directory (expand-file-name (file-local-name directory) "/"))))
     (t (file-name-as-directory (file-truename directory))))))

(defun agent-chat--workspace-buffer (directory &optional agent scope session-id backend)
  "Find the most recently used conversation for DIRECTORY, AGENT and SCOPE.
SCOPE defaults to `directory'; general conversations use `host'.
Project conversations and general conversations are never mixed.
When SESSION-ID is supplied, match only its open session or load attempt.
When BACKEND is supplied, match only conversations using that backend."
  (let* ((scope (or scope 'directory))
         (root (agent-chat--workspace-key directory scope)))
    (seq-find
     (lambda (buffer)
       (with-current-buffer buffer
         (when-let* (((derived-mode-p 'agent-chat-prompt-mode))
                     (session agent-chat--session)
                     (cwd (agent-chat--session-cwd session)))
           (and (eq scope agent-chat--scope)
                (or (not agent) (eq agent (agent-chat--session-agent session)))
                (or (not backend) (eq backend agent-chat--client-maker-override))
                (or (null session-id)
                    (and (agent-chat--live-p session)
                         (equal session-id
                                (pcase (agent-chat--session-phase session)
                                  ('ready (agent-chat--session-id session))
                                  ((or 'connecting 'failed)
                                   (let ((startup (agent-chat--session-startup session)))
                                     (and (eq (plist-get startup :action) 'load)
                                          (plist-get startup :id))))))))
                (equal root (agent-chat--workspace-key cwd scope))))))
     (buffer-list))))

(defun agent-chat--context-file-name (file directory &optional absolute)
  "Spell FILE for a conversation in DIRECTORY.
Non-nil ABSOLUTE keeps the host-absolute path for a general conversation."
  (let ((file (agent-chat--workspace-file file directory)))
    (cond
     (absolute (file-local-name file))
     ((file-remote-p directory)
      (let* ((root (file-name-as-directory (file-local-name directory)))
             (local (file-local-name file)))
        (if (string-prefix-p root local) (file-relative-name local root) local)))
     ((file-in-directory-p file directory)
      (file-relative-name (file-truename file) (file-truename directory)))
     (t (expand-file-name file)))))

(defun agent-chat--file-reference (file directory &optional first last absolute)
  "Format FILE in DIRECTORY, with optional FIRST and LAST line numbers.
Non-nil ABSOLUTE keeps the host-absolute path for a general conversation."
  (propertize
   (editor-context-file-reference
    (agent-chat--context-file-name file directory absolute) first last)
   'face 'link 'help-echo file))

(defun agent-chat--source-context (directory &optional scope)
  "Capture source context before switching to the conversation in DIRECTORY.
Share exact selection, rectangle, line and copy-filter semantics with
`editor-context-capture'.  SCOPE `host' uses host-absolute references.
Never save a file or submit a prompt; neither conversation pane attaches
itself automatically."
  (unless (derived-mode-p 'agent-chat-prompt-mode 'agent-chat-view-mode)
    (let ((contexts (editor-context-capture)))
      (dolist (context contexts)
        (when-let* ((source (or (plist-get context :directory)
                               (plist-get context :file))))
          (unless (equal (agent-chat--remote-prefix source)
                         (agent-chat--remote-prefix directory))
            (user-error "Source belongs to a different host"))))
      (editor-context-format
       contexts (lambda (file)
                  (agent-chat--context-file-name file directory (eq scope 'host)))))))

(defun agent-chat--append-context (context)
  "Append CONTEXT as one undoable edit to the native draft, without sending."
  (when (and context (not (string-empty-p context)))
    (goto-char (point-max))
    (undo-boundary)
    (cl-labels ((separate ()
                 (unless (bobp)
                   (unless (eq (char-before) ?\n) (insert "\n"))
                   (unless (and (> (point) (1+ (point-min)))
                                (eq (char-before (1- (point))) ?\n))
                     (insert "\n")))))
      (atomic-change-group (separate) (insert context) (separate)))
    (undo-boundary)))

;;;###autoload
(defun agent-chat (&optional agent directory new)
  "Reuse a project or general conversation, or start one with AGENT.
Within a project, use its root.  Otherwise reuse a general conversation on
the same host; DIRECTORY or `default-directory' is only its initial command
cwd, not a file access boundary.  An explicit DIRECTORY is used as given.
Existing conversations are chosen in most recently used order; AGENT
restricts reuse to that agent.  Only a new interactive session asks for one.
When NEW is nil or `select', interactive startup offers saved sessions
alongside New session if the backend can list and restore them.
Keep the source window until a session is selected.
From a source file append its current line or selected region as a reference
and preview; from Dired append selected files.  Existing drafts are preserved.
Non-nil NEW prevents buffer reuse.  The value `select' keeps the interactive
session chooser; other non-nil values force a fresh session.
A prefix argument also asks for its directory.
Display with `pop-to-buffer', respecting `display-buffer-alist'."
  (interactive (list nil (when current-prefix-arg (read-directory-name "Directory: "))
                     current-prefix-arg))
  (agent-chat--with-command-buffer (agent-chat--require-conversation t)
    (let* ((current (and (derived-mode-p 'agent-chat-prompt-mode) agent-chat--session))
           (project (unless (and current (not directory))
                      (project-current nil (or directory default-directory))))
           (scope (if (and current (not directory)) agent-chat--scope
                    (if project 'directory 'host)))
           (directory (agent-chat--normalize-directory
                       (or directory
                           (and current (agent-chat--session-cwd current))
                           (and project (project-root project))
                           default-directory))))
      (unless (file-directory-p directory) (user-error "Directory does not exist"))
      (let* ((existing (unless new (agent-chat--workspace-buffer directory agent scope)))
             (context (agent-chat--source-context directory scope)))
        (if existing
            (progn
              (unless (or (buffer-local-value 'agent-chat--startup-pending existing)
                          (let ((session (buffer-local-value 'agent-chat--session existing)))
                            (and session (not (agent-chat--session-id session))
                                 (memq (agent-chat--session-phase session) '(selecting failed))
                                 (memq (plist-get (agent-chat--session-startup session) :action) '(select browse)))))
                (pop-to-buffer existing))
              (with-current-buffer existing
                (agent-chat--append-context context)
                (let ((session agent-chat--session))
                  (when (and session (not agent-chat--startup-pending)
                             (not (agent-chat--session-stopped session))
                             (not (agent-chat--session-id session))
                             (memq (agent-chat--session-phase session) '(selecting failed)))
                    (let* ((startup (agent-chat--session-startup session))
                         (action (plist-get startup :action)))
                      (cond
                       ((memq action '(select browse))
                        (setf (agent-chat--session-phase session) 'connecting)
                        (agent-chat--list-history session nil (eq action 'select)))
                       ((eq action 'load)
                        (agent-chat--restart-connection startup))))))
                (agent-chat--redraw))
              existing)
          (let* ((agent (or agent (if (called-interactively-p 'interactive)
                                     (agent-chat--read-agent) agent-chat-default-agent)))
                 (startup (when (and (called-interactively-p 'interactive)
                                     (or (not new) (eq new 'select)))
                            '(:action select)))
                 (buffer (agent-chat--start agent directory scope startup)))
            (with-current-buffer buffer
              (agent-chat--append-context context)
              (agent-chat--redraw))
            buffer))))))

(defvar agent-chat--new-window nil
  "Target window dynamically bound by `agent-chat-new' for startup.")

(defun agent-chat-new (&optional choose-agent)
  "Start a fresh conversation in the current workspace and scope.
Reuse the current agent in an Agent Chat conversation.
With CHOOSE-AGENT (a prefix argument), or outside a conversation,
prompt for an agent instead.
See `agent-chat-new-same-window' for window placement."
  (interactive "P")
  (agent-chat--with-command-buffer (agent-chat--require-conversation t)
    (let* ((current (and (derived-mode-p 'agent-chat-prompt-mode) agent-chat--session))
           (agent (if (and current (not choose-agent))
                      (agent-chat--session-agent current)
                    (agent-chat--read-agent)))
           (agent-chat--new-window (and agent-chat-new-same-window (selected-window))))
      (agent-chat agent nil t))))

(defun agent-chat--reuse-saved-session (directory agent scope id)
  "Show AGENT's saved session ID already open through the configured backend."
  (when-let* ((backend (or (agent-chat--configured-client-maker
                           agent (alist-get agent agent-chat-agents)
                           (file-remote-p directory) scope)
                          :external))
              (buffer (agent-chat--workspace-buffer directory agent scope id backend)))
    (pop-to-buffer buffer)
    (with-current-buffer buffer
      (when-let* ((retry (agent-chat--retry-load-startup agent-chat--session)))
        (agent-chat--restart-connection retry)))
    buffer))

;;;###autoload
(defun agent-chat-open-history (&optional session-id)
  "Continue a saved session in this workspace.
Load SESSION-ID directly when supplied, otherwise open the history picker."
  (interactive)
  (agent-chat--with-command-buffer (agent-chat--require-conversation t)
    (let* ((current (and (derived-mode-p 'agent-chat-prompt-mode) agent-chat--session))
           (project (unless current (project-current nil default-directory)))
           (directory (or (and current (agent-chat--session-cwd current))
                          (and project (project-root project)) default-directory))
           (scope (if current agent-chat--scope (if project 'directory 'host)))
           (agent (if current (agent-chat--session-agent current) agent-chat-default-agent)))
      (or (and session-id (agent-chat--reuse-saved-session directory agent scope session-id))
          (agent-chat--start agent directory scope
                             (if session-id (list :action 'load :id session-id) '(:action browse)))))))

;;;###autoload
(defun agent-chat-load-session (&optional id)
  "Select a saved session in this workspace, or load ID directly."
  (interactive)
  (agent-chat-open-history (and id (agent-chat--session-id-input id))))

;;;###autoload
(defun agent-chat-rename-session (&optional title)
  "Persist this conversation's TITLE, prompting with its current title.
Use Emacs Codex, advertised ACP title support, or an advertised /rename
command.  Keep the draft and selected pane; failures retain the old title."
  (interactive)
  (agent-chat--with-conversation
    (let* ((session agent-chat--session)
           (client (and session (agent-chat--session-client session)))
           (method (agent-chat--capability session 'rename)))
      (unless (and session (agent-chat--live-p session)
                   (agent-chat--session-id session)
                   (eq (agent-chat--session-phase session) 'ready))
        (user-error "Agent is not ready to rename this session"))
      (unless method (user-error "Agent does not advertise session renaming"))
      (when (eq agent-chat--rename-pending session)
        (user-error "A session rename is already pending"))
      (setq title (string-trim (substring-no-properties
                               (or title (read-string "Session title: "
                                                      (agent-chat--session-title session))))))
      (unless (and (not (string-empty-p title))
                   (not (string-match-p "[[:cntrl:]]" title)))
        (user-error "Session title must be a nonblank single line"))
      ;; The connection can be replaced while the minibuffer is active.
      (unless (and (agent-chat--live-p session)
                   (eq (agent-chat--session-phase session) 'ready))
        (user-error "Session changed while reading its title"))
      (when (and (eq method 'command) (agent-chat--session-busy session))
        (user-error "Wait for the active turn before renaming this session"))
      (unless (equal title (agent-chat--session-title session))
        (setq agent-chat--rename-pending session)
        (cl-labels
            ((finish (name error-data)
               (when (agent-chat--live-p session)
                 (with-current-buffer (agent-chat--session-buffer session)
                   (when (eq agent-chat--rename-pending session)
                     (setq agent-chat--rename-pending nil)
                     (if error-data
                         (message "Could not rename session: %s" (agent-chat--error-text error-data))
                       (when name (setf (agent-chat--session-title session) name))
                       (agent-chat--refresh-session session)
                       (message "Session renamed")))))))
          (condition-case err
              (pcase method
                ('bridge
                 (codex-acp-rename-session
                  client (agent-chat--session-id session) title
                  (lambda (name) (finish name nil)) (lambda (error-data) (finish nil error-data))))
                ('title
                 (agent-chat--request
                  session `((:method . "session/set_title")
                            (:params . ((sessionId . ,(agent-chat--session-id session)) (title . ,title))))
                  (lambda (response)
                    (let ((name (map-elt response 'title)))
                      (if (and (stringp name) (not (string-blank-p name)))
                          (finish name nil)
                        (finish nil "Agent returned no saved title"))))
                  (lambda (error-data) (finish nil error-data)) agent-chat-connect-timeout))
                ('command
                 (agent-chat--send
                  session (list :control t :prompt (concat "/rename " title))
                  (lambda (event)
                    (pcase (plist-get event :type)
                      ('done (finish nil (unless (equal (plist-get event :stop-reason) "end_turn")
                                           "Rename was interrupted")))
                      ('error (finish nil (plist-get event :text))))))))
            (error (finish nil (error-message-string err)))))))))

;;;###autoload
(defun agent-chat-fork ()
  "Branch this conversation into an independent, persistent session.
An active turn keeps running on its original connection.  The fork loads
the backend's saved snapshot, which may omit unfinished streamed output.
After a failed load, fork the selected saved session.
Keep the original draft, queue and permissions in their owning conversation."
  (interactive)
  (agent-chat--with-conversation
    (let* ((session agent-chat--session)
           (source-id (and session (agent-chat--live-p session)
                           (if (eq (agent-chat--session-phase session) 'ready)
                               (agent-chat--session-id session)
                             (plist-get (agent-chat--retry-load-startup session) :id)))))
      (unless source-id
        (user-error "Agent is not ready to fork"))
      (unless (agent-chat--fork-supported-p session)
        (user-error "Agent must support session/fork and session/load"))
      (let* ((client (agent-chat--session-client session))
             (backend (or agent-chat--client-maker-override
                          (and (map-elt client :codex-acp-state)
                               (if (eq agent-chat--scope 'host)
                                   #'agent-chat--codex-general-client #'agent-chat--codex-remote-client))
                          (plist-get (alist-get (agent-chat--session-agent session) agent-chat-agents)
                                     :client-maker)
                          :external))
             (settings (agent-chat--capture-fork-settings session)))
        (agent-chat--start
         (agent-chat--session-agent session) (agent-chat--session-cwd session) agent-chat--scope
         (list :action 'fork :id source-id
               :forked-from source-id :backend backend :settings settings
               :origin-window (selected-window) :origin-buffer (window-buffer (selected-window))))))))

(defun agent-chat--handoff-ready-p ()
  "Whether the current local conversation is idle with an empty queue."
  (let ((session agent-chat--session))
    (and session (agent-chat--live-p session)
         (eq (agent-chat--session-phase session) 'ready)
         (stringp (agent-chat--session-id session))
         (not (file-remote-p (agent-chat--session-cwd session)))
         (not (agent-chat--session-busy session))
         (not (agent-chat--session-cancelling session))
         (not (agent-chat--session-requests session))
         (not agent-chat--queue))))

(defun agent-chat--handoff-target-p (agent config scope)
  "Whether AGENT's CONFIG can read a local handoff in SCOPE."
  (if (plist-member config :handoff)
      (plist-get config :handoff)
    ;; Existing configurations can select a known reader without :handoff.
    (let ((maker (agent-chat--configured-client-maker agent config nil scope))
          (program (car-safe (plist-get config :command))))
      (or (memq maker '(agent-chat--agy-client agent-chat--magent-client
                        agent-chat--codex-remote-client
                        agent-chat--codex-general-client))
          (and (null maker)
               (pcase agent
                 ('codex (equal program "codex-acp"))
                 ('dsh (and (stringp program)
                            (equal (file-name-nondirectory program) "dsh")))))))))

(defun agent-chat--handoff-targets (session)
  "Return names of configured local handoff targets for SESSION."
  (cl-loop for (key . config) in agent-chat-agents
           when (and (not (eq key (agent-chat--session-agent session)))
                     (agent-chat--handoff-target-p key config agent-chat--scope))
           collect (symbol-name key)))

(defun agent-chat--handoff-release (startup)
  "Release the source of the handoff described by STARTUP."
  (let ((source (plist-get startup :source-session)))
    (when (agent-chat--live-p source)
      (with-current-buffer (agent-chat--session-buffer source)
        (when (eq agent-chat--handoff-pending (plist-get startup :handoff-token))
          (setq agent-chat--handoff-pending nil))))))

(defun agent-chat--handoff-failed (session reason)
  "Report REASON and release the undisplayed handoff target SESSION."
  (agent-chat--handoff-release (agent-chat--session-startup session))
  (message "Agent handoff failed: %s" reason)
  (run-at-time 0 nil
               (lambda ()
                 (when (agent-chat--live-p session)
                   (kill-buffer (agent-chat--session-buffer session))))))

(defun agent-chat--handoff-accept (session startup manifest)
  "Bind the frozen MANIFEST to the ready target SESSION for STARTUP."
  (let ((source (plist-get startup :source-session)))
    (unless (and (agent-chat--live-p source)
                 (with-current-buffer (agent-chat--session-buffer source)
                   (and (agent-chat--handoff-ready-p)
                        (equal (agent-chat--session-cwd source) (agent-chat--session-cwd session))
                        (eq agent-chat--handoff-pending (plist-get startup :handoff-token))
                        (eq (agent-chat--state-history agent-chat--state)
                            (plist-get startup :source-history)))))
      (user-error "The source conversation changed while the target was connecting"))
    (agent-chat-archive-check-handoff manifest (agent-chat--session-cwd session))
    (agent-chat-archive-set-parent (agent-chat--session-archive session) manifest)
    (agent-chat--handoff-release startup)
    (setf (agent-chat--session-startup session)
          (list :action 'new :origin-window (plist-get startup :origin-window)
                :origin-buffer (plist-get startup :origin-buffer)))))

(defun agent-chat--handoff-select-workspaces (archive)
  "Choose additional workspaces to copy into ARCHIVE for one handoff."
  (when (agent-chat-archive-visits archive)
    (let* ((cwd (agent-chat-archive--cwd archive))
           (rows (agent-chat-archive-workspaces archive))
           (others (cl-loop for row in rows unless (equal cwd (car row))
                            collect (cons (agent-chat-archive-workspace-label row) (car row))))
           selected)
      (while others
        (let* ((done (if selected "Finish selection" "Current workspace only"))
               (choice (completing-read
                        (format "Include %s. Copy another workspace's history and attachments? "
                                (agent-chat-archive-workspace-label (assoc cwd rows)))
                        (cons done (mapcar #'car others)) nil t nil nil done))
               (entry (assoc choice others)))
          (if entry
              (progn (push (cdr entry) selected) (setq others (delq entry others)))
            (setq others nil))))
      selected)))

;;;###autoload
(defun agent-chat-fork-to-agent (&optional agent workspaces)
  "Hand off the current local conversation to another AGENT in a new buffer.
Include the current workspace and optionally copy history from WORKSPACES.
Interactively, offer recorded workspaces and default to the current one."
  (interactive (list nil 'ask))
  (agent-chat--with-conversation
    (unless (and (agent-chat--handoff-ready-p) (not agent-chat--handoff-pending))
      (user-error "Handoff requires a ready local session with no active turn, approvals or queue"))
    (let* ((source agent-chat--session)
           (cwd (agent-chat--session-cwd source))
           (origin-window (selected-window))
           (origin-buffer (window-buffer origin-window))
           (choices (agent-chat--handoff-targets source))
           (archive (or (agent-chat--session-archive source)
                        (agent-chat--archive-open source 'resume)))
           coverage)
      (unless choices (user-error "No other local agent supports handoff"))
      (agent-chat-archive-flush archive)
      (when (eq workspaces 'ask)
        (setq workspaces (agent-chat--handoff-select-workspaces archive)))
      (setq coverage (agent-chat-archive-coverage archive workspaces))
      (setq agent (or agent (intern (completing-read (format "Fork to agent [%s]: " coverage)
                                                    choices nil t))))
      (unless (member (symbol-name agent) choices) (user-error "Agent does not support this handoff"))
      (unless (and (eq source agent-chat--session) (agent-chat--handoff-ready-p)
                   (eq archive (agent-chat--session-archive source))
                   (equal cwd (agent-chat--session-cwd source))
                   (not agent-chat--handoff-pending))
        (user-error "The source conversation is no longer ready to hand off"))
      (setq coverage (agent-chat-archive-coverage archive workspaces))
      (let* ((manifest (agent-chat-archive-snapshot archive cwd coverage workspaces))
             (token (make-symbol "handoff"))
             (startup (list :action 'handoff :handoff manifest :handoff-token token
                            :source-session source :source-history (agent-chat--state-history agent-chat--state)
                            :origin-window origin-window :origin-buffer origin-buffer))
             target)
        (message "Handoff coverage: %s" coverage)
        (setq agent-chat--handoff-pending token)
        (unwind-protect
            (setq target (agent-chat--start agent cwd agent-chat--scope startup))
          (unless target (agent-chat--handoff-release startup)))))))

;;;###autoload
(defun agent-chat-toggle-history-recording ()
  "Toggle recording for the current local session and retain earlier history."
  (interactive)
  (agent-chat--with-conversation
    (let ((session agent-chat--session))
      (agent-chat--require-ready session)
      (unless (and (not (file-remote-p (agent-chat--session-cwd session)))
                   (not (agent-chat--session-busy session)))
        (user-error "Recording can be changed between turns in a local session"))
      (let* ((archive (or (agent-chat--session-archive session)
                          (agent-chat--archive-open session 'resume)))
             (enabled (not (agent-chat-archive-recording archive))))
        (agent-chat-archive-set-recording archive enabled)
        (message "History recording %s for this session" (if enabled "enabled" "paused"))))))

(defun agent-chat--workspace-buffer-name (label directory scope)
  "Build a conversation buffer name for LABEL in DIRECTORY and SCOPE."
  (format "*Agent Chat: %s @ %s*" label
          (if (eq scope 'host)
              (format "General · %s" (or (agent-chat--remote-prefix directory) "local"))
            (file-name-nondirectory (directory-file-name directory)))))

(defun agent-chat--start (agent directory &optional scope startup)
  "Create a conversation with AGENT in DIRECTORY and optional SCOPE.
STARTUP is an action plist.  Pickers and forks display after completion."
  (let* ((config (alist-get agent agent-chat-agents))
         (directory (agent-chat--normalize-directory directory)))
    (unless config (user-error "Unknown agent: %s" agent))
    (when (and (file-remote-p directory)
               (not (or (plist-get config :remote-client-maker)
                        (and (plist-get config :client-maker) (plist-get config :remote)))))
      (user-error "Agent %s does not support TRAMP projects" agent))
    (unless (file-directory-p directory) (user-error "Directory does not exist"))
    (let* ((label (or (plist-get config :name) (symbol-name agent)))
           (buffer (generate-new-buffer (agent-chat--workspace-buffer-name label directory scope))))
      ;; Set the mode before display so mode-based display rules can match.
      (with-current-buffer buffer
        (agent-chat-prompt-mode)
        (setq-local default-directory directory
                    agent-chat--scope (or scope 'directory)
                    agent-chat--client-maker-override (plist-get startup :backend)
                    agent-chat--startup-pending (memq (plist-get startup :action) '(select browse fork handoff)))
        (agent-chat--attach (agent-chat--state-create) nil label))
      (unless (buffer-local-value 'agent-chat--startup-pending buffer)
        (if (and (window-live-p agent-chat--new-window)
                 (not (window-dedicated-p agent-chat--new-window)))
            (select-window (agent-chat-view-show buffer agent-chat--new-window))
          (pop-to-buffer buffer)))
      (with-current-buffer buffer
        (when agent-chat--startup-pending
          (message (if (eq (plist-get startup :action) 'handoff)
                       "Connecting to %s for handoff…" "Loading %s sessions…") label))
        (agent-chat--begin-connection agent startup)
        (goto-char (point-max))
        (when (bound-and-true-p evil-local-mode) (evil-normal-state))
        (agent-chat--redraw))
      buffer)))

(defun agent-chat--workspace-change-blocker ()
  "Return why the current conversation cannot switch workspaces, or nil."
  (let ((session agent-chat--session))
    (cond
     ((or (not session) (not (agent-chat--live-p session))
          (not (eq (agent-chat--session-phase session) 'ready))
          (not (agent-chat--session-id session)))
      "Wait for the session to be ready")
     ((agent-chat--session-requests session) "Resolve pending requests first")
     (agent-chat--handoff-pending "Wait for the handoff to finish")
     ((agent-chat-archive-undelivered-handoff (agent-chat--session-archive session))
      "Send the pending handoff first")
     ((eq session agent-chat--rename-pending) "Wait for the rename to finish")
     ((agent-chat--queue-steering-p) "Wait for the Steer acknowledgement")
     ((or (agent-chat--session-busy session) (agent-chat--session-cancelling session))
      "Wait for the conversation to be idle before changing workspace")
     ((not (agent-chat--capability session 'workspace))
      "This connection does not support changing workspace")
     (t (when-let* ((check (agent-chat--capability session 'workspace-blocker)))
          (funcall check (agent-chat--session-client session) (agent-chat--session-id session)))))))

(defun agent-chat--workspace-change-ready-p ()
  "Whether the current conversation can switch workspaces."
  (not (agent-chat--workspace-change-blocker)))

(defun agent-chat--drop-workspace-candidate ()
  "Release a provisional connection without touching the original conversation."
  (when-let* ((candidate agent-chat--workspace-candidate))
    (setq agent-chat--workspace-candidate nil)
    (agent-chat--disconnect candidate)))

(defun agent-chat--workspace-response-matches-p (response target)
  "Check RESPONSE's directory against TARGET when the peer reports it."
  (let ((cwd (map-elt response 'cwd)))
    (or (not cwd)
        (and (stringp cwd) (file-name-absolute-p cwd)
             (equal (agent-chat--workspace-key cwd) (agent-chat--workspace-key target))))))

(defun agent-chat--fork-workspace (session target success failure)
  "Fork SESSION in TARGET, then load the branch before calling SUCCESS.
Keep the source connection intact on FAILURE.  AGY accepts session/resume
with another cwd but keeps executing commands in the original workspace."
  (let* ((client (agent-chat--session-client session))
         (id (agent-chat--session-id session))
         (settings (agent-chat--capture-fork-settings session))
         (title (agent-chat--session-title session))
         (new (funcall (map-elt client :workspace-forker) client id target))
         (candidate (agent-chat--session-create
                     :client new :buffer (current-buffer) :cwd target
                     :agent (agent-chat--session-agent session))))
    (when (or (not new) (eq new client))
      (error "Workspace fork requires a separate connection"))
    (setq agent-chat--workspace-candidate candidate)
    (agent-chat--subscribe candidate)
    (cl-labels
        ((restore-title ()
           ;; A workspace fork gets a new ID.  Persist the title on the
           ;; branch so a later session/list or reconnect can recover it.
           (if (and (stringp title) (not (string-blank-p title))
                    (not (equal title (agent-chat--session-title candidate)))
                    (eq (agent-chat--capability candidate 'rename) 'title))
               (agent-chat--request
                candidate `((:method . "session/set_title")
                            (:params . ((sessionId . ,(agent-chat--session-id candidate))
                                        (title . ,title))))
                (lambda (response)
                  (if (equal title (map-elt response 'title))
                      (progn (setf (agent-chat--session-title candidate) title)
                             (funcall success candidate))
                    (funcall failure "Agent did not restore the session title")))
                failure agent-chat-connect-timeout)
             (unless (agent-chat--session-title candidate)
               (setf (agent-chat--session-title candidate) title))
             (funcall success candidate)))
         (loaded (result)
           (cond
            ((and (map-elt result 'sessionId)
                  (not (equal (map-elt result 'sessionId) (agent-chat--session-id candidate))))
             (funcall failure "Agent loaded a different session"))
            ((not (agent-chat--workspace-response-matches-p result target))
             (funcall failure "Agent loaded the branch in a different directory"))
            (t
             (setf (agent-chat--session-model candidate) (map-elt result 'models)
                   (agent-chat--session-mode candidate) (map-elt result 'modes)
                   (agent-chat--session-config-options candidate)
                   (map-elt result 'configOptions (agent-chat--session-config-options candidate)))
             (agent-chat--restore-fork-settings candidate settings #'restore-title failure))))
         (forked (response)
           (let ((branch (map-elt response 'sessionId)))
             (cond
              ((not (and (stringp branch) (not (string-blank-p branch)) (not (equal branch id))))
               (funcall failure "Agent returned an invalid workspace fork ID"))
              ((not (agent-chat--workspace-response-matches-p response target))
               (funcall failure "Agent forked in a different directory"))
              (t
               (setf (agent-chat--session-id candidate) branch
                     (agent-chat--session-startup candidate) (list :action 'load :id branch :reconnect t))
               (agent-chat--request
                candidate (acp-make-session-load-request :session-id branch :cwd target :mcp-servers [])
                #'loaded failure agent-chat-connect-timeout)))))
         (initialized (response)
           (setf (agent-chat--session-capabilities candidate) (map-elt response 'agentCapabilities)
                 (agent-chat--session-auth-methods candidate) (map-elt response 'authMethods))
           (if (and (equal (map-elt response 'protocolVersion) 1)
                    (agent-chat--fork-supported-p candidate))
               (agent-chat--request
                candidate (acp-make-session-fork-request :session-id id :cwd target)
                #'forked failure agent-chat-connect-timeout)
             (funcall failure "New connection must support session/fork and session/load"))))
      (agent-chat--request candidate (agent-chat--initialize-request candidate)
                           #'initialized failure agent-chat-connect-timeout))))

(defun agent-chat--adopt-workspace-client (old new archive)
  "Commit NEW after a successful workspace fork, retiring OLD."
  (setq agent-chat--workspace-candidate nil)
  (agent-chat--disconnect old)
  (setq agent-chat--session new
        agent-chat--adapter (lambda (request emit) (agent-chat--send new request emit)))
  (agent-chat--session-ready new)
  (agent-chat--set-workspace new (agent-chat--session-cwd new) archive)
  (agent-chat-quota--clear)
  (when (agent-chat--capability new 'quota)
    (agent-chat-quota--start (agent-chat--session-client new))))

(defun agent-chat--set-workspace (session directory archive)
  "Update SESSION's Emacs buffers and confirmed pending prompts to DIRECTORY."
  (setf (agent-chat--session-cwd session) directory)
  (puthash session archive agent-chat--session-archives)
  (setq agent-chat--handoff-view
        (and archive agent-chat--handoff-view
             (cons archive (cdr agent-chat--handoff-view))))
  (agent-chat--archive-flush session)
  (setq default-directory directory agent-chat--render-cache nil
        agent-chat--render-block-cache nil agent-chat--file-image-cache nil)
  (agent-chat--reset-png-file-thumbnails)
  (dolist (buffer (list agent-chat--history-buffer agent-chat--queue-view))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer (setq default-directory directory))))
  (let ((name (agent-chat--workspace-buffer-name agent-chat--label directory agent-chat--scope)))
    (unless (equal name (buffer-name)) (rename-buffer name t)))
  (agent-chat--permission-clear-bypass session)
  (agent-chat--queue-pause "Workspace changed")
  (dolist (entry agent-chat--queue) (setf (plist-get entry :directory) directory))
  (agent-chat--queue-changed))

(defun agent-chat--move-workspace (session target method)
  "Move SESSION to TARGET using METHOD, committing only after confirmation."
  (let* ((old (agent-chat--session-archive session))
         (client (agent-chat--session-client session))
         archive done)
    (if (eq method 'fork)
        (agent-chat-archive-flush old)
      (setq archive (agent-chat-archive-for-workspace
                     old target (agent-chat--session-agent session) agent-chat--scope
                     (agent-chat--session-id session))))
    (setf (agent-chat--session-phase session) 'changing-workspace)
    (agent-chat-prompt-suggestions--clear)
    (agent-chat--refresh-session session)
    (cl-labels
        ((finish (err &optional replacement)
           (when (and (not done) (agent-chat--live-p session)
                      (eq (agent-chat--session-phase session) 'changing-workspace))
             (setq done t)
             (with-current-buffer (agent-chat--session-buffer session)
               (if err
                   (progn
                     (agent-chat--drop-workspace-candidate)
                     (setf (agent-chat--session-phase session)
                           (if (agent-chat--capability session 'workspace) 'ready 'disconnected))
                     (let ((text (format "Workspace change failed: %s" (agent-chat--error-text err))))
                       (agent-chat--notice session text)
                       (agent-chat--queue-schedule)
                       (message "%s" text)))
                 (if replacement
                     (agent-chat--adopt-workspace-client session replacement archive)
                   (setf (agent-chat--session-phase session) 'ready)
                   (agent-chat--set-workspace session target archive))
                 (message "Workspace changed to %s" (abbreviate-file-name target))))))
         (accepted (&optional replacement)
           ;; A branch's archive key must use its new ID, never the source ID.
           (when (and replacement (not done))
             (condition-case err
                 (setq archive (agent-chat-archive-for-workspace
                                old target (agent-chat--session-agent session)
                                agent-chat--scope (agent-chat--session-id replacement)))
               (error (finish (error-message-string err)))))
           (finish nil replacement))
         (failed (reason) (finish (or reason "Agent rejected the change"))))
      (condition-case err
          (if (eq method 'fork)
              ;; A synchronous client may reply inside the request's
              ;; temporary binding of `default-directory'.
              (let ((sending t) branch)
                (agent-chat--fork-workspace
                 session target
                 (lambda (new) (if sending (setq branch new) (accepted new))) #'failed)
                (setq sending nil)
                (when branch (accepted branch)))
            (funcall method client (agent-chat--session-id session) target #'accepted #'failed))
        (quit (failed "Cancelled") (signal (car err) (cdr err)))
        (error (failed (error-message-string err)))))))

(defun agent-chat-change-workspace (&optional directory)
  "Change this idle conversation's working DIRECTORY on the same host.
AGY continues on a new branch in DIRECTORY and leaves the source session
in the original workspace.  Emacs Codex and Magent retain the session ID."
  (interactive)
  (agent-chat--with-conversation
    (let ((session agent-chat--session))
      (agent-chat--require-ready session)
      (when-let* ((reason (agent-chat--workspace-change-blocker)))
        (user-error "%s" reason))
      (let* ((origin (agent-chat--session-cwd session))
             (target (agent-chat--normalize-directory
                      (or directory (read-directory-name "Change workspace to: " origin nil t)))))
        (unless (equal (agent-chat--remote-prefix origin) (agent-chat--remote-prefix target))
          (user-error "The new workspace must be on the same host"))
        (unless (equal (agent-chat--workspace-key origin) (agent-chat--workspace-key target))
          (unless (file-directory-p target) (user-error "Workspace directory does not exist"))
          (when (and agent-chat--queue
                     (not (yes-or-no-p (format "Move %d pending prompts to %s? "
                                              (length agent-chat--queue) (abbreviate-file-name target)))))
            (user-error "Workspace change cancelled"))
          (unless (and (eq agent-chat--session session)
                       (equal (agent-chat--session-cwd session) origin))
            (user-error "The conversation changed while choosing a workspace"))
          (when-let* ((reason (agent-chat--workspace-change-blocker)))
            (user-error "%s" reason))
          (agent-chat--move-workspace session target (agent-chat--capability session 'workspace)))))))

(defun agent-chat--restart-connection (startup)
  "Replace this buffer's connection using the saved load action STARTUP."
  (let ((agent (agent-chat--session-agent agent-chat--session)))
    (agent-chat--disconnect agent-chat--session)
    (setf (agent-chat--state-status agent-chat--state) 'idle)
    (agent-chat--begin-connection agent startup)
    (agent-chat--publish)))

(defun agent-chat-reconnect ()
  "Reconnect to the same session, retaining the draft and pausing the queue.
Retry a failed load by ID.  Use `agent-chat-new' for a new conversation."
  (interactive)
  (agent-chat--with-conversation
    (unless agent-chat--session (user-error "No agent configured"))
    (let ((startup (agent-chat--reconnect-startup agent-chat--session)))
      (unless startup
        (user-error "Cannot restore this session.  Use ? l for saved sessions or ? n for a new one"))
      ;; A dead transport must not prevent explicit recovery.
      (ignore-errors (agent-chat-interrupt))
      (agent-chat--restart-connection startup))))

(defun agent-chat--authentication-available-p ()
  "Whether this conversation currently supports interactive authentication."
  (agent-chat--with-conversation
    (and agent-chat--session
         (agent-chat--live-p agent-chat--session)
         (not (agent-chat--session-id agent-chat--session))
         (memq (agent-chat--session-phase agent-chat--session)
               '(authentication-required failed))
         (length> (agent-chat--session-auth-methods agent-chat--session) 0))))

(defun agent-chat-authenticate ()
  "Authenticate with the agent, then retry the requested session."
  (interactive)
  (agent-chat--with-conversation
    (let* ((session agent-chat--session)
           (methods (and session (agent-chat--session-auth-methods session)))
           (choices (mapcar (lambda (method)
                             (cons (format "%s [%s]" (map-elt method 'name) (map-elt method 'id))
                                   (map-elt method 'id))) (append methods nil))))
      (unless choices
        (when (and session (eq (agent-chat--session-phase session) 'failed))
          (agent-chat--require-ready session))
        (user-error "Agent does not support interactive authentication"))
      (when (agent-chat--session-id session)
        (user-error "This session is already initialized; reconnect to authenticate again"))
      (unless (memq (agent-chat--session-phase session) '(authentication-required failed))
        (user-error "Wait for the current connection or authentication to finish"))
      (when (agent-chat--session-busy session) (user-error "Wait for the current turn"))
      (let ((method (cdr (assoc (completing-read "Authentication: " choices nil t) choices))))
        (setf (agent-chat--session-phase session) 'authenticating)
        (agent-chat--refresh-session session)
        ;; Interactive authentication may take time; do not impose the handshake timeout.
        (agent-chat--request
         session (acp-make-authenticate-request :method-id method)
         (lambda (_response)
           (if (eq (plist-get (agent-chat--session-startup session) :action) 'load)
               (agent-chat--load-startup-session session)
             (agent-chat--new-session session))))))))

(defun agent-chat--permission-menu-children (_children)
  "Build numbered choices from the current permission popup's scope."
  (let* ((scope (transient-scope 'agent-chat--permission-menu))
         (choices (plist-get scope :choices))
         (count (length choices))
         (index 0))
    (transient-parse-suffixes
     'agent-chat--permission-menu
     (append
      (when-let* ((detail (plist-get scope :detail))) (list detail))
      (mapcar
       (lambda (choice)
         (list (agent-chat-request-number-key (cl-incf index) count)
               (car choice) (cdr choice)))
       choices)))))

(transient-define-prefix agent-chat--permission-menu ()
  "Choose a permission action.  Closing the menu makes no decision."
  [:class transient-column
   :description (lambda () (plist-get (transient-scope 'agent-chat--permission-menu) :title))
   :setup-children agent-chat--permission-menu-children]
  [["Menu" ("q" "Close without deciding" transient-quit-one)]])

(defun agent-chat--permission-popup (title choices &optional detail)
  "Show TITLE with labeled command CHOICES and optional literal DETAIL."
  (transient-setup 'agent-chat--permission-menu nil nil
                   :scope (list :title title :choices choices :detail detail)))

(defun agent-chat--permission-decide (session request option-id)
  "Answer REQUEST in SESSION with OPTION-ID, rejecting stale popup actions."
  (unless (agent-chat-request-pending-p session request)
    (user-error "This approval is no longer pending"))
  (with-current-buffer (agent-chat--session-buffer session)
    (agent-chat--respond session (map-elt request 'id) option-id)))

(defun agent-chat--permission-bypass-p (session)
  "Whether the user enabled bypass for this exact live SESSION."
  (and session (agent-chat--live-p session)
       (eq session (buffer-local-value 'agent-chat--permission-bypass-session
                                       (agent-chat--session-buffer session)))))

(defun agent-chat--permission-clear-bypass (session)
  "Clear SESSION's bypass without affecting a replacement connection."
  (when (buffer-live-p (agent-chat--session-buffer session))
    (with-current-buffer (agent-chat--session-buffer session)
      (when (eq session agent-chat--permission-bypass-session)
        (setq agent-chat--permission-bypass-session nil)))))

(defun agent-chat--permission-allow-once (request)
  "Return REQUEST's advertised allow_once option, or nil.
This includes turn-scoped directory grants for explicit approval."
  (seq-find (lambda (option)
              (and (equal (map-elt option 'kind) "allow_once")
                   (stringp (map-elt option 'optionId))
                   (not (string-empty-p (map-elt option 'optionId)))))
            (map-nested-elt request '(params options))))

(defun agent-chat--permission-maybe-bypass (session request)
  "Answer REQUEST if SESSION has bypass enabled; return non-nil on success.
Missing allow_once options stay pending.  Delivery failure disables bypass,
records the failure and leaves the restored request for manual approval."
  (when-let* (((not (agent-chat-selection-p request)))
              ((agent-chat--permission-bypass-p session))
              ((agent-chat--session-busy session))
              ((not (agent-chat--session-cancelling session)))
              ((agent-chat-request-pending-p session request))
              (option (agent-chat--permission-allow-once request))
              ;; Access to another directory always requires an explicit grant.
              ((not (member (map-elt option 'optionId) '("allow-directory-turn" "allow-directory"))))
              ((not (and (equal (map-elt option 'optionId) "turn")
                         (map-elt (agent-chat--session-client session) :acp-tramp-session)))))
    (condition-case err
        (progn
          (agent-chat--permission-decide session request (map-elt option 'optionId))
          t)
      (error
       (agent-chat--permission-clear-bypass session)
       (agent-chat--notice session (format "Session bypass stopped: %s; review pending approvals"
                                           (error-message-string err)))
       nil))))

(defun agent-chat--permission-toggle-bypass (session &optional request)
  "Toggle bypass for SESSION, checking an optional menu REQUEST is current."
  (unless (and session (agent-chat--live-p session))
    (user-error "No active agent session"))
  (when (and request (not (agent-chat-request-pending-p session request)))
    (user-error "This approval is no longer pending"))
  (if (agent-chat--permission-bypass-p session)
      (progn
        (agent-chat--permission-clear-bypass session)
        (agent-chat--refresh-session session)
        (message "Permission prompts restored for this session"))
    (unless (and (eq (agent-chat--session-phase session) 'ready)
                 (not (agent-chat--session-cancelling session)))
      (user-error "Wait for a ready session before enabling bypass"))
    (when (yes-or-no-p (format "Bypass permissions for %s until reconnect (including pending requests)? "
                               (buffer-name (agent-chat--session-buffer session))))
      ;; The confirmation runs a recursive edit; the session/request may have
      ;; finished, disconnected or been replaced while the user was deciding.
      (unless (and (agent-chat--live-p session)
                   (eq (agent-chat--session-phase session) 'ready)
                   (not (agent-chat--session-cancelling session))
                   (or (null request) (agent-chat-request-pending-p session request)))
        (user-error "Session or approval changed; reopen the permission menu"))
      (with-current-buffer (agent-chat--session-buffer session)
        (setq agent-chat--permission-bypass-session session))
      (dolist (entry (copy-sequence (agent-chat--session-requests session)))
        (unless (or (agent-chat-selection-p (cdr entry))
                    (agent-chat--permission-maybe-bypass session (cdr entry)))
          (agent-chat-request-enqueue session (cdr entry))))
      (agent-chat--refresh-session session))))

(defun agent-chat-toggle-permission-bypass ()
  "Toggle this session's permission bypass, confirming before enabling it."
  (interactive)
  (agent-chat--with-conversation
    (agent-chat--permission-toggle-bypass agent-chat--session)))

(defun agent-chat--approval-field (label value &optional full)
  "Format LABEL and VALUE using Transient faces, without truncation if FULL."
  (let* ((prefix (concat label ": "))
         (text (string-clean-whitespace (format "%s" value))))
    (concat (propertize prefix 'face 'transient-heading)
            (propertize
             (if full text
               (truncate-string-to-width
                text (max 1 (- (min 88 (window-body-width)) (length prefix))) nil nil "…"))
             'face 'transient-value))))

(defun agent-chat--approval-heading (session request tool &optional full)
  "Describe SESSION's REQUEST and TOOL in compact fields, or FULL width."
  (let* ((pending (agent-chat--session-requests session))
         (index (cl-position request pending :key #'cdr :test #'eq))
         (input (map-elt tool 'rawInput))
         (input-map (and (or (listp input) (hash-table-p input)) input))
         (command (map-elt input-map 'command))
         (path (map-elt input-map 'path))
         (directory (or (map-elt input-map 'cwd) (agent-chat--session-cwd session)
                        (buffer-local-value 'default-directory (agent-chat--session-buffer session))))
         (label (buffer-local-value 'agent-chat--label (agent-chat--session-buffer session))))
    (concat
     (propertize (format "Permission %s/%d · %s · %s"
                         (if index (1+ index) "–") (length pending)
                         (or label "Agent") (if (equal (map-elt tool 'kind) "other")
                                                (or (map-elt tool 'title) "tool")
                                              (or (map-elt tool 'kind) "tool")))
                 'face 'transient-heading)
     "\n" (agent-chat--approval-field "Dir" (abbreviate-file-name directory) full)
     "\n" (cond
             ((and (or (listp command) (vectorp command)) command
                   (seq-every-p #'stringp command))
              (agent-chat--approval-field "Cmd" (string-join (append command nil) " ") full))
             ((stringp command) (agent-chat--approval-field "Cmd" command full))
             ((stringp path) (agent-chat--approval-field "Path" path full))
             (t (agent-chat--approval-field "Tool" (or (map-elt tool 'title) "N/A") full))))))

(defun agent-chat--approval-responses (session request)
  "Build suffixes for REQUEST's advertised options in SESSION.
Shortcut keys follow option kinds; responses always carry the exact option ID."
  (let* ((options (append (map-nested-elt request '(params options)) nil))
         (count (length options))
         (index 0) used)
    (mapcar
     (lambda (option)
       (let* ((id (map-elt option 'optionId))
              (key (cdr (assoc (map-elt option 'kind)
                               '(("allow_once" . "y") ("allow_always" . "a")
                                 ("reject_once" . "d") ("reject_always" . "X"))))))
         (cl-incf index)
         (when (or (null key) (member key used))
           (setq key (concat "o " (agent-chat-request-number-key index count))))
         (push key used)
         (list key (or (map-elt option 'name) id)
               (lambda () (interactive)
                 (agent-chat-request-require-context session)
                 (agent-chat--permission-decide session request id)))))
     options)))

(defun agent-chat--approval-inspect (session request tool)
  "Show full REQUEST and TOOL details without deciding SESSION's approval."
  (agent-chat-request-inspect
   session request
   (format "*Agent Chat Approval: %s %s*"
           (buffer-name (agent-chat--session-buffer session)) (map-elt request 'id))
   (concat (agent-chat--approval-heading session request tool t)
           "\n\n" (or (map-elt tool 'title) "Tool")
           "\n\n" (agent-chat--tool-detail tool))))

(defun agent-chat--approval-menu-content (session request)
  "Return the permission actions and details for REQUEST in SESSION."
  (let* ((tool (map-nested-elt request '(params toolCall)))
         (tool (or (alist-get (map-elt tool 'toolCallId) (agent-chat--session-tools session)
                              nil nil #'equal) tool)))
    (list :heading (agent-chat--approval-heading session request tool)
          :respond
          (append (agent-chat--approval-responses session request)
                  (when (or (agent-chat--permission-bypass-p session)
                            (agent-chat--permission-allow-once request))
                    (list (list "!" (if (agent-chat--permission-bypass-p session)
                                        "Restore prompts" "Bypass session")
                                (lambda () (interactive)
                                  (agent-chat-request-require-context session)
                                  (agent-chat--permission-toggle-bypass session request)))))
                  (list (list "x" "Cancel request"
                              (lambda () (interactive)
                                (agent-chat-request-require-context session)
                                (agent-chat--permission-decide session request nil)))))
          :inspect (list (list "v" "View details / diff"
                               (lambda () (interactive)
                                 (agent-chat--approval-inspect session request tool)))))))

(defun agent-chat--display-text-choice (owner question)
  "Hide QUESTION in OWNER's transcript while its reply menu is visible."
  (with-current-buffer owner
    (unless (eq agent-chat--visible-text-choice question)
      (setq agent-chat--visible-text-choice question)
      (cl-labels ((restore ()
                    (remove-hook 'transient-exit-hook #'restore)
                    (when (buffer-live-p owner)
                      (with-current-buffer owner
                        (setq agent-chat--visible-text-choice nil)
                        (agent-chat--flush-render)))))
        (add-hook 'transient-exit-hook #'restore))
      (agent-chat--flush-render))))

(defun agent-chat--selection-menu-content (session question)
  "Build the choice and reply actions for QUESTION in SESSION."
  (let* ((pending (agent-chat--session-requests session))
         (id (car (rassq question pending)))
         (local (eq id 'text-choice))
         (owner (agent-chat--session-buffer session))
         (heading (format "%s %d/%d  %s"
                          (if local "Reply" "Question")
                          (1+ (cl-position question pending :key #'cdr :test #'eq))
                          (length pending) (buffer-local-value 'agent-chat--label owner))))
    (cl-labels ((submit-label ()
                  (cond ((not local) "Submit")
                        ((agent-chat-selection-ready-p question)
                         (format "Send “%s”" (alist-get 'reply (agent-chat-selection-content question))))
                        (t "Send reply")))
                (answer (action)
                  (agent-chat-request-check session question)
                  (with-current-buffer owner
                    (when (and action
                               (or (agent-chat--session-cancelling session)
                                   (if local
                                       (or agent-chat--queue (agent-chat--session-busy session))
                                     (not (agent-chat--session-busy session)))))
                      (user-error "The conversation has changed"))
                    (agent-chat--respond session id action))))
      (list :heading (concat (propertize heading 'face 'transient-heading) "\n"
                             (truncate-string-to-width (agent-chat-selection-message question)
                                                       (window-body-width) nil nil "…"))
            :on-display (when local (lambda () (agent-chat--display-text-choice owner question)))
            :choices (agent-chat-selection-choices session question)
            :respond (append
                      (list (list "RET" (lambda () (interactive) (answer 'accept))
                                  :description #'submit-label
                                  :inapt-if-not (lambda () (agent-chat-selection-ready-p question))))
                      (unless local
                        (list (list "d" "Decline" (lambda () (interactive) (answer 'decline)))))
                      (list (list "x" (if local "Dismiss" "Cancel request")
                                  (lambda () (interactive) (answer nil)))))
            :inspect (list (list "v" "View choices"
                                 (lambda () (interactive)
                                   (agent-chat-request-inspect
                                    session question
                                    (format "*Agent Chat Question: %s %s*" (buffer-name owner) id)
                                    (agent-chat-selection-details question)))))))))

(defun agent-chat--request-menu-content (session request)
  "Build the popup for SESSION's pending REQUEST."
  (if (agent-chat-selection-p request)
      (agent-chat--selection-menu-content session request)
    (agent-chat--approval-menu-content session request)))

(defun agent-chat-requests ()
  "Inspect and answer pending questions and approvals in arrival order.
Closing the popup leaves requests pending.  Cancellation is explicit."
  (interactive)
  (agent-chat--with-conversation
    (let* ((session agent-chat--session)
           (pending (and session (agent-chat--session-requests session))))
      (unless pending (user-error "No pending requests"))
      (agent-chat-request-show session (cdar pending)))))

(defalias 'agent-chat-permissions #'agent-chat-requests)

(defun agent-chat-insert-file (file)
  "Insert a reference to FILE into the native prompt."
  (interactive
   (let ((default-directory
          (buffer-local-value 'default-directory (agent-chat--require-conversation))))
     (list (read-file-name "File: " default-directory nil t))))
  (setq file (expand-file-name
              file (buffer-local-value 'default-directory (agent-chat--require-conversation))))
  (agent-chat-focus-prompt)
  (insert (agent-chat--file-reference file default-directory nil nil
                                     (eq agent-chat--scope 'host)) " "))

(defconst agent-chat--local-commands
  '(("help" "Open conversation actions" agent-chat-help)
    ("new" "Start a new conversation" agent-chat-new)
    ("fork" "Fork the current conversation" agent-chat-fork)
    ("load" "Select or load a saved session" agent-chat-load-session "[SESSION-ID]")
    ("sessions" "Open a saved project session" agent-chat-open-history)
    ("model" "Choose the model" agent-chat-set-model)
    ("permissions" "Choose the agent permission mode" agent-chat-set-permission-mode)
    ("settings" "Choose an agent setting" agent-chat-set-option)
    ("quota" "Show account quota" agent-chat-quota-show)
    ("skill" "Insert an available skill" agent-chat-insert-skill)
    ("mention" "Insert a file reference" agent-chat-insert-file)
    ("approvals" "Answer a pending request" agent-chat-requests)
    ("interrupt" "Interrupt the active turn" agent-chat-interrupt)
    ("continue" "Continue the interrupted task" agent-chat-continue)
    ("queue" "Manage queued prompts" agent-chat-queue)
    ("reconnect" "Reconnect to the same session" agent-chat-reconnect)
    ("login" "Authenticate with the agent" agent-chat-authenticate))
  "Local slash commands as (NAME DESCRIPTION INTERACTIVE-FUNCTION [ARG-HINT]).
Commands with ARG-HINT accept the remaining text as one string argument.
An agent-advertised command with the same name takes precedence.")

(defun agent-chat--commands ()
  "Return the current agent and local command catalog, deduplicated by name."
  (let (commands)
    (seq-doseq (command (and agent-chat--session
                            (agent-chat--session-commands agent-chat--session)))
      (let ((name (map-elt command 'name)))
        (when (and (stringp name)
                   (string-match-p "\\`[^/[:space:]]+\\'" name)
                   (not (assoc name commands)))
          (push (cons name `((description . ,(map-elt command 'description))
                             (input . ,(map-elt command 'input)))) commands))))
    (dolist (entry agent-chat--local-commands)
      (unless (assoc (car entry) commands)
        (push (cons (car entry) `((description . ,(nth 1 entry))
                                 (local . ,(nth 2 entry))
                                 ,@(when-let* ((hint (nth 3 entry)))
                                     `((input . ((hint . ,hint))))))) commands)))
    (nreverse commands)))

(defun agent-chat--slash-completion-bounds ()
  "Return completion bounds for a slash command at point in a draft.
A slash can start completion beside other text.  Another slash in the
same token indicates a path or URL."
  (let ((token-chars "^/[:space:]()[]{}<>\"'"))
    (save-excursion
      (skip-chars-backward token-chars)
      (when (eq (char-before) ?/)
        (let ((start (1- (point))))
          (unless (save-excursion
                    (goto-char start)
                    (skip-chars-backward token-chars)
                    (eq (char-before) ?/))
            (skip-chars-forward token-chars)
            (unless (eq (char-after) ?/)
              (list start (point) 'command))))))))

(defun agent-chat--completion-bounds ()
  "Return (START END KIND) for a slash command or skill at point.
Dollar skill mentions start after whitespace or an opening delimiter."
  (when (derived-mode-p 'agent-chat-prompt-mode)
    (or (agent-chat--slash-completion-bounds)
        (save-excursion
          (skip-chars-backward "[:alnum:]_:.+-")
          (when (eq (char-before) ?$)
            (backward-char)
            (when (or (bobp) (memq (char-before) '(?\s ?\t ?\n ?\( ?\[ ?\{ ?\" ?')))
              (let ((start (point)))
                (forward-char)
                (skip-chars-forward "[:alnum:]_:.+-")
                (list start (point) 'skill))))))))

(defun agent-chat--command-annotation (command)
  "Describe COMMAND for completion, including any argument hint."
  (let ((description (map-elt command 'description))
        (hint (map-nested-elt command '(input hint))))
    (concat "  " (if (map-elt command 'local) "[local] " "")
            (replace-regexp-in-string "[[:space:]]+" " "
                                      (if (stringp description) description ""))
            (when (and (stringp hint) (not (string-empty-p hint)))
              (concat " · " (replace-regexp-in-string "[[:space:]]+" " " hint))))))

(defun agent-chat--complete-command ()
  "Complete commands after / and advertised skills only after $."
  (when-let* ((bounds (agent-chat--completion-bounds)))
    (let* ((skillp (eq (nth 2 bounds) 'skill))
           (commands (cl-loop for (name . command) in (agent-chat--commands)
                              when (and (eq skillp (string-prefix-p "$" name))
                                        (agent-chat--action-available-p (map-elt command 'local)))
                              collect (cons (if skillp name (concat "/" name)) command))))
      (when commands
        (list (car bounds) (cadr bounds) (mapcar #'car commands)
              :exclusive 'no :company-prefix-length t
              :annotation-function
              (lambda (name) (agent-chat--command-annotation (cdr (assoc name commands))))
              :exit-function
              (lambda (_name status)
                (when (and (eq status 'finished)
                           (not (memq (char-after) '(?\s ?\t ?\n))))
                  (insert " "))))))))

(defun agent-chat--trigger-completion ()
  "Offer candidates when a slash or dollar sign begins a completion."
  (when (and agent-chat-completion-auto
             (memq (char-before) '(?/ ?$))
             (agent-chat--complete-command))
    (completion-at-point)))

(defconst agent-chat--reference-line-regexp
  (rx-let ((reference
            (seq "@" (or (seq "\"" (+ (or (seq "\\" (not (in "\n")))
                                         (not (in "\"\\\n"))))
                              "\"")
                         (+ (not (in " \t\n\"")))))))
    (rx reference (* (+ (in " \t")) reference) (* (in " \t"))
        (or "\n" string-end)))
  "Match a line containing only bare or quoted file references.")

(defun agent-chat--draft-command (draft)
  "Return (NAME START ARGS LINE END) for a leading slash command in DRAFT.
START and ARGS are its token and argument offsets.  LINE and END bound
the command line when file references precede it.  Otherwise LINE is
nil and END is the end of DRAFT."
  (save-match-data
    (let ((start (string-match "[^ \t\n]" draft))
          references)
      (while (and start (eq (aref draft start) ?@)
                  (string-match agent-chat--reference-line-regexp draft start)
                  (= (match-beginning 0) start))
        (setq references t
              start (string-match "[^ \t\n]" draft (match-end 0))))
      (when (and start (eq (aref draft start) ?/)
                 (string-match (rx "/" (group (+ (not (in " \t\n/"))))
                                   (or (in " \t\n") string-end))
                               draft start)
                 (= (match-beginning 0) start))
        (let* ((name (match-string 1 draft))
               (arguments (match-end 1))
               (line (when references (1+ (cl-position ?\n draft :end start :from-end t))))
               (end (or (and references (string-search "\n" draft arguments))
                        (length draft))))
          (list name start arguments line end))))))

(defun agent-chat--dispatch-command (draft)
  "Run a recognized local command in DRAFT, returning non-nil if handled.
Consume its command line when file references precede it.  Keep the draft
if the action fails or is quit."
  (when-let* ((invocation (agent-chat--draft-command draft)))
    (cl-destructuring-bind (name _start args line end) invocation
      (let* ((arguments (string-trim (substring draft args end)))
             (command (cdr (assoc name (agent-chat--commands))))
             (handler (map-elt command 'local)))
        (when handler
          (unless (or (string-empty-p arguments) (map-elt command 'input))
            (user-error "Local command /%s takes no arguments" name))
          (let ((buffer (current-buffer)))
            (atomic-change-group
              (if line
                  (let ((start (+ (point-min) line)))
                    (delete-region start (+ (point-min) (min (length draft) (1+ end))))
                    (goto-char start))
                (delete-region (point-min) (point-max)))
              (if (string-empty-p arguments) (call-interactively handler)
                (funcall handler arguments)))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer (agent-chat--redraw))))
          t)))))

(defun agent-chat--prompt-for-agent (draft)
  "Prepare DRAFT so a slash command after file references starts the prompt."
  (if-let* ((invocation (agent-chat--draft-command draft))
            (line (nth 3 invocation))
            (command (cdr (assoc (car invocation) (agent-chat--commands))))
            ((not (map-elt command 'local))))
      (cl-destructuring-bind (_name start _args _line end) invocation
        (concat (string-trim-right (substring draft start end)) "\n\n"
                (string-trim-right (substring draft 0 line)) (substring draft end)))
    (agent-chat--skill-prompt draft)))

(defun agent-chat--skill-prompt (draft)
  "Translate a leading advertised dollar skill in DRAFT to ACP /$ syntax."
  (let* ((matched (string-match "\\`[ \t\n]*\\(\\$[^ \t\n]+\\)" draft))
         (name (and matched (match-string 1 draft)))
         (start (and matched (match-beginning 1))))
    (if (and name (assoc name (agent-chat--commands)))
        (concat (substring draft 0 start) "/" (substring draft start))
      draft)))

(defun agent-chat-insert-skill ()
  "Pick an agent-advertised skill and insert its dollar mention."
  (interactive)
  (agent-chat--require-conversation)
  (agent-chat-focus-prompt)
  (let* ((commands (cl-remove-if-not (lambda (entry) (string-prefix-p "$" (car entry)))
                                     (agent-chat--commands)))
         (completion-extra-properties
          (list :annotation-function
                (lambda (name) (agent-chat--command-annotation (cdr (assoc name commands)))))))
    (unless commands (user-error "Agent has not advertised any skills"))
    (insert (completing-read "Skill: " commands nil t) " ")))

(defun agent-chat-set-model ()
  "Choose an agent-advertised model."
  (interactive)
  (agent-chat-set-option "model"))

(defun agent-chat-set-permission-mode ()
  "Choose the agent's advertised permission mode in a Transient popup."
  (interactive)
  (agent-chat-set-option "mode"))

(defun agent-chat--legacy-options (session)
  "Adapt SESSION's legacy model/mode catalogs to select options.
Symbol IDs distinguish these options from string config IDs.  A modern
config option takes precedence over the legacy catalog for its category."
  (cl-loop
   for (id name data current available value-key)
   in (list (list 'model "Model" (agent-chat--session-model session)
                  'currentModelId 'availableModels 'modelId)
            (list 'mode "Permission mode" (agent-chat--session-mode session)
                  'currentModeId 'availableModes 'id))
   for category = (symbol-name id)
   for values = (map-elt data available)
   when (and (> (length values) 0)
             (not (seq-find (lambda (option)
                             (equal (map-elt option 'category) category))
                           (agent-chat--session-config-options session))))
   collect `((id . ,id) (name . ,name) (type . "select") (category . ,category)
             (currentValue . ,(map-elt data current))
             (options . ,(mapcar (lambda (item)
                                  `((name . ,(or (map-elt item 'name)
                                                 (map-elt item value-key)))
                                    (value . ,(map-elt item value-key))))
                                (append values nil))))))

(defun agent-chat--session-options (session &optional category)
  "Return SESSION's advertised select options, optionally for CATEGORY.
This read-only catalog is also available while a turn is running."
  (seq-filter (lambda (option)
                (and (equal (map-elt option 'type) "select")
                     (or (null category) (equal (map-elt option 'category) category))))
              (append (agent-chat--session-config-options session)
                      (agent-chat--legacy-options session))))

(defun agent-chat--selectable-options (session &optional category phase)
  "Return SESSION's selectable settings for CATEGORY, checking its PHASE.
PHASE defaults to ready; fork initialization explicitly uses connecting."
  (unless (and session (or (agent-chat--live-p session)
                           (and (eq phase 'connecting)
                                (agent-chat--workspace-candidate-p session))))
    (user-error "No active agent session"))
  (unless (eq (agent-chat--session-phase session) (or phase 'ready))
    (user-error "Agent is not ready"))
  (when (agent-chat--session-busy session) (user-error "Wait for the current turn"))
  (agent-chat--session-options session category))

(defun agent-chat--option-values (option)
  "Flatten OPTION's advertised value groups without changing their order."
  (mapcan (lambda (item)
            (if (map-elt item 'options)
                (append (map-elt item 'options) nil) (list item)))
          (append (map-elt option 'options) nil)))

(defun agent-chat--set-option-value (session id value &optional after-set on-failure phase)
  "Set SESSION's option ID to VALUE only if it is still available.
Call AFTER-SET with no arguments after accepting the updated settings.
ON-FAILURE, if provided, receives the protocol error instead of a notice.
PHASE is the required session phase, defaulting to ready."
  (let ((option (seq-find (lambda (item) (equal (map-elt item 'id) id))
                          (agent-chat--selectable-options session nil phase))))
    (unless (and option (seq-find (lambda (item) (equal (map-elt item 'value) value))
                                  (agent-chat--option-values option)))
      (user-error "This setting value is no longer available"))
    (with-current-buffer (agent-chat--session-buffer session)
      (agent-chat--request
       session (pcase id
                 ('model (acp-make-session-set-model-request
                          :session-id (agent-chat--session-id session) :model-id value))
                 ('mode (acp-make-session-set-mode-request
                         :session-id (agent-chat--session-id session) :mode-id value))
                 (_ (acp-make-session-set-config-option-request
                     :session-id (agent-chat--session-id session) :config-id id :value value)))
       (lambda (response)
         (pcase id
           ('model (setf (alist-get 'currentModelId (agent-chat--session-model session)) value))
           ('mode (setf (alist-get 'currentModeId (agent-chat--session-mode session)) value))
           (_ (when (map-contains-key response 'configOptions)
                (setf (agent-chat--session-config-options session) (map-elt response 'configOptions)))))
         (agent-chat--refresh-session session)
         (when after-set (funcall after-set)))
       (or on-failure (lambda (err) (agent-chat--notice session (agent-chat--error-text err))))
       agent-chat-connect-timeout))))

(defun agent-chat--choose-model-effort (session id value)
  "Offer effort after SESSION successfully selected model ID's VALUE.
Ignore a superseded selection, a closed session, or a newly started turn."
  (when (and (agent-chat--live-p session)
             (eq (agent-chat--session-phase session) 'ready)
             (not (agent-chat--session-busy session)))
    (with-current-buffer (agent-chat--session-buffer session)
      (let* ((options (agent-chat--selectable-options session))
             (model (seq-find (lambda (option) (equal (map-elt option 'id) id)) options))
             (effort (seq-find (lambda (option)
                                 (equal (map-elt option 'category) "thought_level")) options)))
        (when (and (equal (map-elt model 'currentValue) value)
                   effort (agent-chat--option-values effort))
          (if (or (active-minibuffer-window)
                  (not (eq (window-buffer (selected-window)) (current-buffer))))
              (message "Model changed; choose Effort with C-c RET")
            (condition-case nil
                (agent-chat--choose-option-value session effort)
              (quit (message "Model changed; keeping effort %s"
                             (map-elt effort 'currentValue))))))))))

(defun agent-chat--choose-option-value (session option)
  "Choose a value for SESSION's OPTION, using Transient for permission modes."
  (let ((values (agent-chat--option-values option))
        (id (map-elt option 'id)))
    (unless values (user-error "Agent has not advertised values for this setting"))
    (if (equal (map-elt option 'category) "mode")
        (agent-chat--permission-popup
         (format "Permissions · %s" (map-elt option 'name))
         (mapcar
          (lambda (item)
            (let ((value (map-elt item 'value)))
              (cons (concat (map-elt item 'name)
                            (when (equal value (map-elt option 'currentValue)) " [current]"))
                    (lambda () (interactive)
                      (agent-chat--set-option-value session id value)))))
          values))
      (let* ((choices (mapcar (lambda (item) (cons (map-elt item 'name) (map-elt item 'value)))
                             values))
             (effortp (equal (map-elt option 'category) "thought_level"))
             (current (car (rassoc (map-elt option 'currentValue) choices)))
             (value (cdr (assoc (completing-read (if effortp "Effort: " "Value: ")
                                                choices nil t nil nil current) choices))))
        (agent-chat--set-option-value
         session id value
         (when (equal (map-elt option 'category) "model")
           (lambda ()
             ;; Leave the response dispatcher before entering another minibuffer.
             (run-at-time 0 nil #'agent-chat--choose-model-effort session id value))))))))

(defun agent-chat-set-option (&optional category)
  "Set an agent-advertised select option, optionally limited to CATEGORY."
  (interactive)
  (agent-chat--with-conversation
    (let* ((session agent-chat--session)
           (options (agent-chat--selectable-options session category))
           (choices (mapcar (lambda (option) (cons (map-elt option 'name) option))
                            options)))
      (unless choices (user-error "Agent has not advertised selectable settings"))
      (if (and (equal category "mode") (not (length= choices 1)))
          (agent-chat--permission-popup
           "Permission settings"
           (mapcar (lambda (choice)
                     (cons (car choice)
                           (lambda () (interactive)
                             (agent-chat--choose-option-value session (cdr choice)))))
                   choices))
        (agent-chat--choose-option-value
         session (if (and category (length= choices 1)) (cdar choices)
                   (cdr (assoc (completing-read "Setting: " choices nil t) choices))))))))

(defun agent-chat--help-setting-available-p (&optional category)
  "Whether this conversation can change a setting in CATEGORY."
  (agent-chat--with-conversation
    (let ((session agent-chat--session))
      (and session (agent-chat--live-p session)
           (eq (agent-chat--session-phase session) 'ready)
           (not (agent-chat--session-busy session))
           (seq-some #'agent-chat--option-values
                     (agent-chat--session-options session category))))))

(defun agent-chat--action-available-p (action)
  "Check ACTION in its owning buffer without changing slash dispatch.
Explicitly typed unavailable commands must still fail locally."
  (let ((session agent-chat--session))
    (pcase action
      ('agent-chat-fork
       (and session (agent-chat--live-p session) (agent-chat--fork-supported-p session)
            (if (eq (agent-chat--session-phase session) 'ready)
                (agent-chat--session-id session)
              (agent-chat--retry-load-startup session))))
      ((or 'agent-chat-load-session 'agent-chat-open-history)
       (or (agent-chat--restore-method session)
           (and session (memq (agent-chat--session-phase session) '(failed disconnected)))))
      ('agent-chat-rename-session
       (when-let* ((method (agent-chat--capability session 'rename)))
         (and (agent-chat--live-p session) (agent-chat--session-id session)
              (eq (agent-chat--session-phase session) 'ready)
              (not (eq session agent-chat--rename-pending))
              (not (and (eq method 'command) (agent-chat--session-busy session))))))
      ('agent-chat-toggle-history-recording
       (and session (agent-chat--live-p session) (eq (agent-chat--session-phase session) 'ready)
            (not (agent-chat--session-busy session))
            (not (file-remote-p (agent-chat--session-cwd session)))))
      ('agent-chat-fork-to-agent
       (and (agent-chat--handoff-ready-p) (not agent-chat--handoff-pending)
            (agent-chat--handoff-targets session)))
      ('agent-chat-quota-show (or agent-chat-quota--client agent-chat-quota--buckets))
      ('agent-chat-reconnect (agent-chat--reconnect-startup session))
      ('agent-chat-insert-skill
       (and session (seq-some (lambda (cmd) (string-prefix-p "$" (or (map-elt cmd 'name) "")))
                              (agent-chat--session-commands session))))
      ('agent-chat-authenticate (agent-chat--authentication-available-p))
      ('agent-chat-set-model (agent-chat--help-setting-available-p "model"))
      ('agent-chat-set-permission-mode (agent-chat--help-setting-available-p "mode"))
      ('agent-chat-set-option (agent-chat--help-setting-available-p))
      ('agent-chat-continue (agent-chat--continue-ready-p))
      ('agent-chat-requests (and session (agent-chat--session-requests session)))
      (_ t))))

(defun agent-chat--capability-rows (session)
  "Explain SESSION's negotiated features and live action gates in its owner.
Return (LABEL STATUS DETAIL) rows.  Never start a request to test a feature."
  (let* ((client (agent-chat--session-client session))
         (remote (file-remote-p (agent-chat--session-cwd session)))
         (busy (agent-chat--session-busy session))
         (archive (agent-chat--session-archive session))
         (activity (gethash session agent-chat--activities))
         (tasks (agent-chat--stoppable-tasks session))
         rows)
    (cl-labels
        ((cap (feature) (agent-chat--capability session feature))
         (row (label status detail) (push (list label status detail) rows))
         (available (label detail) (row label "Available" detail))
         (blocked (label detail) (row label "Blocked" detail))
         (missing (label detail) (row label "Not advertised" detail))
         (adapter (label detail) (row label "No adapter" detail)))
      (if (cap 'list) (available "List sessions" "session/list")
        (missing "List sessions" "No session/list"))
      (pcase (agent-chat--restore-method session)
        ('load (available "Restore" "session/load with history replay"))
        ('resume (available "Restore" "session/resume without replay"))
        (_ (missing "Restore" "No session/load or session/resume")))
      (cond ((not (cap 'fork)) (missing "Fork" "Needs session/fork and session/load"))
            ((agent-chat--action-available-p 'agent-chat-fork) (available "Fork" "New session"))
            (t (blocked "Fork" "Wait for a session ID")))
      (let ((method (cap 'rename)))
        (cond ((not method) (missing "Rename" "No title API or /rename command"))
              ((not (agent-chat--action-available-p 'agent-chat-rename-session))
               (blocked "Rename" (if (eq session agent-chat--rename-pending)
                                     "A rename is pending" "Requires an idle session")))
              (t (available "Rename" (pcase method ('command "/rename while idle")
                                            ('bridge "Client operation") (_ "session/set_title"))))))
      (let* ((move (cap 'workspace))
             (reason (and move (agent-chat--workspace-change-blocker))))
        (cond ((and (not move) (map-elt client :workspace-forker))
               (missing "Change workspace" "Needs session/fork and session/load"))
              ((not move) (adapter "Change workspace" "No workspace operation"))
              (reason (blocked "Change workspace" reason))
              (t (available "Change workspace" (if (eq move 'fork) "New session ID" "Same session ID")))))
      (if (cap 'image) (available "Images" "ACP image input, model support may vary")
        (missing "Images" "No ACP image input"))
      (let ((method (cap 'steer-method)))
        (cond ((not method) (adapter "Steer" "No active-turn input operation"))
              ((agent-chat--session-cancelling session) (blocked "Steer" "Cancelling the turn"))
              ((agent-chat--queue-steering-p) (blocked "Steer" "Waiting for the previous Steer"))
              ((not busy) (blocked "Steer" "Requires an active turn"))
              ((not (agent-chat--queue-steer-ready-p)) (blocked "Steer" "Client cannot accept input now"))
              ((not agent-chat--queue) (blocked "Steer" "Queue a prompt first"))
              (t (available "Steer" (if (eq method 'prompt) "Second session/prompt" "Client operation")))))
      (cond ((agent-chat--action-available-p 'agent-chat-quota-show)
             (available "Quota" (if agent-chat-quota--client "Account reader" "Cached quota")))
            ((cap 'quota) (blocked "Quota" "Reader not active"))
            (t (adapter "Quota" "No account reader for this connection")))
      (cond ((not (cap 'suggest)) (adapter "Suggestions" "No prompt sampler"))
            ((not agent-chat-prompt-suggestions)
             (row "Suggestions" "Disabled" "Enable agent-chat-prompt-suggestions"))
            ((not (agent-chat-prompt-suggestions--eligible-p session))
             (blocked "Suggestions" "Requires an idle turn, empty queue and empty draft"))
            (t (available "Suggestions" "After an eligible turn, uses an extra model request")))
      (cond ((not (cap 'watch)) (adapter "Background terminals" "No background monitor"))
            ((not (and activity (agent-chat--activity-watching activity)))
             (blocked "Background terminals" "Monitor not active for this session"))
            (t (available "Background terminals" (if (cap 'stop-terminal) "Watch and stop" "Watch only"))))
      (let ((children (and activity (agent-chat--activity-children activity))))
        (if children
            (available "Subagents" (format "%d observed, %d independently stoppable"
                                           (length children) (cl-count 'subagent tasks :key #'cadr)))
          (row "Subagents" "Not observed" "Waiting for subagent updates")))
      (dolist (entry '(("Model" "model") ("Effort" "thought_level") ("Permission mode" "mode")))
        (let ((label (car entry)) (category (cadr entry)))
          (cond ((agent-chat--help-setting-available-p category) (available label "Selectable"))
                ((seq-some #'agent-chat--option-values (agent-chat--session-options session category))
                 (blocked label "Wait for the turn to finish"))
                (t (missing label "No selectable options")))))
      (if (agent-chat--action-available-p 'agent-chat-insert-skill)
          (available "Skills" "Session advertises $ commands")
        (missing "Skills" "No $ commands"))
      (cond (remote (row "Recording" "Local only" "TRAMP workspace")
                    (row "Handoff" "Local only" "TRAMP workspace"))
            (t
             (cond ((and archive (agent-chat-archive-error archive))
                    (blocked "Recording" "Archive write failed"))
                   ((if archive (agent-chat-archive-recording archive) agent-chat-record-history)
                    (available "Recording" "Enabled in this workspace"))
                   (t (row "Recording" "Disabled" "Use ? H between turns")))
             (cond ((agent-chat--action-available-p 'agent-chat-fork-to-agent)
                    (available "Handoff" "Current workspace by default"))
                   ((or agent-chat--handoff-pending (not (agent-chat--handoff-ready-p)))
                    (blocked "Handoff" "Finish the turn, approvals, queue and any pending handoff"))
                   (t (blocked "Handoff" "No other local agent can read handoffs")))))
      (nreverse rows))))

(defun agent-chat--capabilities-report ()
  "Return a point-in-time report for the conversation in this buffer."
  (let* ((session (or agent-chat--session (user-error "No ACP session")))
         (client (agent-chat--session-client session))
         (phase (agent-chat--session-phase session))
         (agent (agent-chat--session-agent session))
         (name (or (plist-get (alist-get agent agent-chat-agents) :name) (symbol-name agent))))
    (concat
     (propertize "Agent Chat capabilities" 'face 'bold)
     (format "\n\n%s   |   %s   |   %s   |   %s\n\n"
             (agent-chat--session-title-label name)
             (cond ((map-elt client :codex-acp-state) "Emacs Codex")
                   ((map-elt client :magent-local-control-plane) "Magent")
                   ((map-elt client :acp-tramp-session) "TRAMP adapter")
                   (t "ACP"))
             (if (file-remote-p (agent-chat--session-cwd session)) "TRAMP" "Local")
             (if (and (eq phase 'ready) (agent-chat--session-busy session)) "running" phase))
     (if (and (eq phase 'ready) (agent-chat--live-p session))
         (mapconcat
          (pcase-lambda (`(,label ,status ,detail))
            (format "%-22s %-16s %s" label
                    (propertize status 'face (pcase status ("Available" 'success)
                                               ("Blocked" 'warning) (_ 'shadow)))
                    (agent-chat--session-title-label detail)))
          (agent-chat--capability-rows session) "\n")
       "No ready connection. Refresh after connecting to check negotiated capabilities.")
     "\n\ng  Refresh     q  Close\n")))

;;;###autoload
(defun agent-chat-describe-capabilities ()
  "Show this connection's capabilities and explain unavailable actions."
  (interactive)
  (agent-chat--with-conversation
    (let ((owner (current-buffer))
          (report (get-buffer-create "*Agent Chat Capabilities*")))
      (with-current-buffer report
        (special-mode)
        (setq-local revert-buffer-function
                    (lambda (&rest _)
                      (let ((inhibit-read-only t)
                            (text (if (buffer-live-p owner)
                                      (with-current-buffer owner (agent-chat--capabilities-report))
                                    "The source conversation has closed.\n")))
                        (erase-buffer)
                        (insert text)
                        (goto-char (point-min))
                        (set-buffer-modified-p nil))))
        (funcall revert-buffer-function))
      (pop-to-buffer report '((display-buffer-reuse-window display-buffer-in-side-window)
                              (side . bottom) (window-height . 0.4))))))

(transient-define-prefix agent-chat-help ()
  "Conversation actions for the current standalone ACP session."
  [["Conversation"
    ("RET" "Send / queue" agent-chat-submit)
    ("C" "Interrupt" agent-chat-interrupt)
    ("k" "Stop one task" agent-chat-stop-task
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--stoppable-tasks agent-chat--session))))
    ("c" "Continue interrupted task" agent-chat-continue
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--continue-ready-p))))
    ("@" "Insert file" agent-chat-insert-file)
    ("y" "Insert suggested prompt" agent-chat-insert-prompt-suggestion
     :if (lambda () (agent-chat--with-conversation
                     (agent-chat-prompt-suggestions--current))))
    ("$" "Insert skill" agent-chat-insert-skill
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-insert-skill))))
    ("e" "Annotate reply" agent-chat-edit-note
     :if (lambda () (derived-mode-p 'agent-chat-view-mode)))
    ("i" "Paste image" agent-chat-paste-image :inapt-if-not display-graphic-p)
    ("z" "Process details" agent-chat-toggle-details
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (and agent-chat--state
                                    (seq-some (lambda (entry)
                                                (memq (plist-get entry :role) '(reasoning tool subagent)))
                                              (agent-chat--visible-history))))))]
   ["Sessions"
    ("n" "New conversation" agent-chat-new)
    ("f" "Fork conversation" agent-chat-fork
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-fork))))
    ("F" "Fork to agent" agent-chat-fork-to-agent
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-fork-to-agent))))
    ("l" "Open saved / ID" agent-chat-load-session
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-load-session))))
    ("N" "Rename session" agent-chat-rename-session
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-rename-session))))
    ("w" "Change workspace" agent-chat-change-workspace
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--workspace-change-ready-p))))]
   ["Input queue"
    ("Q" (lambda () (agent-chat--with-conversation
                      (format "Queued: %d%s" (length agent-chat--queue)
                              (if agent-chat--queue-paused " (paused)" ""))))
     agent-chat-queue)
    ("s" "Steer / send next" agent-chat-queue-steer-next
     :if (lambda () (agent-chat--with-conversation agent-chat--queue))
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (or (agent-chat--queue-ready-p t)
                                   (agent-chat--queue-steer-ready-p)))))]
   ["Settings / connection"
    ("D" "Describe capabilities" agent-chat-describe-capabilities)
    ("H" "Toggle history recording" agent-chat-toggle-history-recording
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-toggle-history-recording))))
    ("m" (lambda () (agent-chat--with-conversation
                      (truncate-string-to-width
                       (format "Model: %s" (or (agent-chat--model-label agent-chat--session) "N/A"))
                       28 nil nil "…")))
     agent-chat-set-model
     :inapt-if-not (lambda () (agent-chat--help-setting-available-p "model")))
    ("o" "All settings" agent-chat-set-option :inapt-if-not agent-chat--help-setting-available-p)
    ("u" "Account quota" agent-chat-quota-show
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--action-available-p 'agent-chat-quota-show))))
    ("r" (lambda () (agent-chat--with-conversation
                      (if (agent-chat--retry-load-startup agent-chat--session)
                          "Retry same session" "Reconnect (same session)"))) agent-chat-reconnect
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (agent-chat--reconnect-startup agent-chat--session))))
    ("a" "Authenticate" agent-chat-authenticate :if agent-chat--authentication-available-p)]
   ["Requests / permissions"
    ("P" (lambda () (agent-chat--with-conversation
                      (format "Pending requests: %d"
                              (length (and agent-chat--session
                                           (agent-chat--session-requests agent-chat--session))))))
     agent-chat-requests
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (and agent-chat--session (agent-chat--live-p agent-chat--session)
                                    (agent-chat--session-requests agent-chat--session)))))
    ("p" (lambda () (agent-chat--with-conversation
                      (truncate-string-to-width
                       (format "Mode: %s"
                               (or (agent-chat--permission-mode-label agent-chat--session t) "N/A"))
                       28 nil nil "…")))
     agent-chat-set-permission-mode
     :inapt-if-not (lambda () (agent-chat--help-setting-available-p "mode")))
    ("!" (lambda () (agent-chat--with-conversation
                      (if (agent-chat--permission-bypass-p agent-chat--session)
                          "Bypass: ON (restore prompts)" "Bypass: OFF")))
     agent-chat-toggle-permission-bypass
     :inapt-if-not (lambda () (agent-chat--with-conversation
                               (let ((session agent-chat--session))
                                 (and session (agent-chat--live-p session)
                                      (or (agent-chat--permission-bypass-p session)
                                          (and (eq (agent-chat--session-phase session) 'ready)
                                               (not (agent-chat--session-cancelling session)))))))))]]
  (interactive)
  (let ((owner (agent-chat--require-conversation)))
    (transient-setup 'agent-chat-help nil nil
                     :scope (cons owner (buffer-local-value 'agent-chat--session owner)))))

;;;###autoload
(defun agent-chat-setup ()
  "Install bindings and refresh existing views, without opening connections."
  ;; Upgrade an already-loaded default configuration on a source reload.
  ;; An explicit override, including nil, and custom commands remain intact.
  (when-let* ((config (alist-get 'codex agent-chat-agents))
              ((equal (plist-get config :command) '("codex-acp"))))
    (dolist (entry '((:remote-client-maker . agent-chat--codex-remote-client)
                     (:general-client-maker . agent-chat--codex-general-client)))
      (unless (plist-member config (car entry))
        (setq config (plist-put (copy-sequence config) (car entry) (cdr entry)))))
    (setf (alist-get 'codex agent-chat-agents) config))
  (face-spec-set 'agent-chat-user agent-chat--user-face-spec 'face-defface-spec)
  (face-spec-set 'agent-chat-code agent-chat--code-face-spec 'face-defface-spec)
  (add-hook 'kill-emacs-query-functions #'agent-chat--queue-confirm-exit)
  (define-key agent-chat-queue-mode-map (kbd "s") #'agent-chat-queue-steer)
  (define-key agent-chat-queue-mode-map (kbd "r") nil)
  (define-key agent-chat-queue-mode-map (kbd "C-c C-s") #'agent-chat-queue-steer-next)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-chat-view-mode)
        (setq-local mode-line-format nil
                    truncate-partial-width-windows nil
                    word-wrap t
                    revert-buffer-function #'agent-chat-revert-buffer)
        (add-hook 'evil-local-mode-hook #'agent-chat--install-history-bindings nil t)
        (agent-chat--install-history-bindings))
      (when (derived-mode-p 'agent-chat-queue-mode)
        (when (bound-and-true-p evil-local-mode)
          (evil-define-key* '(normal motion) agent-chat-queue-mode-map
            (kbd "s") #'agent-chat-queue-steer
            (kbd "r") nil)
          (evil-normalize-keymaps))
        (agent-chat--queue-refresh))
      (when (derived-mode-p 'agent-chat-prompt-mode)
        (when-let* ((session agent-chat--session)
                    ((fboundp 'codex-acp-agent-capabilities))
                    (capabilities (codex-acp-agent-capabilities
                                   (agent-chat--session-client session))))
          (setf (agent-chat--session-capabilities session) capabilities))
        (agent-chat--enable-images)
        (agent-chat--refresh-draft-image-links)
        (agent-chat--install-copy-filter)
        (agent-chat--install-editing-bindings)
        (setq-local revert-buffer-function #'agent-chat-revert-buffer)
        (add-hook 'after-change-functions #'agent-chat-prompt-suggestions--draft-changed nil t)
        (agent-chat--install-prompt-completion)
        (add-hook 'kill-buffer-query-functions #'agent-chat--queue-confirm-close nil t)
        (add-hook 'change-major-mode-hook #'agent-chat--stop-spinner nil t)
        (setq agent-chat--render-cache nil agent-chat--code-cache nil
              agent-chat--render-block-cache nil)
        (agent-chat--sync-spinner)
        (agent-chat--redraw)))))

;;;; Offline regression suite entry point

(defun agent-chat-run-tests (&optional selector)
  "Load public suites and run regressions matching optional SELECTOR.
Existing test registrations are preserved.  Return pass/fail statistics."
  (interactive)
  (require 'ert)
  (let ((directory (expand-file-name
                    "test/" (file-name-directory
                                (symbol-file 'agent-chat-run-tests 'defun)))))
    (unless (file-directory-p directory)
      (user-error "Run tests from an Agent Chat source checkout"))
    (add-to-list 'load-path directory)
    (add-to-list 'load-path (expand-file-name "../tools" directory))
    (dolist (file (directory-files directory t "^agent-chat-.*-test[.]el$"))
      (unless (featurep (intern (file-name-base file)))
        (load file nil t t))))
  (let* ((pattern (or selector "^agent-chat-"))
         (stats (ert-run-tests-batch pattern)))
    (list :passed (ert-stats-completed-expected stats)
          :failed (ert-stats-completed-unexpected stats)
          :skipped (ert-stats-skipped stats)
          :failures
          (cl-loop for test in (ert-select-tests pattern t)
                   for result = (ert-test-most-recent-result test)
                   when (ert-test-failed-p result)
                   collect (list (ert-test-name test)
                                 (ert-test-result-with-condition-condition result))))))

(provide 'agent-chat)
;;; agent-chat.el ends here
