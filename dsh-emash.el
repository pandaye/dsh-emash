;;; dsh-emash.el --- TUI-first DeepSeek Harness (dsh) client on emash-core -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.2.0
;; Package-Requires: ((emacs "28.1") (emash-core "0.1.0"))
;; Keywords: tools, ai, dsh
;; URL: https://github.com/pandaye/dsh-emash

;;; Commentary:
;; Thin client for DeepSeek Harness (`dsh web') built on `emash-core'.
;; Shared TUI components, Markdown rendering, collapsible cards, composer, and
;; session list come from `emash-core'; this package owns only the `dsh'
;; HTTP/WebSocket transport (`dsh-emash-dsh'), durable event / `assistant-stream'
;; mapping, waterfall approvals/questions, and model/effort/preset pickers.
;;
;; Entry commands:
;;   `M-x dsh-emash'              — open the session list
;;   `M-x dsh-emash-new-session'  — start a fresh chat session in a directory
;;   `M-x dsh-emash-disconnect'   — disconnect streams and stop managed server
;;   `M-x dsh-emash-open-web'     — open dsh web UI in browser

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-core)
(require 'dsh-emash-dsh)

(defcustom dsh-emash-default-provider nil
  "Optional default provider ID applied when creating a new session.
Set to nil to keep the dsh server's default."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Provider ID"))
  :group 'dsh-emash)

(defcustom dsh-emash-default-model nil
  "Optional default model ID applied when creating a new session.
Set to nil to keep the dsh server's default."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Model ID"))
  :group 'dsh-emash)

(defcustom dsh-emash-default-effort nil
  "Optional default reasoning effort applied when creating a new session.
Set to nil to keep the model/server default."
  :type '(choice (const :tag "Server/model default" nil)
                 (string :tag "Reasoning effort (e.g. low/medium/high)"))
  :group 'dsh-emash)

(defcustom dsh-emash-default-agent-preset nil
  "Optional `agentPreset' ID passed to `session/create' (e.g. \"ptc\")."
  :type '(choice (const :tag "Server default" nil)
                 (string :tag "Agent preset ID"))
  :group 'dsh-emash)

(defconst dsh-emash-session-buffer-name "*dsh-emash-sessions*"
  "Name of the dsh-emash session list buffer.")

(defvar dsh-emash--chat-buffers (make-hash-table :test 'equal)
  "Map from dsh session ID to live chat buffer.")

;;; Buffer-local dsh state

(defvar-local dsh-emash--session-id nil
  "dsh session ID bound to this chat buffer.")

(defvar-local dsh-emash--load-all nil
  "Non-nil when next `session/follow' snapshot should keep fuller history.")

(defvar-local dsh-emash--session-questions nil
  "Latest `userQuestions' projection hash-table for this chat buffer.")

(defvar-local dsh-emash--anchor-seq 0
  "Highest durable event seq already rendered or consumed in this buffer.")

(defvar-local dsh-emash--stream-revision nil
  "Last accepted `assistant-stream' revision.")

(defvar-local dsh-emash--stream-attempt nil
  "Active `assistant-stream' attempt plist (:id :turn :step :next-index).")

(defvar-local dsh-emash--stream-blocks nil
  "Hash-table mapping stream block index to (ACCUMULATED-TEXT . CLOSED-P).")

(defvar-local dsh-emash--step-streamed-text nil
  "Non-nil when live streaming inserted assistant text in active step.")

(defvar-local dsh-emash--step-streamed-thought nil
  "Non-nil when live streaming inserted reasoning in active step.")

(defvar-local dsh-emash--turn-usage nil
  "Usage hash-table accumulated for the active turn.")

(defvar-local dsh-emash--model-selection nil
  "Current model selection hash-table (`provider', `model', `reasoningEffort').")

(defvar-local dsh-emash--permission-ready nil)
(defvar-local dsh-emash--permission-preset nil
  "Current permission preset name from `permissions' projection.")

(defvar-local dsh-emash--plan-state nil
  "Current plan state plist (:active BOOL :pending BOOL).")

(defvar-local dsh-emash--pending-user-ids nil
  "List of optimistic `requestId' strings awaiting server `user/message' echo.")

(defvar-local dsh-emash--available-commands nil
  "Vector/list of latest `commands/list' objects.")

(defvar-local dsh-emash--available-skills nil
  "Vector/list of latest `skills/list' objects.")

;;; Major mode

(defvar dsh-emash-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-a") #'dsh-emash-answer-permission)
    (define-key map (kbd "C-c C-w") #'dsh-emash-open-web)
    map)
  "Keymap for `dsh-emash-mode' (inherits from `emash-mode-map').")

(defun dsh-emash--reset-step-stream-tracking ()
  "Reset per-step streaming deduplication state."
  (setq dsh-emash--step-streamed-text nil
        dsh-emash--step-streamed-thought nil)
  (if (hash-table-p dsh-emash--stream-blocks)
      (clrhash dsh-emash--stream-blocks)
    (setq dsh-emash--stream-blocks (make-hash-table :test 'equal))))

(defun dsh-emash--reset-state ()
  "Reset dsh-specific buffer-local state during transcript reset."
  (setq dsh-emash--anchor-seq 0
        dsh-emash--stream-revision nil
        dsh-emash--stream-attempt nil
        dsh-emash--stream-blocks (make-hash-table :test 'equal)
        dsh-emash--step-streamed-text nil
        dsh-emash--step-streamed-thought nil
        dsh-emash--turn-usage nil
        dsh-emash--pending-user-ids nil))

(defun dsh-emash--buffer-name (session-id &optional title)
  "Compute a readable buffer name for SESSION-ID and optional TITLE."
  (format "dsh: %s" (emash-chat-short-title session-id title)))

(defun dsh-emash--update-buffer-title (title)
  "Rename current chat buffer to reflect updated session TITLE."
  (let ((trimmed (and (stringp title) (string-trim title))))
    (when (and trimmed (not (string-empty-p trimmed)))
      (let ((target (dsh-emash--buffer-name
                     (or dsh-emash--session-id "session") trimmed)))
        (unless (equal (buffer-name) target)
          (rename-buffer target t))))))

(defun dsh-emash--host-needed-p (&optional except)
  "Return non-nil when the session list or a live chat buffer needs host WS."
  (or (let ((sbuf (get-buffer dsh-emash-session-buffer-name)))
        (and (buffer-live-p sbuf) (not (eq sbuf except))))
      (catch 'found
        (maphash (lambda (_id buf)
                   (when (and (buffer-live-p buf) (not (eq buf except)))
                     (throw 'found t)))
                 dsh-emash--chat-buffers)
        nil)))

(defun dsh-emash--on-kill-buffer ()
  "Clean up follow socket, routing, and pending interactions on buffer kill."
  (dsh-emash-dsh-follow-disconnect (current-buffer))
  (when dsh-emash--session-id
    (remhash dsh-emash--session-id dsh-emash--chat-buffers))
  (unless (dsh-emash--host-needed-p (current-buffer))
    (dsh-emash-dsh-host-disconnect)))

(defun dsh-emash--mode-line-items ()
  "Return mode-line item list for `dsh-emash-mode'."
  (let* ((sel dsh-emash--model-selection)
         (model-raw (or (and sel (emash-hash-get sel "model")) "dsh"))
         (model (propertize model-raw 'face 'emash-prompt-face))
         (effort (and sel (emash-hash-get sel "reasoningEffort")))
         (plan-badge (when (plist-get dsh-emash--plan-state :active)
                       (propertize (if (plist-get dsh-emash--plan-state :pending)
                                       "plan…" "plan")
                                   'face 'emash-thinking-face)))
         (perm dsh-emash--permission-preset))
    (list model effort plan-badge perm)))

(defun dsh-emash--command-alist ()
  "Return `/` command + skill completion alist for `emash-composer'."
  (let ((alist nil)
        (seen (make-hash-table :test 'equal)))
    (when dsh-emash--available-commands
      (seq-doseq (cmd dsh-emash--available-commands)
        (let ((name (emash-hash-get cmd "name"))
              (desc (emash-hash-get cmd "description")))
          (when (and (stringp name) (not (gethash name seen)))
            (puthash name t seen)
            (push (cons (concat "/" name) (or desc "")) alist)))))
    (when dsh-emash--available-skills
      (seq-doseq (sk dsh-emash--available-skills)
        (let ((name (emash-hash-get sk "name"))
              (desc (emash-hash-get sk "description")))
          (when (and (stringp name) (not (gethash name seen)))
            (puthash name t seen)
            (push (cons (concat "/" name)
                        (if (and (stringp desc) (not (string-empty-p desc)))
                            (concat "[skill] " desc)
                          "[skill]"))
                  alist)))))
    (nreverse alist)))

(define-derived-mode dsh-emash-mode emash-mode "DSH"
  "Major mode for interacting with DeepSeek Harness (`dsh') on `emash-core'."
  (setq-local emash-transcript-title-fn #'dsh-emash--update-buffer-title
              emash-transcript-mode-line-fn #'dsh-emash--mode-line-items
              emash-composer-command-alist-fn #'dsh-emash--command-alist
              emash-chat--send-fn #'dsh-emash-send-or-cancel
              emash-chat--cancel-fn #'dsh-emash-cancel
              emash-chat--answer-fn #'dsh-emash-answer-permission
              emash-chat--select-model-fn #'dsh-emash-select-model
              emash-chat--select-effort-fn #'dsh-emash-select-effort
              emash-chat--select-mode-fn #'dsh-emash-select-mode
              emash-chat--sessions-fn #'dsh-emash
              emash-chat--reload-fn #'dsh-emash-reload-session
              emash-chat--kill-fn #'dsh-emash--on-kill-buffer)
  (add-hook 'emash-transcript-reset-hook #'dsh-emash--reset-state nil t))

;;; Tool rendering (`tool/call' + `tool/result')

(defun dsh-emash--tool-kind (name)
  "Map dsh tool NAME to display kind (`execute', `edit', `read', etc.)."
  (pcase name
    ((or "bash" "pwsh") "execute")
    ((or "edit" "write") "edit")
    ((or "read" "web_fetch") "read")
    ((or "grep" "glob" "search" "web_search") "search")
    ("ask_user_question" "question")
    (_ "other")))

(defun dsh-emash--tool-title-and-loc (name args)
  "Derive (TITLE . LOCATION) from dsh tool NAME and decoded ARGS hash-table."
  (let* ((path (and (hash-table-p args)
                    (or (emash-hash-get args "file_path")
                        (emash-hash-get args "path"))))
         (cmd (and (hash-table-p args)
                   (or (emash-hash-get args "description")
                       (emash-hash-get args "command"))))
         (query (and (hash-table-p args)
                     (or (emash-hash-get args "pattern")
                         (emash-hash-get args "query")
                         (emash-hash-get args "url"))))
         (pretty-name (pcase name
                        ("bash" "Shell")
                        ("pwsh" "PowerShell")
                        ("read" "Read")
                        ("write" "Write")
                        ("edit" "Edit")
                        ("grep" "Grep")
                        ("glob" "Glob")
                        ("web_search" "Web Search")
                        ("web_fetch" "Web Fetch")
                        ("ask_user_question" "Ask Question")
                        (_ (mapconcat #'capitalize
                                      (split-string (or name "tool") "[_-]+" t)
                                      " "))))
         (summary (cond
                   ((and (member name '("bash" "pwsh")) (stringp cmd))
                    (car (split-string (string-trim cmd) "\n")))
                   ((stringp path) (abbreviate-file-name path))
                   ((stringp query) query)
                   (t nil)))
         ;; Keep the whole summary on one line: `emash-core' truncates the
         ;; header at render time so it can follow the window width.
         (title (if (and summary (not (string-empty-p summary)))
                    (format "%s  %s"
                            pretty-name
                            (replace-regexp-in-string
                             "[ \t\n\r]+" " " (string-trim summary)))
                  pretty-name)))
    (cons title (and (stringp path) path))))

(defun dsh-emash--extract-hunks (name args meta)
  "Extract (PATH OLD-TEXT NEW-TEXT) hunks from dsh META.diffs or tool ARGS."
  (let ((diffs (and (hash-table-p meta) (emash-hash-get meta "diffs"))))
    (cond
     ((and (sequencep diffs) (> (length diffs) 0))
      (let ((hunks nil))
        (seq-doseq (d diffs)
          (push (list (emash-hash-get d "path")
                      (emash-hash-get d "oldText")
                      (emash-hash-get d "newText"))
                hunks))
        (nreverse hunks)))
     ((hash-table-p args)
      (let ((path (or (emash-hash-get args "file_path")
                      (emash-hash-get args "path"))))
        (pcase name
          ("write"
           (when-let* ((content (emash-hash-get args "content")))
             (list (list path nil content))))
          ("edit"
           (let ((old (emash-hash-get args "old_string"))
                 (new (emash-hash-get args "new_string")))
             (when (and (stringp old) (stringp new))
               (list (list path (unless (string-empty-p old) old) new)))))))))))

(defun dsh-emash--split-shell-status (text)
  "Split dsh shell result TEXT into (BODY EXIT-CODE SIGNAL)."
  (if (not (stringp text))
      (list text nil nil)
    (cond
     ((string-match "\n\\[killed by signal: \\([^]\n]+\\)\\]\\'" text)
      (list (substring text 0 (match-beginning 0)) nil (match-string 1 text)))
     ((string-match "\n\\[exit code: \\([0-9]+\\)\\]\\'" text)
      (list (substring text 0 (match-beginning 0))
            (string-to-number (match-string 1 text)) nil))
     (t (list text nil nil)))))

(defun dsh-emash--upsert-tool-card
    (call-id name title kind status args out-text &optional meta loc exit-code sig reason)
  "Render or update tool fragment for CALL-ID."
  (let* ((status-note (pcase status
                        ("pending" (propertize "  [pending]" 'face 'emash-tool-pending-face))
                        ("in_progress" (propertize "  …" 'face 'emash-meta-face))
                        ("stopped" (propertize "  [stopped]" 'face 'emash-meta-face))
                        ((or "failed" "error")
                         (propertize "  [failed]" 'face 'emash-tool-error-face))
                        ("cancelled" (propertize "  [cancelled]" 'face 'emash-meta-face))
                        (_ "")))
         (cmd (and (hash-table-p args)
                   (or (emash-hash-get args "command")
                       (emash-hash-get args "code"))))
         (diff-body (when (equal kind "edit")
                      (when-let* ((hunks (dsh-emash--extract-hunks name args meta)))
                        (emash-transcript-format-diff-hunks hunks nil))))
         (footer-error (when (and (stringp reason) (not (string-empty-p reason)))
                         (format "  Reason: %s" reason)))
         (body (emash-transcript-format-tool-body
                :kind kind :cmd cmd :raw-in args :out-text out-text
                :diff-body diff-body :exit-code exit-code :signal sig
                :footer-error footer-error)))
    (emash-transcript-upsert-tool-card
     call-id :title title :status status
     :status-note status-note :body body :location loc)))

(defun dsh-emash--render-tool-call (data)
  "Render a dsh `tool/call' event DATA hash-table."
  (let* ((call-id (or (emash-hash-get data "callId") "tool"))
         (name (or (emash-hash-get data "name") "tool"))
         (raw-args (emash-hash-get data "arguments"))
         (args (cond
                ((hash-table-p raw-args) raw-args)
                ((and (stringp raw-args) (not (string-empty-p (string-trim raw-args))))
                 (ignore-errors (json-parse-string raw-args :object-type 'hash-table)))
                (t nil)))
         (kind (dsh-emash--tool-kind name))
         (tl (dsh-emash--tool-title-and-loc name args))
         (title (car tl))
         (loc (cdr tl)))
    (unless (hash-table-p emash-transcript--tools)
      (setq emash-transcript--tools (make-hash-table :test 'equal)))
    (puthash call-id (list :name name :kind kind :title title :loc loc :args args)
             emash-transcript--tools)
    (dsh-emash--upsert-tool-card
     call-id name title kind "in_progress" args nil nil loc)))

(defun dsh-emash--extract-result-text (message)
  "Extract text content from dsh `tool/result' MESSAGE hash-table."
  (let ((content (emash-hash-get message "content"))
        (chunks nil))
    (when (sequencep content)
      (seq-doseq (blk content)
        (let ((btype (emash-hash-get blk "type")))
          (cond
           ((equal btype "text")
            (when-let* ((txt (emash-hash-get blk "text")))
              (push txt chunks)))
           ((equal btype "tool-result")
            (when-let* ((inner (emash-hash-get blk "content")))
              (when (sequencep inner)
                (seq-doseq (ib inner)
                  (when (equal (emash-hash-get ib "type") "text")
                    (when-let* ((txt (emash-hash-get ib "text")))
                      (push txt chunks)))))))))))
    (string-join (nreverse chunks) "\n")))

(defun dsh-emash--render-tool-result (data)
  "Update existing tool card from dsh `tool/result' event DATA hash-table."
  (let* ((msg (emash-hash-get data "message"))
         (src (and msg (emash-hash-get msg "source")))
         (call-id (or (and msg (emash-hash-get msg "toolCallId"))
                      (and msg (emash-hash-get msg "callId"))
                      (and src (emash-hash-get src "callId"))
                      (emash-hash-get data "callId")
                      "tool"))
         (prev (and (hash-table-p emash-transcript--tools)
                    (gethash call-id emash-transcript--tools)))
         (name (or (plist-get prev :name) "tool"))
         (kind (or (plist-get prev :kind) (dsh-emash--tool-kind name)))
         (title (or (plist-get prev :title) name))
         (loc (plist-get prev :loc))
         (args (plist-get prev :args))
         (err (emash-hash-get data "error"))
         (err-code (and err (emash-hash-get err "code")))
         (err-reason (and err (emash-hash-get err "reason")))
         (is-error (or (eq (and msg (emash-hash-get msg "isError")) t)
                       (and err t)))
         (meta (emash-hash-get data "meta"))
         (raw-text (if msg (dsh-emash--extract-result-text msg) ""))
         (shell-parsed (if (equal kind "execute")
                           (dsh-emash--split-shell-status raw-text)
                         (list raw-text nil nil)))
         (out-text (nth 0 shell-parsed))
         (exit-code (nth 1 shell-parsed))
         (sig (nth 2 shell-parsed))
         (pending-ask (and (equal kind "question")
                           (ignore-errors
                             (let ((p (json-parse-string raw-text :object-type 'hash-table)))
                               (eq (emash-hash-get p "pending") t)))))
         (status (cond
                  (pending-ask "pending")
                  ((equal err-code "interrupted") "stopped")
                  ((equal err-code "ASK_CANCELLED") "completed")
                  ((equal err-code "ASK_ABORTED") "stopped")
                  ((or is-error (and (integerp exit-code) (/= exit-code 0)) sig)
                   "failed")
                  (t "completed"))))
    (dsh-emash--upsert-tool-card
     call-id name title kind status args out-text meta loc exit-code sig err-reason)))

;;; Projections & `assistant-stream' handling

(defun dsh-emash-render-apply-projection (key val)
  "Apply projection cell KEY with value VAL in current chat buffer."
  (pcase key
    ("title"
     (emash-transcript-set-title val))
    ("modelSelection"
     (when (hash-table-p val)
       (let ((sel (or (emash-hash-get val "next")
                      (emash-hash-get val "lastUsed"))))
         (when (hash-table-p sel)
           (setq dsh-emash--model-selection sel)))))
    ("contextPressure"
     (when (hash-table-p val)
       (let* ((pressure (emash-hash-get val "pressureTokens"))
              (projected (emash-hash-get val "projectedTokens"))
              (win (emash-hash-get val "contextWindow"))
              (used (and (numberp pressure) (> pressure 0)
                         (or (and (numberp projected) (> projected 0) projected)
                             pressure))))
         (when (and used (numberp win) (> win 0))
           (setq emash-transcript--ctx-used used
                 emash-transcript--ctx-size win)))))
    ("permissions"
     (when (hash-table-p val)
       (when-let* ((cur (emash-hash-get val "currentValue")))
         (setq dsh-emash--permission-preset cur)
         (when-let* ((ready dsh-emash--permission-ready)
                     ((equal cur "workspace-write")))
           (setq dsh-emash--permission-ready nil)
           (funcall ready t nil)))))
    ("plan"
     (when (hash-table-p val)
       (setq dsh-emash--plan-state
             (list :active (eq (emash-hash-get val "active") t)
                   :pending (eq (emash-hash-get val "pending") t))))))
  (force-mode-line-update))

(defun dsh-emash--record-stream-delta (index kind text)
  "Apply streaming delta TEXT of KIND (`\"text\"' or `\"reasoning\"') at INDEX."
  (when (and (stringp text) (not (string-empty-p text)))
    (unless (hash-table-p dsh-emash--stream-blocks)
      (setq dsh-emash--stream-blocks (make-hash-table :test 'equal)))
    (let* ((idx (or index 0))
           (entry (gethash idx dsh-emash--stream-blocks)))
      ;; Ignore straggler deltas once `block-end' has closed this block index.
      (unless (cdr entry)
        (puthash idx (cons (concat (or (car entry) "") text) nil)
                 dsh-emash--stream-blocks)
        (pcase kind
          ("text"
           (setq dsh-emash--step-streamed-text t)
           (emash-transcript-assistant-chunk text))
          ("reasoning"
           (setq dsh-emash--step-streamed-thought t)
           (emash-transcript-thought-chunk text)))))))

(defun dsh-emash--apply-stream-chunk (chunk)
  "Apply one `assistant-stream' CHUNK object."
  (when (hash-table-p chunk)
    (let ((ctype (emash-hash-get chunk "type"))
          (idx (or (emash-hash-get chunk "index") 0))
          (text (emash-hash-get chunk "text")))
      (unless (hash-table-p dsh-emash--stream-blocks)
        (setq dsh-emash--stream-blocks (make-hash-table :test 'equal)))
      (pcase ctype
        ("block-start"
         (unless (gethash idx dsh-emash--stream-blocks)
           (puthash idx (cons "" nil) dsh-emash--stream-blocks)))
        ((or "text-delta" "text")
         (dsh-emash--record-stream-delta idx "text" text))
        ((or "reasoning-delta" "reasoning")
         (dsh-emash--record-stream-delta idx "reasoning" text))
        ("block-end"
         (when-let* ((blk (emash-hash-get chunk "block")))
           (let* ((btype (emash-hash-get blk "type"))
                  (btext (emash-hash-get blk "text"))
                  (entry (gethash idx dsh-emash--stream-blocks)))
             (unless (cdr entry)
               (let* ((prev (or (car entry) ""))
                      ;; `block-end' carries the complete assembled block, not a
                      ;; delta; emit only unstreamed text (e.g. delta-less feeds).
                      (tail (cond
                             ((not (stringp btext)) nil)
                             ((string-empty-p prev) btext)
                             ((string-prefix-p prev btext)
                              (substring btext (length prev)))
                             (t nil))))
                 (puthash idx (cons (if (stringp btext) btext prev) t)
                          dsh-emash--stream-blocks)
                 (when (and (stringp tail) (not (string-empty-p tail)))
                   (pcase btype
                     ("text"
                      (setq dsh-emash--step-streamed-text t)
                      (emash-transcript-assistant-chunk tail))
                     ("reasoning"
                      (setq dsh-emash--step-streamed-thought t)
                      (emash-transcript-thought-chunk tail)))))))))))))

(defun dsh-emash--replay-stream-records (records)
  "Render packed `AssistantStreamRecord[]' RECORDS."
  (when (sequencep records)
    (seq-doseq (rec records)
      (pcase (emash-hash-get rec "type")
        ("reasoning-chunks"
         (let ((idx (or (emash-hash-get rec "index") 0)))
           (when-let* ((texts (emash-hash-get rec "texts")))
             (seq-doseq (txt texts)
               (dsh-emash--record-stream-delta idx "reasoning" txt)))))
        ("text-chunks"
         (let ((idx (or (emash-hash-get rec "index") 0)))
           (when-let* ((texts (emash-hash-get rec "texts")))
             (seq-doseq (txt texts)
               (dsh-emash--record-stream-delta idx "text" txt)))))
        ("chunk"
         (when-let* ((chunk (emash-hash-get rec "chunk")))
           (dsh-emash--apply-stream-chunk chunk)))))))

(defun dsh-emash-render-handle-assistant-stream (frame)
  "Handle one `assistant-stream' FRAME (`start' / `chunk' / `end')."
  (when (hash-table-p frame)
    (let ((type (emash-hash-get frame "type"))
          (rev (emash-hash-get frame "revision"))
          (aid (emash-hash-get frame "attemptId")))
      (when (and (equal type "start") (eql rev 1)
                 (integerp dsh-emash--stream-revision)
                 (> dsh-emash--stream-revision 1))
        (setq dsh-emash--stream-revision nil
              dsh-emash--stream-attempt nil))
      (when (and (integerp rev)
                 (or (null dsh-emash--stream-revision)
                     (> rev dsh-emash--stream-revision)))
        (setq dsh-emash--stream-revision rev)
        (pcase type
          ("start"
           (dsh-emash--reset-step-stream-tracking)
           (setq emash-transcript--busy t
                 dsh-emash--stream-attempt
                 (list :id aid
                       :turn (emash-hash-get frame "turn")
                       :step (emash-hash-get frame "step")
                       :next-index 0))
           (force-mode-line-update))
          ("chunk"
           (when (and dsh-emash--stream-attempt
                      (or (null aid)
                          (equal aid (plist-get dsh-emash--stream-attempt :id))))
             (cl-incf (plist-get dsh-emash--stream-attempt :next-index))
             (dsh-emash--apply-stream-chunk (emash-hash-get frame "chunk"))))
          ("end"
           (when (and dsh-emash--stream-attempt
                      (or (null aid)
                          (equal aid (plist-get dsh-emash--stream-attempt :id))))
             (let ((okind (emash-hash-get (emash-hash-get frame "outcome") "kind")))
               (when (equal okind "abandoned")
                 (emash-transcript-flush-stream t))
               (setq dsh-emash--stream-attempt nil)))))))))

(defun dsh-emash--extract-stream-reasoning (records)
  "Extract concatenated reasoning text from `AssistantStreamRecord[]' RECORDS."
  (let ((out nil))
    (when (sequencep records)
      (seq-doseq (rec records)
        (pcase (emash-hash-get rec "type")
          ("reasoning-chunks"
           (when-let* ((texts (emash-hash-get rec "texts")))
             (seq-doseq (txt texts)
               (when (stringp txt) (push txt out)))))
          ("chunk"
           (when-let* ((ch (emash-hash-get rec "chunk"))
                       (ct (emash-hash-get ch "type"))
                       ((member ct '("reasoning-delta" "reasoning")))
                       (txt (emash-hash-get ch "text")))
             (push txt out))))))
    (apply #'concat (nreverse out))))

(defun dsh-emash--extract-message-text (blocks &optional block-type)
  "Concatenate text of BLOCK-TYPE (default `text') in content BLOCKS."
  (let ((target (or block-type "text"))
        (out nil))
    (when (sequencep blocks)
      (seq-doseq (blk blocks)
        (when (equal (emash-hash-get blk "type") target)
          (when-let* ((txt (emash-hash-get blk "text")))
            (push txt out)))))
    (string-join (nreverse out) "\n")))

(defun dsh-emash--note-usage (usage)
  "Accumulate USAGE token counts into `dsh-emash--turn-usage'."
  (when (hash-table-p usage)
    (unless (hash-table-p dsh-emash--turn-usage)
      (setq dsh-emash--turn-usage (make-hash-table :test 'equal)))
    (dolist (k '("inputTokens" "outputTokens" "cacheReadTokens" "cacheWriteTokens"))
      (when-let* ((v (emash-hash-get usage k)))
        (when (numberp v)
          (puthash k (+ (or (gethash k dsh-emash--turn-usage) 0) v)
                   dsh-emash--turn-usage))))))

(defun dsh-emash--finish-turn (&optional usage stop-reason)
  "Compute token totals and finish active turn via `emash-transcript'."
  (let* ((u (or usage dsh-emash--turn-usage))
         (in-tok (and (hash-table-p u) (or (emash-hash-get u "inputTokens") 0)))
         (out-tok (and (hash-table-p u) (or (emash-hash-get u "outputTokens") 0)))
         (cr-tok (and (hash-table-p u) (or (emash-hash-get u "cacheReadTokens") 0)))
         (cw-tok (and (hash-table-p u) (or (emash-hash-get u "cacheWriteTokens") 0)))
         (total (and (hash-table-p u)
                     (or (emash-hash-get u "totalTokens")
                         (+ in-tok out-tok cr-tok cw-tok)))))
    (dsh-emash--reset-step-stream-tracking)
    (setq dsh-emash--turn-usage nil)
    (emash-transcript-finish-turn
     total out-tok stop-reason '("completed" "end_turn"))))

(defun dsh-emash-render-handle-event (event)
  "Dispatch one durable `dsh' SessionWireEvent hash-table EVENT."
  (when (hash-table-p event)
    (let* ((seq (emash-hash-get event "seq"))
           (type (emash-hash-get event "type"))
           (data (emash-hash-get event "data"))
           (sop (emash-hash-get event "surfaceOp"))
           (replace-p (equal (emash-hash-get sop "op") "replace")))
      (when (or (not (integerp seq))
                (> seq (or dsh-emash--anchor-seq 0)))
        (when (integerp seq)
          (setq dsh-emash--anchor-seq seq))
        (pcase type
          ("turn/start"
           (dsh-emash--reset-step-stream-tracking)
           (setq emash-transcript--busy t
                 dsh-emash--turn-usage nil
                 emash-transcript--stream-raw "")
           (force-mode-line-update))
          ("turn/end"
           (let* ((reason (and data (emash-hash-get data "reason")))
                  (rkind (and reason (emash-hash-get reason "kind")))
                  (rerr (and reason (emash-hash-get reason "error")))
                  (rmsg (and rerr (emash-hash-get rerr "message"))))
             (dsh-emash--finish-turn nil rkind)
             (when (and (equal rkind "error") (stringp rmsg) (not (string-empty-p rmsg)))
               (emash-transcript-error rmsg))))
          ("user/message"
           (when (hash-table-p data)
             (let* ((src (emash-hash-get data "source"))
                    (skind (and src (emash-hash-get src "kind")))
                    (rpc-id (and src (emash-hash-get src "rpcId")))
                    (text (dsh-emash--extract-message-text
                           (emash-hash-get data "content") "text")))
               (when (and (or (null skind) (equal skind "user"))
                          (stringp text) (not (string-empty-p (string-trim text))))
                 (cond
                  ((and (not emash-transcript--replaying)
                        rpc-id
                        (member rpc-id dsh-emash--pending-user-ids))
                   (setq dsh-emash--pending-user-ids
                         (delete rpc-id dsh-emash--pending-user-ids)
                         emash-transcript--last-user-text nil))
                  ((and (not emash-transcript--replaying)
                        (equal (string-trim text) emash-transcript--last-user-text))
                   (setq emash-transcript--last-user-text nil))
                  (t
                   (dsh-emash--reset-step-stream-tracking)
                   (setq dsh-emash--turn-usage nil)
                   (emash-transcript-user-message text)))))))
          ("assistant/message"
           (when (and (not replace-p) (hash-table-p data))
             (dsh-emash--note-usage (emash-hash-get data "usage"))
             (let* ((msg (emash-hash-get data "message"))
                    (blocks (and msg (emash-hash-get msg "content")))
                    (text (dsh-emash--extract-message-text blocks "text"))
                    (reasoning (dsh-emash--extract-message-text blocks "reasoning"))
                    (thought (dsh-emash--extract-message-text blocks "thinking"))
                    (stream-think (dsh-emash--extract-stream-reasoning
                                   (emash-hash-get data "stream")))
                    (all-think (cond
                                ((not (string-empty-p reasoning)) reasoning)
                                ((not (string-empty-p thought)) thought)
                                (t stream-think)))
                    (already-streamed-text
                     (or dsh-emash--step-streamed-text
                         (and (markerp emash-transcript--stream-start)
                              (marker-buffer emash-transcript--stream-start))
                         (not (string-empty-p emash-transcript--stream-pending))))
                    (already-streamed-think
                     (or dsh-emash--step-streamed-thought
                         (not (string-empty-p emash-transcript--thought-text)))))
               (when (and (not already-streamed-think)
                          (not (string-empty-p all-think)))
                 (emash-transcript-thought-chunk all-think))
               (when (and (not already-streamed-text) (not (string-empty-p text)))
                 (emash-transcript-assistant-chunk text))
               (dsh-emash--reset-step-stream-tracking)
               (emash-transcript-flush-stream t)
               (unless (string-empty-p text)
                 (setq emash-transcript--stream-raw text)))))
          ("assistant/attempt"
           ;; Diagnostic record for failed/abandoned attempts; do not replay
           ;; duplicate text into the transcript, just settle any open stream.
           (dsh-emash--reset-step-stream-tracking)
           (emash-transcript-flush-stream t))
          ("tool/call"
           (when (hash-table-p data)
             (dsh-emash--render-tool-call data)))
          ("tool/result"
           (when (and (not replace-p) (hash-table-p data))
             (dsh-emash--render-tool-result data)))
          ("command/run"
           (when (hash-table-p data)
             (let* ((cid (or (emash-hash-get data "commandId") "cmd"))
                    (name (or (emash-hash-get data "name") "command"))
                    (args (emash-hash-get data "args"))
                    (header (concat (propertize "●" 'face 'emash-tool-running-face)
                                    " "
                                    (propertize (format "/%s%s" name
                                                        (if (and (stringp args)
                                                                 (not (string-empty-p args)))
                                                            (concat " " args)
                                                          ""))
                                                'face 'emash-tool-title-face))))
               (emash-ui-upsert-fragment (format "cmd-%s" cid) :header header :folded t))))
          ("command/done"
           (when (hash-table-p data)
             (let* ((cid (or (emash-hash-get data "commandId") "cmd"))
                    (kind (emash-hash-get data "kind"))
                    (text (emash-hash-get data "text"))
                    (ok (not (equal kind "error")))
                    (header (concat (propertize "●" 'face (if ok 'emash-tool-success-face
                                                            'emash-tool-error-face))
                                    " "
                                    (propertize (if ok "Command completed" "Command failed")
                                                'face 'emash-tool-title-face)))
                    (body (when (and (stringp text) (not (string-empty-p (string-trim text))))
                            (concat "  " (replace-regexp-in-string "\n" "\n  " (string-trim text))))))
               (emash-ui-upsert-fragment (format "cmd-%s" cid)
                                         :header header :body body :folded t))))
          ("compaction/summary"
           (when (and (hash-table-p data)
                      (null (emash-hash-get data "sourceCommandId")))
             (let* ((cid (or (emash-hash-get data "compactionId")
                             (format "%s" (or seq 0))))
                    (summary (or (emash-hash-get data "summary") ""))
                    (header (concat (propertize "●" 'face 'emash-meta-face)
                                    " "
                                    (propertize "Automatic compaction" 'face 'emash-tool-title-face)))
                    (body (unless (string-empty-p summary)
                            (concat "  " (replace-regexp-in-string
                                          "\n" "\n  "
                                          (emash-transcript-truncate-output summary))))))
               (emash-ui-upsert-fragment (format "compact-%s" cid)
                                         :header header :body body :folded t))))
          ("deliverables/presented"
           (when (hash-table-p data)
             (let* ((cid (or (emash-hash-get data "callId")
                             (format "%s" (or seq 0))))
                    (files (emash-hash-get data "files"))
                    (count (if (sequencep files) (length files) 0))
                    (lines nil))
               (when (sequencep files)
                 (seq-doseq (f files)
                   (let ((p (emash-hash-get f "path"))
                         (d (emash-hash-get f "description")))
                     (when p
                       (push (concat "  " p (if d (format " — %s" d) "")) lines)))))
               (emash-ui-upsert-fragment
                (format "deliver-%s" cid)
                :header (concat (propertize "●" 'face 'emash-tool-success-face)
                                " "
                                (propertize (format "Deliverables · %d file%s"
                                                    count (if (= count 1) "" "s"))
                                            'face 'emash-tool-title-face))
                :body (when lines (string-join (nreverse lines) "\n"))
                :folded t))))
          ("session/title"
           (when (hash-table-p data)
             (dsh-emash-render-apply-projection
              "title" (emash-hash-get data "title")))))))))

(defun dsh-emash--human-user-event-p (ev)
  "Return non-nil when durable event EV is a human-authored `user/message'."
  (when (equal (emash-hash-get ev "type") "user/message")
    (let* ((data (emash-hash-get ev "data"))
           (src (and data (emash-hash-get data "source")))
           (skind (and src (emash-hash-get src "kind"))))
      (or (null skind) (equal skind "user")))))

(defun dsh-emash-render-apply-snapshot (snapshot &optional load-all)
  "Render a `session/follow' SNAPSHOT hash-table into the current buffer."
  (when (hash-table-p snapshot)
    (let* ((cursor (emash-hash-get snapshot "cursor"))
           (has-more (eq (emash-hash-get snapshot "hasMore") t))
           (raw-records (emash-hash-get snapshot "records"))
           (events nil))
      (when (sequencep raw-records)
        (seq-doseq (rec raw-records)
          (when (equal (emash-hash-get rec "type") "event")
            (when-let* ((ev (emash-hash-get rec "event")))
              (push ev events)))))
      (setq events (nreverse events))
      (let* ((anchor (or dsh-emash--anchor-seq 0))
             (unseen (cl-remove-if
                      (lambda (ev)
                        (let ((s (emash-hash-get ev "seq")))
                          (and (integerp s) (<= s anchor))))
                      events))
             (limit (if (or load-all (> anchor 0)) nil emash-max-replay-turns))
             (sliced (emash-transcript-slice-recent-turns
                      unseen limit #'dsh-emash--human-user-event-p))
             (hidden (car sliced))
             (kept (cdr sliced))
             (inhibit-redisplay t))
        (when (and (= anchor 0) (or (> hidden 0) has-more))
          (emash-transcript-insert-hidden-notice
           (if (> hidden 0)
               (format "… %d earlier turn%s hidden (showing latest %d; press C-u C-c C-r to load more) …\n\n"
                       hidden (if (= hidden 1) "" "s") limit)
             "… earlier history exists (press C-u C-c C-r to load more) …\n\n")))
        (let ((emash-transcript--replaying t))
          (dolist (ev kept)
            (dsh-emash-render-handle-event ev)))
        (emash-transcript-flush-stream t)
        (when (integerp cursor)
          (setq dsh-emash--anchor-seq (max dsh-emash--anchor-seq cursor))))
      (when-let* ((astream (emash-hash-get snapshot "assistantStream")))
        (let ((prev-rev dsh-emash--stream-revision)
              (prev-aid (plist-get dsh-emash--stream-attempt :id))
              (new-rev (emash-hash-get astream "revision")))
          (setq dsh-emash--stream-revision new-rev)
          (when-let* ((active (emash-hash-get astream "activeAttempt")))
            (let ((aid (emash-hash-get active "attemptId")))
              (setq emash-transcript--busy t
                    dsh-emash--stream-attempt
                    (list :id aid
                          :turn (emash-hash-get active "turn")
                          :step (emash-hash-get active "step")
                          :next-index (or (emash-hash-get active "nextIndex") 0)))
              (unless (and aid (equal aid prev-aid)
                           (integerp prev-rev) (integerp new-rev)
                           (<= new-rev prev-rev))
                (dsh-emash--reset-step-stream-tracking)
                (dsh-emash--replay-stream-records
                 (emash-hash-get active "stream")))))))
      (when-let* ((projs (emash-hash-get snapshot "projections"))
                  (vals (emash-hash-get projs "values")))
        (when (hash-table-p vals)
          (maphash (lambda (k v) (dsh-emash-render-apply-projection k v))
                   vals))))))

;;; Delegated DSH sessions

(defvar-local dsh-emash--worker-ready nil)
(defvar-local dsh-emash--worker-round nil)
(defvar-local dsh-emash--worker-turn nil)
(defvar-local dsh-emash--worker-answer nil)
(defvar-local dsh-emash--worker-replies 0)

(defun dsh-emash--worker-callback (job n next)
  "Ignore stale replies and stop JOB on RPC failure."
  (lambda (ok res)
    (when (emash-agent-active-p job n)
      (condition-case err
          (if ok (funcall next res)
            (emash-agent-update job n 'error "dsh_rpc_failed"))
        (error (message "DSH delegation: %s" (error-message-string err))
               (emash-agent-update job n 'error "dsh_setup_failed"))))))

(defun dsh-emash--worker-model (profile cat)
  (let ((provider (or (plist-get profile :provider)
                      (emash-hash-get (emash-hash-get cat "default") "provider")))
        (model (plist-get profile :model))
        (effort (plist-get profile :effort)))
    (unless (and (stringp provider)
                 (cl-loop for group across (emash-hash-get cat "groups")
                          thereis
                          (and (equal provider (emash-hash-get group "id"))
                               (cl-loop for m across (emash-hash-get group "models")
                                        thereis
                                        (and (equal model (emash-hash-get m "id"))
                                             (or (equal effort "default")
                                                 (seq-some
                                                  (lambda (e) (equal effort (emash-hash-get e "id")))
                                                  (emash-hash-get (emash-hash-get m "reasoning")
                                                                  "efforts"))))))))
      (error "Unknown DSH provider, model or reasoning effort"))
    provider))

(defun dsh-emash--worker-prompt (job n text)
  (when (and (emash-agent-active-p job n) (not (equal n dsh-emash--worker-round)))
    (unless (and (equal dsh-emash--permission-preset "workspace-write")
                 (equal dsh-emash--session-id (emash-agent-task-session job))
                 (not emash-transcript--busy)
                 (zerop (emash-composer-pending-count (current-buffer))))
      (error "DSH session busy or permission changed"))
    (setq dsh-emash--worker-round n dsh-emash--worker-answer nil
          dsh-emash--worker-turn nil dsh-emash--worker-replies 0)
    (emash-agent-update job n 'progress)
    (dsh-emash--send-prompt (current-buffer) dsh-emash--session-id nil text "queue")))

(defun dsh-emash--worker-permission (job n text)
  (let ((buf (emash-agent-task-buffer job)))
    (dsh-emash-dsh-permission-catalog
     (dsh-emash--worker-callback
      job n
      (lambda (cat)
        (unless (seq-some (lambda (opt) (equal "workspace-write" (emash-hash-get opt "value")))
                          (emash-hash-get cat "options"))
          (error "DSH workspace-write unavailable"))
        (with-current-buffer buf
          (if (equal dsh-emash--permission-preset "workspace-write")
              (dsh-emash--worker-prompt job n text)
            (dsh-emash-dsh-commands-execute
             dsh-emash--session-id "/permission workspace-write"
             (dsh-emash--worker-callback
              job n (lambda (_)
                      (with-current-buffer buf
                        (if (equal dsh-emash--permission-preset "workspace-write")
                            (dsh-emash--worker-prompt job n text)
                          ;; The command and projection arrive on different transports.
                          (setq dsh-emash--permission-ready
                                (dsh-emash--worker-callback
                                 job n (lambda (_) (dsh-emash--worker-prompt job n text))))))))))))))))

(defun dsh-emash-agent-send (job n text)
  (let* ((profile (emash-agent-task-profile job))
         (model (plist-get profile :model))
         (requested (plist-get profile :effort))
         (effort (unless (equal requested "default") requested)))
    (dsh-emash-dsh-model-catalog
     (dsh-emash--worker-callback
      job n
      (lambda (cat)
        (let ((provider (dsh-emash--worker-model profile cat)))
          (dsh-emash-dsh-select-model
           (emash-agent-task-session job) provider model effort
           (dsh-emash--worker-callback
            job n
            (lambda (res)
              (let ((sel (emash-hash-get res "selected")))
                (unless (and (equal provider (emash-hash-get sel "provider"))
                             (equal model (emash-hash-get sel "model"))
                             (or (null effort) (equal effort (emash-hash-get sel "reasoningEffort"))))
                  (error "DSH selected different model settings"))
                (with-current-buffer (emash-agent-task-buffer job)
                  (setq dsh-emash--model-selection sel))
                (dsh-emash--worker-permission job n text)))))))))))

(defun dsh-emash-agent-start (job n text)
  (let ((dir (emash-agent-task-cwd job)) (title (emash-agent-task-title job)))
    (dsh-emash-dsh-ensure
     (dsh-emash--worker-callback
      job n
      (lambda (_)
        (dsh-emash-dsh-session-create
         dir
         (dsh-emash--worker-callback
          job n
          (lambda (res)
            (let* ((sid (emash-hash-get res "sessionId"))
                   (buf (and (stringp sid) (not (gethash sid dsh-emash--chat-buffers))
                             (dsh-emash--prepare-chat-buffer sid dir title))))
              (unless buf (error "Missing or duplicate DSH session"))
              (dsh-emash--bind-session buf sid dir title)
              (setf (emash-agent-task-session job) sid)
              (with-current-buffer buf
                (emash-agent-bind job)
                (setq-local emash-auto-approve-policy nil)
                (setq dsh-emash--worker-ready (lambda () (dsh-emash-agent-send job n text))))
              (dsh-emash-dsh-follow-connect buf sid))))
         dsh-emash-default-agent-preset))))))

(defun dsh-emash-agent-cancel (job n)
  (with-current-buffer (emash-agent-task-buffer job)
    (if (not (equal dsh-emash--worker-round n))
        (emash-agent-update job n 'cancelled)
      (dsh-emash-dsh-session-cancel
       dsh-emash--session-id
       (lambda (ok _) (unless ok (emash-agent-update job n 'error "cancel_failed")))))))

(defun dsh-emash--worker-event (type data)
  "Only live events after a matching turn start may settle a round."
  (let ((turn (emash-hash-get data "turn"))
        (job emash-agent-current)
        (n dsh-emash--worker-round))
    (when (and job n (integerp turn) (= n (emash-agent-task-round job)))
      (cond
       ((and (equal type "turn/start") (not dsh-emash--worker-turn))
        (setq dsh-emash--worker-turn turn))
       ((equal turn dsh-emash--worker-turn)
        (pcase type
          ("assistant/message"
           (setq dsh-emash--worker-answer
                 (dsh-emash--extract-message-text
                  (emash-hash-get (emash-hash-get data "message") "content") "text")))
          ("turn/end"
           (pcase (emash-hash-get (emash-hash-get data "reason") "kind")
             ((or "completed" "end_turn")
              (emash-agent-update job n 'completed (or dsh-emash--worker-answer "")))
             ((or "cancelled" "interrupted" "aborted")
              (emash-agent-update job n 'cancelled))
             (_ (emash-agent-update job n 'error "dsh_turn_failed"))))))))))

(emash-agent-register-backend 'dsh :access 'workspace-write
                              :available (lambda ()
                                           (or (not dsh-emash-server-auto-start)
                                               (executable-find dsh-emash-executable)
                                               (dsh-emash-dsh--managed-p)))
                              :start #'dsh-emash-agent-start
                              :send #'dsh-emash-agent-send :cancel #'dsh-emash-agent-cancel)

;;; Waterfall approvals & user questions

(defun dsh-emash--extract-command (chat-buf request)
  "Resolve shell command string for approval REQUEST from CHAT-BUF's tools."
  (let* ((call-id (emash-hash-get request "callId"))
         (stored (and call-id (buffer-live-p chat-buf)
                      (with-current-buffer chat-buf
                        (and (hash-table-p emash-transcript--tools)
                             (gethash call-id emash-transcript--tools)))))
         (args (plist-get stored :args)))
    (or (and (hash-table-p args)
             (or (emash-hash-get args "command")
                 (emash-hash-get args "code")))
        (emash-hash-get request "reason"))))

(defun dsh-emash--localized-reason (request)
  "Pick human-readable reason from dsh approval REQUEST."
  (let* ((disp (emash-hash-get request "displayReason"))
         (raw (emash-hash-get request "reason"))
         (en (and (hash-table-p disp) (emash-hash-get disp "en"))))
    (or en raw "permission requested")))

(defun dsh-emash--worker-resume (buf)
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (and emash-agent-current dsh-emash--worker-round
                 (zerop dsh-emash--worker-replies)
                 (eq (emash-agent-task-status emash-agent-current) 'waiting-user)
                 (zerop (emash-composer-pending-count buf)))
        (emash-agent-update emash-agent-current dsh-emash--worker-round 'progress)))))

(defun dsh-emash--reply-interaction (item outcome)
  (let ((buf (plist-get item :buffer)))
    (when (and (buffer-live-p buf)
               (equal dsh-emash-dsh--client-id (plist-get item :client-id))
               (with-current-buffer buf
                 (or (not emash-agent-current)
                     (emash-agent-active-p emash-agent-current (plist-get item :round)))))
      (with-current-buffer buf
        (when emash-agent-current (cl-incf dsh-emash--worker-replies)))
      (dsh-emash-dsh-events-result
       (plist-get item :client-id) (plist-get item :id) outcome
       (lambda (ok _)
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (when (and emash-agent-current
                        (emash-agent-active-p emash-agent-current (plist-get item :round)))
               (cl-decf dsh-emash--worker-replies)
               (if ok (dsh-emash--worker-resume buf)
                 (emash-agent-update emash-agent-current (plist-get item :round)
                                     'error "interaction_failed"))))))))))

(defun dsh-emash--prompt-approval-item (item)
  "Interactively resolve queued dsh approval ITEM."
  (let* ((chat-buf (plist-get item :buffer))
         (title (plist-get item :title))
         (req (plist-get item :request))
         (cmd (dsh-emash--extract-command chat-buf req))
         (detail (if (and cmd (not (equal cmd title)))
                     (format "%s — %s" title cmd)
                   title))
         (choices '(("Allow once" . "allowed-once")
                    ("Reject" . "rejected"))))
    (condition-case nil
        (let* ((prompt (format "dsh approval [%s]: " detail))
               (picked (if (functionp emash-composer-permission-reader)
                           (funcall emash-composer-permission-reader
                                    prompt (mapcar #'car choices))
                         (completing-read prompt (mapcar #'car choices) nil t)))
               (decision (or (cdr (assoc picked choices)) "rejected")))
          (dsh-emash--reply-interaction item (emash-ht "kind" "result" "value" decision)))
      (quit
       (dsh-emash--reply-interaction item (emash-ht "kind" "result" "value" "rejected"))))))

(defun dsh-emash--read-single-question (q idx total &optional origin)
  "Prompt user for one dsh AskUserQuestionItem Q (IDX of TOTAL)."
  (let* ((qid (emash-hash-get q "id"))
         (qtext (or (emash-hash-get q "question") "Question"))
         (multi (eq (emash-hash-get q "multiSelect") t))
         (opts (emash-hash-get q "options"))
         (labels nil))
    (when (sequencep opts)
      (seq-doseq (o opts)
        (when-let* ((lbl (emash-hash-get o "label")))
          (push lbl labels))))
    (setq labels (nreverse labels))
    (let* ((prefix (if (> total 1) (format "Question %d/%d: " idx total) ""))
           (prompt (format "%s%s%s%s: " (or origin "") prefix qtext
                           (if multi " (comma-separated, empty to skip)"
                             " (empty to skip)"))))
      (cond
       ((functionp emash-composer-question-reader)
        (let ((ans (funcall emash-composer-question-reader prompt labels multi)))
          (cond
           ((or (null ans) (equal ans ""))
            (emash-ht "id" qid "selected" []))
           ((listp ans)
            (emash-ht "id" qid "selected" (vconcat ans)))
           ((member ans labels)
            (emash-ht "id" qid "selected" (vector ans)))
           (t
            (emash-ht "id" qid "selected" [] "custom" ans)))))
       ((and labels multi)
        (let* ((picked (completing-read-multiple prompt labels nil nil))
               (known (cl-remove-if-not (lambda (s) (member s labels)) picked))
               (custom (cl-remove-if (lambda (s) (member s labels)) picked))
               (obj (emash-ht "id" qid "selected" (vconcat known))))
          (when custom
            (puthash "custom" (string-join custom ", ") obj))
          obj))
       (labels
        (let ((picked (completing-read prompt labels nil nil)))
          (cond
           ((string-empty-p (string-trim picked))
            (emash-ht "id" qid "selected" []))
           ((member picked labels)
            (emash-ht "id" qid "selected" (vector picked)))
           (t
            (emash-ht "id" qid "selected" [] "custom" picked)))))
       (t
        (let ((typed (read-string prompt)))
          (if (string-empty-p (string-trim typed))
              (emash-ht "id" qid "selected" [])
            (emash-ht "id" qid "selected" [] "custom" typed))))))))

(defun dsh-emash--prompt-question-item (item)
  "Interactively resolve queued dsh question waterfall ITEM."
  (let* ((req (plist-get item :request))
         (questions (emash-hash-get req "questions"))
         (qlist (if (sequencep questions) (append questions nil) nil))
         (total (length qlist)))
    (condition-case nil
        (let ((answers nil)
              (idx 0))
          (dolist (q qlist)
            (setq idx (1+ idx))
            (push (dsh-emash--read-single-question
                   q idx total (when (plist-get item :round)
                                 (concat (plist-get item :title) " · "))) answers))
          (dsh-emash--reply-interaction
           item (emash-ht "kind" "result" "value" (emash-ht "answers" (vconcat (nreverse answers))))))
      (quit
       (dsh-emash--reply-interaction
        item (emash-ht "kind" "rejected"
                  "error" (emash-ht "name" "cancelled"
                                    "message" "User abandoned the questions")))))))

(defun dsh-emash-input-handle-waterfall (event-name event-id agent-id request)
  "Handle dsh `$events' waterfall EVENT-NAME via shared composer queue."
  (let* ((chat-buf (and agent-id (gethash agent-id dsh-emash--chat-buffers)))
         (cid dsh-emash-dsh--client-id)
         (job (and (buffer-live-p chat-buf) (buffer-local-value 'emash-agent-current chat-buf)))
         (round (and job (emash-agent-task-round job)))
         (origin (if job (format "%s #%d · %s · %s · " (emash-agent-task-name job) round
                                 (emash-agent-task-cwd job) (emash-agent-task-title job)) "")))
    (cond
     ((and job (not (emash-agent-active-p job round)))
      (dsh-emash-dsh-events-result
       cid event-id (emash-ht "kind" "rejected" "error"
                              (emash-ht "name" "cancelled" "message" "Session closed")) nil))
     ((equal event-name "approval/request")
      (when job (emash-agent-update job round 'permission))
      (let* ((tool-name (or (emash-hash-get request "toolName") "tool"))
             (cmd (dsh-emash--extract-command chat-buf request))
             (reason (dsh-emash--localized-reason request))
             (title (format "%s: %s" tool-name reason))
             (policy (if (buffer-live-p chat-buf)
                         (buffer-local-value 'emash-auto-approve-policy chat-buf)
                       emash-auto-approve-policy)))
        (if (and (not job) policy (emash-composer-should-auto-approve-p tool-name cmd policy))
            (dsh-emash-dsh-events-result
             cid event-id (emash-ht "kind" "result" "value" "allowed-once") nil)
          (emash-composer-enqueue-or-prompt
           (list :id event-id :round round
                 :tag 'dsh
                 :kind 'approval
                 :client-id cid
                 :buffer chat-buf
                 :title (concat origin title)
                 :request request
                 :prompt-fn #'dsh-emash--prompt-approval-item
                 :cancel-fn (lambda (it)
                              (dsh-emash-dsh-events-result
                               (plist-get it :client-id) (plist-get it :id)
                               (emash-ht "kind" "result" "value" "rejected") nil))
                 :auto-approve-fn
                 (lambda (it pol)
                   (when (eq (plist-get it :kind) 'approval)
                     (let* ((r (plist-get it :request))
                            (tname (or (emash-hash-get r "toolName") "tool"))
                            (c (dsh-emash--extract-command (plist-get it :buffer) r)))
                       (when (emash-composer-should-auto-approve-p tname c pol)
                         (dsh-emash-dsh-events-result
                          (plist-get it :client-id) (plist-get it :id)
                          (emash-ht "kind" "result" "value" "allowed-once") nil)
                         t)))))
           (functionp emash-composer-permission-reader)))))
     ((equal event-name "user-questions/request")
      (when job (emash-agent-update job round 'input-needed))
      (emash-composer-enqueue-or-prompt
       (list :id event-id :round round
             :tag 'dsh
             :kind 'question
             :client-id cid
             :buffer chat-buf
             :title (concat origin "AskUserQuestion")
             :request request
             :prompt-fn #'dsh-emash--prompt-question-item
             :cancel-fn (lambda (it)
                          (dsh-emash-dsh-events-result
                           (plist-get it :client-id) (plist-get it :id)
                           (emash-ht "kind" "rejected"
                                     "error" (emash-ht "name" "cancelled"
                                                       "message" "Buffer closed"))
                           nil)))
       (functionp emash-composer-question-reader))))))

;;; Lifecycle & transport callback wiring

(defun dsh-emash--refresh-slash-catalog (buf sid)
  "Fetch `commands/list' and `skills/list' for SID into BUF."
  (dsh-emash-dsh-commands-list
   sid
   (lambda (ok val)
     (when (and ok (buffer-live-p buf))
       (with-current-buffer buf
         (setq dsh-emash--available-commands val)))))
  (dsh-emash-dsh-skills-list
   sid
   (lambda (ok val)
     (when (and ok (buffer-live-p buf))
       (with-current-buffer buf
         (setq dsh-emash--available-skills
               (emash-hash-get val "skills")))))))

(defun dsh-emash--apply-default-model (buf sid)
  "Apply `dsh-emash-default-model' / `dsh-emash-default-effort' to SID in BUF."
  (when (and (or dsh-emash-default-model dsh-emash-default-effort)
             (buffer-live-p buf))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (when (and ok (buffer-live-p buf) (hash-table-p cat))
         (let* ((groups (emash-hash-get cat "groups"))
                (def (emash-hash-get cat "default"))
                (want-prov (or dsh-emash-default-provider
                               (and def (emash-hash-get def "provider"))))
                (want-model (or dsh-emash-default-model
                                (and def (emash-hash-get def "model"))))
                (matched-prov nil)
                (matched-effort nil))
           (when (and want-model (sequencep groups))
             (seq-doseq (grp groups)
               (let ((gid (emash-hash-get grp "id"))
                     (models (emash-hash-get grp "models")))
                 (when (and (or (null want-prov) (equal gid want-prov))
                            (sequencep models))
                   (seq-doseq (m models)
                     (when (equal (emash-hash-get m "id") want-model)
                       (setq matched-prov gid)
                       (let* ((reas (emash-hash-get m "reasoning"))
                              (effs (and reas (emash-hash-get reas "efforts")))
                              (def-eff (and reas (emash-hash-get reas "defaultEffort"))))
                         (when (and dsh-emash-default-effort (sequencep effs))
                           (seq-doseq (e effs)
                             (when (equal (emash-hash-get e "id")
                                          dsh-emash-default-effort)
                               (setq matched-effort dsh-emash-default-effort))))
                         (unless matched-effort
                           (setq matched-effort def-eff)))))))))
           (when matched-prov
             (dsh-emash-dsh-select-model
              sid matched-prov want-model matched-effort
              (lambda (sel-ok res)
                (when (and sel-ok (buffer-live-p buf))
                  (with-current-buffer buf
                    (when-let* ((selected (emash-hash-get res "selected")))
                      (setq dsh-emash--model-selection selected)
                      (force-mode-line-update)))))))))))))

(setq dsh-emash-dsh-session-buffer-fn
      (lambda (sid) (gethash sid dsh-emash--chat-buffers)))
(setq dsh-emash-dsh-host-needed-fn #'dsh-emash--host-needed-p)
(setq dsh-emash-dsh-interaction-handler #'dsh-emash-input-handle-waterfall)
(setq dsh-emash-dsh-follow-lost-fn #'emash-agent-close)
(setq dsh-emash-dsh-interaction-cancel-fn
      (lambda (eid)
        (emash-composer-cancel-by-id eid 'dsh dsh-emash-dsh--client-id)
        (maphash (lambda (_ buf)
                   (when (buffer-live-p buf) (dsh-emash--worker-resume buf)))
                 dsh-emash--chat-buffers)))
(setq dsh-emash-dsh-generation-retired-fn
      (lambda ()
        (emash-composer-drop-by-tag 'dsh)
        (maphash (lambda (_ buf)
                   (when (buffer-live-p buf)
                     (with-current-buffer buf (emash-agent-close))))
                 dsh-emash--chat-buffers)))

(setq dsh-emash-dsh-commands-changed-fn
      (lambda ()
        (maphash (lambda (sid buf)
                   (when (buffer-live-p buf)
                     (dsh-emash--refresh-slash-catalog buf sid)))
                 dsh-emash--chat-buffers)))

(setq dsh-emash-dsh-projection-fn
      (lambda (sid key val)
        (when-let* ((buf (gethash sid dsh-emash--chat-buffers))
                    ((buffer-live-p buf)))
          (with-current-buffer buf
            (when (equal key "userQuestions")
              (setq dsh-emash--session-questions val))
            (dsh-emash-render-apply-projection key val)))))

(setq dsh-emash-dsh-follow-snapshot-fn
      (lambda (buf snapshot)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (let ((initial (zerop dsh-emash--anchor-seq))
                  (load-all dsh-emash--load-all))
              (setq dsh-emash--load-all nil)
              (when-let* ((projs (emash-hash-get snapshot "projections"))
                          (vals (emash-hash-get projs "values")))
                (setq dsh-emash--session-questions
                      (emash-hash-get vals "userQuestions")))
              (dsh-emash-render-apply-snapshot snapshot load-all)
              (when-let* ((ready dsh-emash--worker-ready))
                (setq dsh-emash--worker-ready nil)
                (when (emash-agent-active-p emash-agent-current 1)
                  (funcall ready)))
              (when initial
                (goto-char (point-max))))))))

(setq dsh-emash-dsh-follow-event-fn
      (lambda (buf event)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (let ((seq (emash-hash-get event "seq")))
              (when (and emash-agent-current (integerp seq)
                         (> seq dsh-emash--anchor-seq))
                (dsh-emash--worker-event (emash-hash-get event "type")
                                         (emash-hash-get event "data"))))
            (dsh-emash-render-handle-event event)))))

(setq dsh-emash-dsh-follow-stream-fn
      (lambda (buf frame)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (dsh-emash-render-handle-assistant-stream frame)))))

;;; Buffer preparation & interactive chat commands

(defun dsh-emash--prepare-chat-buffer (session-id cwd &optional title)
  "Return a fresh initialized `dsh-emash-mode' chat buffer."
  (let ((buf (generate-new-buffer (dsh-emash--buffer-name session-id title))))
    (with-current-buffer buf
      (setq default-directory (file-name-as-directory (expand-file-name cwd)))
      (dsh-emash-mode))
    buf))

(defun dsh-emash--bind-session (buf session-id cwd &optional title)
  "Bind chat buffer BUF to SESSION-ID in CWD."
  (with-current-buffer buf
    (setq default-directory (file-name-as-directory (expand-file-name cwd))
          dsh-emash--session-id session-id
          emash-transcript--title title)
    (puthash session-id buf dsh-emash--chat-buffers)))

(defun dsh-emash-reload-session (&optional load-all)
  "Clear transcript and reload it from dsh `session/follow'.
With prefix argument LOAD-ALL (`C-u C-c C-r'), request fuller history."
  (interactive "P")
  (when emash-agent-current (user-error "This session is managed by Emash delegation"))
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id))
    (let ((inhibit-read-only t)
          (buffer-undo-list t))
      (erase-buffer))
    (emash-transcript-reset-state)
    (emash-composer-setup)
    (setq dsh-emash--load-all (and load-all t))
    (dsh-emash-dsh-follow-connect buf sid (and load-all t))
    (dsh-emash--refresh-slash-catalog buf sid)))

(defun dsh-emash--send-prompt (buf sid raw text mode)
  "Submit TEXT (from RAW) to dsh SID in BUF with MODE (`queue' or `steer')."
  (let ((req-id (dsh-emash-dsh--next-id "msg"))
        (round (buffer-local-value 'dsh-emash--worker-round buf)))
    (with-current-buffer buf
      (push req-id dsh-emash--pending-user-ids)
      (setq emash-transcript--busy t
            emash-transcript--last-user-text text)
      (dsh-emash--reset-step-stream-tracking)
      (setq dsh-emash--turn-usage nil)
      (emash-transcript-user-message text)
      (force-mode-line-update))
    (dsh-emash-dsh-session-prompt
     sid req-id text mode
     (lambda (ok res)
       (when (and (not ok) (buffer-live-p buf))
         (with-current-buffer buf
           (setq dsh-emash--pending-user-ids
                 (delete req-id dsh-emash--pending-user-ids))
           (when (or (not round) (emash-agent-active-p emash-agent-current round))
             (emash-transcript-error (dsh-emash-dsh-error-message res)))
           (if round
               (emash-agent-update emash-agent-current round 'error "prompt_failed")
             (when (string-empty-p (string-trim (emash-composer-text)))
               (emash-composer-replace raw)))))))))

(defun dsh-emash-send-or-cancel (&optional steer)
  "Submit input, queue/steer if busy, or cancel if busy with empty input.
With prefix argument STEER (`C-u C-c C-c') while busy, steers the running turn."
  (interactive "P")
  (when emash-agent-current (user-error "This session is managed by Emash delegation"))
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let* ((raw (emash-composer-text))
         (text (string-trim raw))
         (buf (current-buffer))
         (sid dsh-emash--session-id))
    (cond
     ((and emash-transcript--busy (string-empty-p text))
      (dsh-emash-cancel))
     ((string-empty-p text)
      (message "Please enter a message"))
     ((string-prefix-p "/" text)
      (emash-composer-record-history text)
      (emash-composer-clear)
      (dsh-emash-dsh-commands-execute
       sid text
       (lambda (ok val)
         (when (buffer-live-p buf)
           (cond
            ((not ok)
             (with-current-buffer buf
               (emash-transcript-error (dsh-emash-dsh-error-message val))
               (when (string-empty-p (string-trim (emash-composer-text)))
                 (emash-composer-replace raw))))
            ((null val)
             (dsh-emash--send-prompt buf sid raw text
                                     (if (and steer emash-transcript--busy)
                                         "steer" "queue"))))))))
     (t
      (emash-composer-record-history text)
      (emash-composer-clear)
      (dsh-emash--send-prompt buf sid raw text
                              (if (and steer emash-transcript--busy)
                                  "steer" "queue"))))))

(defun dsh-emash-cancel ()
  "Cancel the running turn in the current session."
  (interactive)
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (dsh-emash-dsh-session-cancel
   dsh-emash--session-id
   (lambda (ok val)
     (if ok
         (message "Cancellation requested")
       (message "Cancel failed: %s" (dsh-emash-dsh-error-message val))))))

(defun dsh-emash-select-model ()
  "Switch active model (and optional effort) via `session/modelCatalog'."
  (interactive)
  (when emash-agent-current (user-error "This session is managed by Emash delegation"))
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id)
        (cur dsh-emash--model-selection))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch model catalog: %s"
                    (dsh-emash-dsh-error-message cat))
         (let* ((groups (emash-hash-get cat "groups"))
                (cur-model (and cur (emash-hash-get cur "model")))
                (cur-eff (and cur (emash-hash-get cur "reasoningEffort")))
                (choices nil))
           (when (sequencep groups)
             (seq-doseq (grp groups)
               (let ((gid (emash-hash-get grp "id"))
                     (gname (or (emash-hash-get grp "name")
                                (emash-hash-get grp "id")))
                     (models (emash-hash-get grp "models")))
                 (when (sequencep models)
                   (seq-doseq (m models)
                     (let* ((mid (emash-hash-get m "id"))
                            (mname (or (emash-hash-get m "name") mid))
                            (reas (emash-hash-get m "reasoning"))
                            (label (format "%s / %s" gname mname)))
                       (push (list label gid mid reas) choices)))))))
           (setq choices (nreverse choices))
           (unless choices
             (user-error "No models available in dsh catalog"))
           (condition-case nil
               (let* ((picked (completing-read
                               (format "Model (current: %s): " (or cur-model "-"))
                               (mapcar #'car choices) nil t))
                      (entry (assoc picked choices))
                      (prov (nth 1 entry))
                      (mid (nth 2 entry))
                      (reas (nth 3 entry))
                      (efforts (and reas (emash-hash-get reas "efforts")))
                      (def-eff (and reas (emash-hash-get reas "defaultEffort")))
                      (effort nil))
                 (when (and (sequencep efforts) (> (length efforts) 0))
                   (let ((ec nil))
                     (seq-doseq (e efforts)
                       (let* ((eid (emash-hash-get e "id"))
                              (ename (or (emash-hash-get e "name") eid)))
                         (push (cons ename eid) ec)))
                     (setq ec (nreverse ec))
                     (let* ((default-lbl (or (car (rassoc (or (and (equal mid cur-model) cur-eff)
                                                              def-eff)
                                                          ec))
                                             (caar ec)))
                            (epick (completing-read
                                    (format "Reasoning effort for %s: " mid)
                                    (mapcar #'car ec) nil t nil nil default-lbl)))
                       (setq effort (cdr (assoc epick ec))))))
                 (dsh-emash-dsh-select-model
                  sid prov mid effort
                  (lambda (sel-ok res)
                    (if sel-ok
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (when-let* ((sel (emash-hash-get res "selected")))
                              (setq dsh-emash--model-selection sel)
                              (force-mode-line-update))
                            (message "Model set to %s%s"
                                     mid (if effort (format " (%s)" effort) ""))))
                      (message "Failed to switch model: %s"
                               (dsh-emash-dsh-error-message res))))))
             (quit (message "Model selection cancelled")))))))))

(defun dsh-emash-select-effort ()
  "Switch reasoning effort for the current session's active model."
  (interactive)
  (when emash-agent-current (user-error "This session is managed by Emash delegation"))
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id)
        (cur dsh-emash--model-selection))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch model catalog: %s"
                    (dsh-emash-dsh-error-message cat))
         (let* ((def (emash-hash-get cat "default"))
                (prov (or (and cur (emash-hash-get cur "provider"))
                          (and def (emash-hash-get def "provider"))))
                (mid (or (and cur (emash-hash-get cur "model"))
                         (and def (emash-hash-get def "model"))))
                (cur-eff (and cur (emash-hash-get cur "reasoningEffort")))
                (groups (emash-hash-get cat "groups"))
                (efforts nil))
           (when (and prov mid (sequencep groups))
             (seq-doseq (grp groups)
               (when (equal (emash-hash-get grp "id") prov)
                 (when-let* ((models (emash-hash-get grp "models")))
                   (seq-doseq (m models)
                     (when (equal (emash-hash-get m "id") mid)
                       (when-let* ((reas (emash-hash-get m "reasoning")))
                         (setq efforts (emash-hash-get reas "efforts")))))))))
           (if (not (and (sequencep efforts) (> (length efforts) 0)))
               (message "Model `%s' has no reasoning effort options" (or mid "-"))
             (condition-case nil
                 (let ((ec nil))
                   (seq-doseq (e efforts)
                     (let* ((eid (emash-hash-get e "id"))
                            (ename (or (emash-hash-get e "name") eid)))
                       (push (cons ename eid) ec)))
                   (setq ec (nreverse ec))
                   (let* ((picked (completing-read
                                   (format "Effort for %s (current: %s): "
                                           mid (or cur-eff "-"))
                                   (mapcar #'car ec) nil t))
                          (val (cdr (assoc picked ec))))
                     (when val
                       (dsh-emash-dsh-select-model
                        sid prov mid val
                        (lambda (sel-ok res)
                          (if sel-ok
                              (when (buffer-live-p buf)
                                (with-current-buffer buf
                                  (when-let* ((sel (emash-hash-get res "selected")))
                                    (setq dsh-emash--model-selection sel)
                                    (force-mode-line-update))
                                  (message "Reasoning effort set to %s" val)))
                            (message "Failed to update effort: %s"
                                     (dsh-emash-dsh-error-message res))))))))
               (quit (message "Effort selection cancelled"))))))))))

(defun dsh-emash-select-mode ()
  "Switch the dsh permission preset via `permissionPresets/catalog'."
  (interactive)
  (when emash-agent-current (user-error "This session is managed by Emash delegation"))
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((sid dsh-emash--session-id)
        (cur dsh-emash--permission-preset))
    (dsh-emash-dsh-permission-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch permission presets: %s"
                    (dsh-emash-dsh-error-message cat))
         (let ((options (emash-hash-get cat "options"))
               (choices nil))
           (when (sequencep options)
             (seq-doseq (opt options)
               (let* ((val (emash-hash-get opt "value"))
                      (name (or (emash-hash-get opt "name") val))
                      (desc (emash-hash-get opt "description"))
                      (label (if (and (stringp desc) (not (string-empty-p desc)))
                                 (format "%s — %s" name desc)
                               name)))
                 (push (cons label val) choices))))
           (setq choices (nreverse choices))
           (if (null choices)
               (message "No permission presets available")
             (condition-case nil
                 (let* ((picked (completing-read
                                 (format "Permission preset (current: %s): "
                                         (or cur "-"))
                                 (mapcar #'car choices) nil t))
                        (val (cdr (assoc picked choices))))
                   (when val
                     (dsh-emash-dsh-commands-execute
                      sid (concat "/permission " val)
                      (lambda (exec-ok exec-res)
                        (if exec-ok
                            (message "Permission preset set to %s" val)
                          (message "Failed to set permission preset: %s"
                                   (dsh-emash-dsh-error-message exec-res)))))))
               (quit (message "Permission selection cancelled"))))))))))

;;;###autoload
(defun dsh-emash-answer-permission ()
  "Answer next pending approval/question (checking `continued' questions too)."
  (interactive)
  (let ((buf (when (derived-mode-p 'dsh-emash-mode) (current-buffer))))
    (if (> (emash-composer-pending-count) 0)
        (emash-composer-answer-pending buf)
      (let* ((active (and buf dsh-emash--session-questions
                          (emash-hash-get dsh-emash--session-questions "active")))
             (continued nil))
        (when (sequencep active)
          (seq-doseq (q active)
            (when (equal (emash-hash-get q "state") "continued")
              (push q continued))))
        (setq continued (nreverse continued))
        (if (null continued)
            (user-error "No pending approval or question requests")
          (let* ((entry (car continued))
                 (call-id (emash-hash-get entry "callId"))
                 (qs (emash-hash-get entry "questions"))
                 (qlist (if (sequencep qs) (append qs nil) nil))
                 (total (length qlist))
                 (answers nil)
                 (idx 0))
            (dolist (q qlist)
              (setq idx (1+ idx))
              (push (dsh-emash--read-single-question q idx total) answers))
            (dsh-emash-dsh-question-answer
             dsh-emash--session-id call-id (vconcat (nreverse answers))
             (lambda (ok val)
               (if (and ok (eq val t))
                   (message "Submitted late answer")
                 (message "Question answer not accepted: %s"
                          (dsh-emash-dsh-error-message val)))))))))))

(defalias 'dsh-emash-toggle-auto-approve #'emash-composer-toggle-auto-approve)

;;; Session list (`*dsh-emash-sessions*')

(defun dsh-emash-session-render (sessions)
  "Render dsh SESSIONS sequence into `*dsh-emash-sessions*'."
  (let ((items nil))
    (when (sequencep sessions)
      (seq-doseq (s sessions)
        (unless (equal (emash-hash-get s "origin") "subagent")
          (let* ((projs (emash-hash-get s "projections"))
                 (vals (and (hash-table-p projs) (emash-hash-get projs "values")))
                 (title (seq-find #'stringp
                                  (list (emash-hash-get vals "title")
                                        (emash-hash-get s "title"))
                                  "Untitled"))
                 (cwd (emash-hash-get s "cwd")))
            (push (list :id (or (emash-hash-get s "sessionId") "")
                        :cwd (if (stringp cwd) cwd "")
                        :title title
                        :updated (emash-hash-get s "updatedAt")
                        :running (eq (emash-hash-get s "running") t))
                  items)))))
    (emash-session-render
     (nreverse items)
     :heading "dsh-emash Sessions"
     :help "   [RET: open  c: new  r: rename  a: archive  w: web  g: refresh  q: quit]\n")))

(defun dsh-emash-session-rename-at-point ()
  "Rename the dsh session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'emash-session-id))
        (cur (get-text-property (point) 'emash-session-title)))
    (unless sid (user-error "No session on this line"))
    (let ((title (string-trim (read-string "Rename session: " cur))))
      (when (string-empty-p title)
        (user-error "Title cannot be empty"))
      (dsh-emash-dsh-session-rename
       sid title
       (lambda (ok val)
         (if ok
             (progn
               (message "Renamed session to %s" title)
               (dsh-emash-session-refresh))
           (message "Rename failed: %s" (dsh-emash-dsh-error-message val))))))))

(defun dsh-emash-session-archive-at-point ()
  "Archive the dsh session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'emash-session-id))
        (title (get-text-property (point) 'emash-session-title)))
    (unless sid (user-error "No session on this line"))
    (when (y-or-n-p (format "Archive session \"%s\"? " (or title sid)))
      (dsh-emash-dsh-archive-session
       sid
       (lambda (ok val)
         (if ok
             (progn
               (message "Archived session \"%s\"" (or title sid))
               (dsh-emash-session-refresh))
           (message "Archive failed: %s" (dsh-emash-dsh-error-message val))))))))

(defun dsh-emash-session-refresh ()
  "Fetch latest session list from dsh and repaint `*dsh-emash-sessions*'."
  (interactive)
  (let ((buf (get-buffer-create dsh-emash-session-buffer-name))
        (cwd (or (and (get-buffer dsh-emash-session-buffer-name)
                      (buffer-local-value 'emash-session--cwd
                                          (get-buffer dsh-emash-session-buffer-name)))
                 default-directory)))
    (with-current-buffer buf
      (unless (derived-mode-p 'emash-session-list-mode)
        (emash-session-list-mode))
      (let ((map (copy-keymap emash-session-list-mode-map)))
        (define-key map (kbd "r") #'dsh-emash-session-rename-at-point)
        (define-key map (kbd "a") #'dsh-emash-session-archive-at-point)
        (define-key map (kbd "w") #'dsh-emash-open-web)
        (use-local-map map))
      (setq-local emash-session--cwd cwd
                  emash-session--open-fn #'dsh-emash-open-session
                  emash-session--new-fn #'dsh-emash-new-session
                  emash-session--refresh-fn #'dsh-emash-session-refresh)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Loading sessions from dsh…\n"
                            'face 'emash-meta-face))))
    (dsh-emash-dsh-ensure
     (lambda (ok err)
       (if (not ok)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (let ((inhibit-read-only t))
                 (erase-buffer)
                 (insert (propertize
                          (format "Failed to connect to dsh: %s\n"
                                  (dsh-emash-dsh-error-message err))
                          'face 'emash-tool-error-face)))))
         (dsh-emash-dsh-session-list
          (lambda (list-ok res)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (if list-ok
                    (dsh-emash-session-render (emash-hash-get res "items"))
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert (propertize
                             (format "session/list failed: %s\n"
                                     (dsh-emash-dsh-error-message res))
                             'face 'emash-tool-error-face)))))))))))
    (pop-to-buffer buf)))

;;; Top-level entrypoints

;;;###autoload
(defun dsh-emash ()
  "Open the dsh-emash session list."
  (interactive)
  (let ((cwd (emash-chat-default-cwd)))
    (with-current-buffer (get-buffer-create dsh-emash-session-buffer-name)
      (setq-local emash-session--cwd cwd))
    (dsh-emash-session-refresh)))

;;;###autoload
(defun dsh-emash-new-session (&optional cwd)
  "Start a new DeepSeek Harness session in CWD (defaults to project root)."
  (interactive)
  (let ((dir (expand-file-name (or cwd (emash-chat-default-cwd)))))
    (message "Starting new dsh session in %s…" (abbreviate-file-name dir))
    (dsh-emash-dsh-ensure
     (lambda (ok err)
       (if (not ok)
           (message "dsh-emash connect failed: %s"
                    (dsh-emash-dsh-error-message err))
         (dsh-emash-dsh-session-create
          dir
          (lambda (new-ok res)
            (if (not new-ok)
                (message "session/create failed: %s"
                         (dsh-emash-dsh-error-message res))
              (let* ((sid (emash-hash-get res "sessionId"))
                     (buf (dsh-emash--prepare-chat-buffer sid dir "New Session")))
                (dsh-emash--bind-session buf sid dir "New Session")
                (dsh-emash-dsh-follow-connect buf sid)
                (dsh-emash--refresh-slash-catalog buf sid)
                (dsh-emash--apply-default-model buf sid)
                (with-current-buffer buf
                  (goto-char (point-max)))
                (pop-to-buffer buf))))
          dsh-emash-default-agent-preset))))))

;;;###autoload
(defun dsh-emash-open-session (session-id &optional cwd title)
  "Open existing dsh SESSION-ID in a chat buffer and replay its history."
  (interactive "sSession ID: ")
  (let ((existing (gethash session-id dsh-emash--chat-buffers)))
    (if (buffer-live-p existing)
        (pop-to-buffer existing)
      (let* ((dir (expand-file-name (or cwd (emash-chat-default-cwd))))
             (buf (dsh-emash--prepare-chat-buffer session-id dir title)))
        (pop-to-buffer buf)
        (dsh-emash-dsh-ensure
         (lambda (ok err)
           (when (buffer-live-p buf)
             (if (not ok)
                 (with-current-buffer buf
                   (emash-transcript-error (dsh-emash-dsh-error-message err)))
               (dsh-emash--bind-session buf session-id dir title)
               (dsh-emash-dsh-follow-connect buf session-id)
               (dsh-emash--refresh-slash-catalog buf session-id)))))))))

;;;###autoload
(defun dsh-emash-open-web ()
  "Open the dsh web UI in the default browser."
  (interactive)
  (dsh-emash-dsh-ensure
   (lambda (ok err)
     (if (not ok)
         (message "dsh-emash connect failed: %s"
                  (dsh-emash-dsh-error-message err))
       (let* ((base (dsh-emash-dsh--base-url))
              (tok (dsh-emash-dsh--resolve-token))
              (url (if tok (format "%s/?token=%s" base tok) base)))
         (browse-url url)
         (message "Opened %s" base))))))

;;;###autoload
(defun dsh-emash-disconnect ()
  "Disconnect dsh streams and stop the managed `dsh web' process if any."
  (interactive)
  (maphash (lambda (_sid buf)
             (when (buffer-live-p buf)
               (with-current-buffer buf (when emash-agent-current (emash-agent-close)))
               (dsh-emash-dsh-follow-disconnect buf)))
           dsh-emash--chat-buffers)
  (dsh-emash-dsh-host-disconnect)
  (if (dsh-emash-dsh-stop-server)
      (message "dsh-emash disconnected and stopped managed server")
    (message "dsh-emash disconnected")))

;;;###autoload
(defun dsh-emash-reload ()
  "Reload `emash-core' (if available) and `dsh-emash' source modules."
  (interactive)
  (when (fboundp 'emash-core-reload)
    (emash-core-reload))
  (let* ((dir (file-name-directory (or (locate-library "dsh-emash.el")
                                       (locate-library "dsh-emash")
                                       (user-error "Cannot locate dsh-emash source")))))
    (dolist (f '("dsh-emash-dsh.el" "dsh-emash.el"))
      (load (expand-file-name f dir) nil t))
    (when (and (derived-mode-p 'dsh-emash-mode) dsh-emash--session-id (not emash-agent-current))
      (dsh-emash-reload-session))
    (message "Reloaded dsh-emash from %s" dir)))

(provide 'dsh-emash)
;;; dsh-emash.el ends here
