;;; dsh-emash-render.el --- dsh event renderer and mode-line status -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Renders DeepSeek Harness (`dsh') `session/follow' snapshots, durable events,
;; and `assistant-stream' deltas into the chat buffer using `dsh-emash-ui' and
;; `dsh-emash-markdown', preserving `agy-emash''s clean TUI visual design.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dsh-emash-dsh)
(require 'dsh-emash-ui)
(require 'dsh-emash-markdown)

(declare-function dsh-emash-input-pending-count "dsh-emash-input" (&optional buffer))
(defvar dsh-emash-auto-approve-policy)

;;; Customization

(defcustom dsh-emash-max-tool-output-chars 16000
  "Maximum characters kept in a single tool/thinking card body (nil disables).
When exceeded, head and tail are preserved with a truncation marker."
  :type '(choice (integer :tag "Max characters")
                 (const :tag "Unlimited" nil))
  :group 'dsh-emash)

(defcustom dsh-emash-max-replay-turns 20
  "Maximum recent user turns rendered when loading a session (nil loads all).
Press `C-u C-c C-r' in a chat buffer to load full history."
  :type '(choice (integer :tag "Recent turns")
                 (const :tag "Load all turns" nil))
  :group 'dsh-emash)

;;; Buffer-local render & projection state

(defvar-local dsh-emash-render--busy nil
  "Non-nil while a prompt turn is running.")

(defvar-local dsh-emash-render--anchor-seq 0
  "Highest durable event seq already rendered or consumed in this buffer.")

(defvar-local dsh-emash-render--stream-revision nil
  "Last accepted `assistant-stream' revision.")

(defvar-local dsh-emash-render--stream-attempt nil
  "Active `assistant-stream' attempt plist (:id :turn :step :next-index).")

(defvar-local dsh-emash-render--stream-blocks nil
  "Map from stream block index to (ACCUMULATED-TEXT . CLOSED-P).")

(defvar-local dsh-emash-render--step-streamed-text nil
  "Non-nil when live streaming inserted assistant text in active step.")

(defvar-local dsh-emash-render--step-streamed-thought nil
  "Non-nil when live streaming inserted reasoning in active step.")

(defvar-local dsh-emash-render--stream-start nil
  "Marker at the beginning of the current streaming assistant reply.")

(defvar-local dsh-emash-render--stream-raw ""
  "Raw Markdown accumulated for the current assistant reply (used for Copy).")

(defvar-local dsh-emash-render--stream-pending ""
  "Unflushed assistant text chunks waiting for the 50ms coalesce timer.")

(defvar-local dsh-emash-render--stream-timer nil
  "Active coalesce timer for assistant text chunks.")

(defvar-local dsh-emash-render--thought-id nil
  "Block ID of the active thinking fragment in the current turn.")

(defvar-local dsh-emash-render--thought-text ""
  "Accumulated reasoning text for the active thinking fragment.")

(defvar-local dsh-emash-render--thought-counter 0
  "Monotonic counter for thinking block IDs in this buffer.")

(defvar-local dsh-emash-render--tools nil
  "Hash-table mapping callId to stored tool call plist.")

(defvar-local dsh-emash-render--turn-usage nil
  "Usage hash-table accumulated for the active turn.")

(defvar-local dsh-emash-render--model-selection nil
  "Current model selection hash-table (`provider', `model', `reasoningEffort').")

(defvar-local dsh-emash-render--permission-preset nil
  "Current permission preset name from `permissions' projection.")

(defvar-local dsh-emash-render--plan-state nil
  "Current plan state plist (:active BOOL :pending BOOL).")

(defvar-local dsh-emash-render--ctx-used nil
  "Latest reported context tokens used.")

(defvar-local dsh-emash-render--ctx-size nil
  "Latest reported context window size.")

(defvar-local dsh-emash-render--title nil
  "Current session title.")

(defvar dsh-emash-render-title-fn nil
  "Optional callback (TITLE) invoked in a chat buffer when its title updates.")

(defvar-local dsh-emash-render--last-user-text nil
  "Last optimistically rendered user message text (for dedup on echo).")

(defvar-local dsh-emash-render--pending-user-ids nil
  "List of optimistic `requestId' strings awaiting server `user/message' echo.")

(defvar-local dsh-emash-render--last-block-kind nil
  "Kind of the last rendered transcript block: `user', `process', or `assistant'.")

(defvar-local dsh-emash-render--replaying nil
  "Non-nil while batch-rendering a `session/follow' snapshot.")

(defun dsh-emash-render--ensure-blank-line ()
  "Ensure a single blank line separates the previous block from the next one."
  (dsh-emash-ui-with-transcript-write
    (save-excursion
      (goto-char (dsh-emash-ui-insert-point))
      (unless (bobp)
        (cond
         ((not (eq (char-before) ?\n))
          (insert (propertize "\n\n" 'read-only t 'rear-nonsticky '(read-only))))
         ((not (and (> (point) (1+ (point-min)))
                    (eq (char-before (1- (point))) ?\n)))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))))))

(defun dsh-emash-render-reset-state ()
  "Reset all buffer-local render state for a fresh or reloaded transcript."
  (when (timerp dsh-emash-render--stream-timer)
    (cancel-timer dsh-emash-render--stream-timer))
  (dsh-emash-ui-reset-index)
  (setq dsh-emash-render--busy nil
        dsh-emash-render--anchor-seq 0
        dsh-emash-render--stream-revision nil
        dsh-emash-render--stream-attempt nil
        dsh-emash-render--stream-blocks (make-hash-table :test 'equal)
        dsh-emash-render--step-streamed-text nil
        dsh-emash-render--step-streamed-thought nil
        dsh-emash-render--stream-start nil
        dsh-emash-render--stream-raw ""
        dsh-emash-render--stream-pending ""
        dsh-emash-render--stream-timer nil
        dsh-emash-render--thought-id nil
        dsh-emash-render--thought-text ""
        dsh-emash-render--thought-counter 0
        dsh-emash-render--tools (make-hash-table :test 'equal)
        dsh-emash-render--turn-usage nil
        dsh-emash-render--last-user-text nil
        dsh-emash-render--pending-user-ids nil
        dsh-emash-render--last-block-kind nil
        dsh-emash-render--replaying nil))

(defun dsh-emash-render--truncate-output (text)
  "Truncate TEXT to `dsh-emash-max-tool-output-chars' keeping head and tail."
  (if (and (stringp text)
           (integerp dsh-emash-max-tool-output-chars)
           (> dsh-emash-max-tool-output-chars 200)
           (> (length text) dsh-emash-max-tool-output-chars))
      (let* ((limit dsh-emash-max-tool-output-chars)
             (head-len (floor (* limit 0.6)))
             (tail-len (- limit head-len))
             (omitted (- (length text) head-len tail-len)))
        (concat (substring text 0 head-len)
                (format "\n… [truncated %d chars; customize `dsh-emash-max-tool-output-chars'] …\n"
                        omitted)
                (substring text (- (length text) tail-len))))
    text))

;;; Mode-line projection (pure text, TUI-friendly)

(defun dsh-emash-render-mode-line ()
  "Return a compact, terminal-safe mode-line segment for the chat buffer."
  (let* ((sel dsh-emash-render--model-selection)
         (model-raw (or (and sel (dsh-emash-dsh--hash-get sel "model"))
                        "dsh"))
         (model (propertize model-raw 'face 'dsh-emash-prompt-face))
         (effort (and sel (dsh-emash-dsh--hash-get sel "reasoningEffort")))
         (plan-badge (when (plist-get dsh-emash-render--plan-state :active)
                       (propertize (if (plist-get dsh-emash-render--plan-state :pending)
                                       "plan…" "plan")
                                   'face 'dsh-emash-thinking-face)))
         (perm dsh-emash-render--permission-preset)
         (auto-badge (pcase (and (boundp 'dsh-emash-auto-approve-policy)
                                 dsh-emash-auto-approve-policy)
                       ('rules (propertize "AUTO:rules" 'face 'dsh-emash-tool-pending-face))
                       ('all-safe (propertize "AUTO:safe" 'face 'dsh-emash-tool-pending-face))
                       ('all (propertize "AUTO:ALL!" 'face 'dsh-emash-tool-error-face))
                       (_ nil)))
         (pending-n (if (fboundp 'dsh-emash-input-pending-count)
                        (dsh-emash-input-pending-count (current-buffer))
                      0))
         (pending-badge (when (> pending-n 0)
                          (propertize (format "APPROVAL(%d) C-c C-a" pending-n)
                                      'face 'dsh-emash-tool-pending-face)))
         (ctx (when (and (numberp dsh-emash-render--ctx-used)
                         (numberp dsh-emash-render--ctx-size)
                         (> dsh-emash-render--ctx-size 0))
                (format "%d%%%%"
                        (round (* 100.0 (/ (float dsh-emash-render--ctx-used)
                                           dsh-emash-render--ctx-size))))))
         (parts (delq nil (list (when dsh-emash-render--busy
                                  (propertize "●" 'face 'dsh-emash-tool-pending-face))
                                pending-badge
                                auto-badge
                                model effort plan-badge perm ctx))))
    (concat "<" (string-join parts " · ") ">")))

;;; Projections (`session/control' & `session/follow' snapshot)

(defun dsh-emash-render-apply-projection (key val)
  "Apply projection cell KEY with value VAL in the current chat buffer."
  (pcase key
    ("title"
     (when (and (stringp val) (not (string-empty-p (string-trim val))))
       (setq dsh-emash-render--title val)
       (when (functionp dsh-emash-render-title-fn)
         (funcall dsh-emash-render-title-fn val))))
    ("modelSelection"
     (when (hash-table-p val)
       (let ((sel (or (dsh-emash-dsh--hash-get val "next")
                      (dsh-emash-dsh--hash-get val "lastUsed"))))
         (when (hash-table-p sel)
           (setq dsh-emash-render--model-selection sel)))))
    ("contextPressure"
     (when (hash-table-p val)
       (let* ((pressure (dsh-emash-dsh--hash-get val "pressureTokens"))
              (projected (dsh-emash-dsh--hash-get val "projectedTokens"))
              (win (dsh-emash-dsh--hash-get val "contextWindow"))
              (used (and (numberp pressure) (> pressure 0)
                         (or (and (numberp projected) (> projected 0) projected)
                             pressure))))
         (when (and used (numberp win) (> win 0))
           (setq dsh-emash-render--ctx-used used
                 dsh-emash-render--ctx-size win)))))
    ("permissions"
     (when (hash-table-p val)
       (when-let* ((cur (dsh-emash-dsh--hash-get val "currentValue")))
         (setq dsh-emash-render--permission-preset cur))))
    ("plan"
     (when (hash-table-p val)
       (setq dsh-emash-render--plan-state
             (list :active (eq (dsh-emash-dsh--hash-get val "active") t)
                   :pending (eq (dsh-emash-dsh--hash-get val "pending") t))))))
  (force-mode-line-update))

;;; User messages (left rail via `line-prefix', never copied with text)

(defun dsh-emash-render-user-message (text)
  "Insert user-authored TEXT with a terminal-safe `┃ ' left rail."
  (dsh-emash-render-flush-stream t)
  (dsh-emash-render--reset-step-stream-tracking)
  (setq dsh-emash-render--thought-id nil
        dsh-emash-render--thought-text ""
        dsh-emash-render--stream-raw ""
        dsh-emash-render--turn-usage nil)
  (let* ((trimmed (string-trim text))
         (rail (propertize "┃ "
                           'face 'dsh-emash-user-rail-face
                           'font-lock-face 'dsh-emash-user-rail-face))
         (body (propertize (concat trimmed "\n")
                           'face 'dsh-emash-user-body-face
                           'font-lock-face 'dsh-emash-user-body-face
                           'line-prefix rail
                           'wrap-prefix rail
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face
                                             line-prefix wrap-prefix))))
    (dsh-emash-ui-with-transcript-write
      (save-excursion
        (goto-char (dsh-emash-ui-insert-point))
        (unless (or (bobp) (eq (char-before) ?\n))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (unless (bobp)
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (insert body)
        (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))
    (setq dsh-emash-render--last-block-kind 'user)))

;;; Thinking blocks

(defun dsh-emash-render--thought-preview (text)
  "Return a single-line truncated preview of thinking TEXT."
  (let* ((flat (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim text)))
         (max-len 64))
    (if (> (length flat) max-len)
        (concat (substring flat 0 (- max-len 1)) "…")
      flat)))

(defun dsh-emash-render-thought-chunk (text)
  "Append thinking delta TEXT to the active thinking fragment."
  (when (and (stringp text) (not (string-empty-p text)))
    (when (eq dsh-emash-render--last-block-kind 'assistant)
      (dsh-emash-render-flush-stream t)
      (dsh-emash-render--ensure-blank-line))
    (unless dsh-emash-render--thought-id
      (setq dsh-emash-render--thought-counter
            (1+ dsh-emash-render--thought-counter)
            dsh-emash-render--thought-id
            (format "thought-%d" dsh-emash-render--thought-counter)
            dsh-emash-render--thought-text ""))
    (setq dsh-emash-render--thought-text
          (concat dsh-emash-render--thought-text text))
    (let* ((preview (dsh-emash-render--thought-preview
                     dsh-emash-render--thought-text))
           (header (concat (propertize "✶" 'face 'dsh-emash-thinking-face)
                           " "
                           (propertize "Think" 'face 'dsh-emash-tool-title-face)
                           (unless (string-empty-p preview)
                             (propertize (concat "  " preview)
                                         'face 'dsh-emash-meta-face))))
           (body (propertize (concat "  "
                                     (replace-regexp-in-string
                                      "\n" "\n  "
                                      (dsh-emash-render--truncate-output
                                       (string-trim dsh-emash-render--thought-text))))
                             'face 'dsh-emash-meta-face)))
      (dsh-emash-ui-upsert-fragment
       dsh-emash-render--thought-id
       :header header :body body :folded t)
      (setq dsh-emash-render--last-block-kind 'process))))

;;; Tool call cards (dsh tool/call + tool/result)

(defun dsh-emash-render--tool-kind (name)
  "Map dsh tool NAME to display kind (`execute', `edit', `read', etc.)."
  (pcase name
    ((or "bash" "pwsh") "execute")
    ((or "edit" "write") "edit")
    ((or "read" "web_fetch") "read")
    ((or "grep" "glob" "search" "web_search") "search")
    ("ask_user_question" "question")
    (_ "other")))

(defun dsh-emash-render--tool-title-and-loc (name args)
  "Derive (TITLE . LOCATION) from dsh tool NAME and decoded ARGS hash-table."
  (let* ((path (and (hash-table-p args)
                    (or (dsh-emash-dsh--hash-get args "file_path")
                        (dsh-emash-dsh--hash-get args "path"))))
         (cmd (and (hash-table-p args)
                   (or (dsh-emash-dsh--hash-get args "description")
                       (dsh-emash-dsh--hash-get args "command"))))
         (query (and (hash-table-p args)
                     (or (dsh-emash-dsh--hash-get args "pattern")
                         (dsh-emash-dsh--hash-get args "query")
                         (dsh-emash-dsh--hash-get args "url"))))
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
                        (_ (mapconcat #'capitalize (split-string (or name "tool") "[_-]+" t) " "))))
         (summary (cond
                   ((and (member name '("bash" "pwsh")) (stringp cmd))
                    (car (split-string (string-trim cmd) "\n")))
                   ((stringp path) (abbreviate-file-name path))
                   ((stringp query) query)
                   (t nil)))
         (title (if (and summary (not (string-empty-p summary)))
                    (format "%s  %s" pretty-name
                            (truncate-string-to-width summary 68 nil nil "…"))
                  pretty-name)))
    (cons title (and (stringp path) path))))

(defun dsh-emash-render--tool-dot (status)
  "Return a status-colored leading dot for tool STATUS."
  (pcase status
    ("completed" (propertize "●" 'face 'dsh-emash-tool-success-face))
    ("pending"   (propertize "●" 'face 'dsh-emash-tool-pending-face))
    ("stopped"   (propertize "●" 'face 'dsh-emash-meta-face))
    ((or "failed" "error" "cancelled")
     (propertize "●" 'face 'dsh-emash-tool-error-face))
    (_ (propertize "●" 'face 'dsh-emash-tool-running-face))))

(defun dsh-emash-render--diff-lcs-ops (old-vec new-vec)
  "Return list of (OP . LINE) for vectors OLD-VEC and NEW-VEC."
  (let* ((m (length old-vec))
         (n (length new-vec)))
    (if (> (* m n) 65536)
        (let ((ops nil))
          (dotimes (i m) (push (cons 'del (aref old-vec i)) ops))
          (dotimes (j n) (push (cons 'add (aref new-vec j)) ops))
          (nreverse ops))
      (let* ((cols (1+ n))
             (dp (make-vector (* (1+ m) cols) 0)))
        (cl-loop for i from (1- m) downto 0 do
                 (cl-loop for j from (1- n) downto 0 do
                          (let ((idx (+ (* i cols) j)))
                            (aset dp idx
                                  (if (equal (aref old-vec i) (aref new-vec j))
                                      (1+ (aref dp (+ (* (1+ i) cols) (1+ j))))
                                    (max (aref dp (+ (* (1+ i) cols) j))
                                         (aref dp (+ (* i cols) (1+ j)))))))))
        (let ((i 0) (j 0) (ops nil))
          (while (or (< i m) (< j n))
            (cond
             ((and (< i m) (< j n)
                   (equal (aref old-vec i) (aref new-vec j)))
              (push (cons 'ctx (aref old-vec i)) ops)
              (setq i (1+ i) j (1+ j)))
             ((and (< i m)
                   (or (= j n)
                       (>= (aref dp (+ (* (1+ i) cols) j))
                           (aref dp (+ (* i cols) (1+ j))))))
              (push (cons 'del (aref old-vec i)) ops)
              (setq i (1+ i)))
             (t
              (push (cons 'add (aref new-vec j)) ops)
              (setq j (1+ j)))))
          (nreverse ops))))))

(defun dsh-emash-render--diff-hunk-lines (old-text new-text)
  "Compute formatted diff lines and (ADDS . DELS) between OLD-TEXT and NEW-TEXT."
  (let* ((split-clean (lambda (s)
                        (when (stringp s)
                          (let ((ls (split-string s "\n")))
                            (when (and (> (length ls) 1)
                                       (string-empty-p (car (last ls))))
                              (setq ls (butlast ls)))
                            ls))))
         (old-lines (funcall split-clean old-text))
         (new-lines (funcall split-clean new-text))
         (adds 0)
         (dels 0)
         (out nil))
    (if (null old-lines)
        (dolist (ln new-lines)
          (setq adds (1+ adds))
          (push (propertize (concat "  + " ln) 'face 'dsh-emash-diff-add-face)
                out))
      (let* ((ctx 3)
             (prefix 0)
             (old-len (length old-lines))
             (new-len (length new-lines)))
        (while (and (< prefix old-len) (< prefix new-len)
                    (equal (nth prefix old-lines) (nth prefix new-lines)))
          (setq prefix (1+ prefix)))
        (let ((suffix 0))
          (while (and (< (+ prefix suffix) old-len)
                      (< (+ prefix suffix) new-len)
                      (equal (nth (- old-len 1 suffix) old-lines)
                             (nth (- new-len 1 suffix) new-lines)))
            (setq suffix (1+ suffix)))
          (let* ((ctx-pre (min ctx prefix))
                 (ctx-suf (min ctx suffix))
                 (old-mid (vconcat (cl-subseq old-lines prefix (- old-len suffix))))
                 (new-mid (vconcat (cl-subseq new-lines prefix (- new-len suffix))))
                 (ops (dsh-emash-render--diff-lcs-ops old-mid new-mid))
                 (head-ctx (cl-loop for k from 0 below ctx-pre
                                    collect (cons 'ctx (nth (+ (- prefix ctx-pre) k)
                                                            old-lines))))
                 (tail-ctx (cl-loop for k from 0 below ctx-suf
                                    collect (cons 'ctx (nth (+ (- old-len suffix) k)
                                                            old-lines))))
                 (full-ops (nconc head-ctx ops tail-ctx)))
            (let* ((len (length full-ops))
                   (keep (make-vector len nil))
                   (prev-kept nil))
              (dotimes (idx len)
                (unless (eq (car (nth idx full-ops)) 'ctx)
                  (cl-loop for k from (max 0 (- idx ctx)) to (min (1- len) (+ idx ctx))
                           do (aset keep k t))))
              (dotimes (idx len)
                (when (aref keep idx)
                  (when (and prev-kept (> (- idx prev-kept) 1))
                    (push (propertize "  ⋯" 'face 'dsh-emash-diff-context-face) out))
                  (setq prev-kept idx)
                  (pcase (car (nth idx full-ops))
                    ('del
                     (setq dels (1+ dels))
                     (push (propertize (concat "  - " (cdr (nth idx full-ops)))
                                       'face 'dsh-emash-diff-del-face)
                           out))
                    ('add
                     (setq adds (1+ adds))
                     (push (propertize (concat "  + " (cdr (nth idx full-ops)))
                                       'face 'dsh-emash-diff-add-face)
                           out))
                    (_
                     (push (propertize (concat "    " (cdr (nth idx full-ops)))
                                       'face 'dsh-emash-diff-context-face)
                           out))))))))))
    (list (nreverse out) adds dels)))

(defun dsh-emash-render--format-diff-hunks (hunks)
  "Render list of (PATH OLD-TEXT NEW-TEXT) HUNKS into aligned +/- lines."
  (let ((lines nil)
        (total-adds 0)
        (total-dels 0))
    (dolist (h hunks)
      (pcase-let* ((`(,path ,old-text ,new-text) h)
                   (res (dsh-emash-render--diff-hunk-lines old-text new-text))
                   (dlines (nth 0 res))
                   (adds (nth 1 res))
                   (dels (nth 2 res)))
        (setq total-adds (+ total-adds adds)
              total-dels (+ total-dels dels))
        (when path
          (push (propertize (concat "  " (abbreviate-file-name path))
                            'face 'dsh-emash-diff-path-face)
                lines))
        (if dlines
            (setq lines (nconc (nreverse dlines) lines))
          (push (propertize "  (no text changes)"
                            'face 'dsh-emash-diff-context-face)
                lines))))
    (when lines
      (push (propertize (format "  └ +%d -%d" total-adds total-dels)
                        'face 'dsh-emash-meta-face)
            lines)
      (dsh-emash-render--truncate-output
       (string-join (nreverse lines) "\n")))))

(defun dsh-emash-render--extract-hunks (name args meta)
  "Extract (PATH OLD-TEXT NEW-TEXT) hunks from dsh META.diffs or tool ARGS."
  (let ((diffs (and (hash-table-p meta) (dsh-emash-dsh--hash-get meta "diffs"))))
    (cond
     ((and (sequencep diffs) (> (length diffs) 0))
      (let ((hunks nil))
        (seq-doseq (d diffs)
          (push (list (dsh-emash-dsh--hash-get d "path")
                      (dsh-emash-dsh--hash-get d "oldText")
                      (dsh-emash-dsh--hash-get d "newText"))
                hunks))
        (nreverse hunks)))
     ((hash-table-p args)
      (let ((path (or (dsh-emash-dsh--hash-get args "file_path")
                      (dsh-emash-dsh--hash-get args "path"))))
        (pcase name
          ("write"
           (when-let* ((content (dsh-emash-dsh--hash-get args "content")))
             (list (list path nil content))))
          ("edit"
           (let ((old (dsh-emash-dsh--hash-get args "old_string"))
                 (new (dsh-emash-dsh--hash-get args "new_string")))
             (when (and (stringp old) (stringp new))
               (list (list path (unless (string-empty-p old) old) new)))))))))))

(defun dsh-emash-render--split-shell-status (text)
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

(defun dsh-emash-render--format-tool-body (name kind args out-text &optional meta exit-code sig reason)
  "Build indented tool card body for dsh tool NAME/KIND."
  (let ((lines nil)
        (trimmed-out (and (stringp out-text)
                          (not (string-empty-p (string-trim out-text)))
                          (dsh-emash-render--truncate-output out-text))))
    (cond
     ((equal kind "execute")
      (when-let* ((cmd (and (hash-table-p args)
                            (or (dsh-emash-dsh--hash-get args "command")
                                (dsh-emash-dsh--hash-get args "code")))))
        (push (concat "  "
                      (propertize "$ " 'face 'dsh-emash-tool-prompt-face)
                      cmd)
              lines))
      (when trimmed-out
        (push (propertize "  ────────────────────────────"
                          'face 'dsh-emash-divider-face)
              lines)
        (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
          (push (concat "  " (string-trim-right l "\r")) lines)))
      (cond
       ((and (integerp exit-code) (/= exit-code 0))
        (push (propertize (format "  ✗ exit %d" exit-code)
                          'face 'dsh-emash-tool-error-face)
              lines))
       ((stringp sig)
        (push (propertize (format "  ✗ killed by signal %s" sig)
                          'face 'dsh-emash-tool-error-face)
              lines))))
     ((and (equal kind "edit")
           (when-let* ((hunks (dsh-emash-render--extract-hunks name args meta))
                       (diff-body (dsh-emash-render--format-diff-hunks hunks)))
             (push diff-body lines)
             (when trimmed-out
               (push (propertize "  ────────────────────────────"
                                 'face 'dsh-emash-divider-face)
                     lines)
               (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
                 (push (concat "  " (string-trim-right l "\r")) lines)))
             t)))
     (t
      (when (and (hash-table-p args) (> (hash-table-count args) 0))
        (push (concat (propertize "  IN  " 'face 'dsh-emash-meta-face)
                      (json-serialize args))
              lines))
      (when trimmed-out
        (push (propertize "  OUT" 'face 'dsh-emash-meta-face) lines)
        (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
          (push (concat "  " (string-trim-right l "\r")) lines)))))
    (when (and (stringp reason) (not (string-empty-p reason)))
      (push (propertize (format "  Reason: %s" reason)
                        'face 'dsh-emash-tool-error-face)
            lines))
    (when lines
      (string-join (nreverse lines) "\n"))))

(defun dsh-emash-render--upsert-tool-card (call-id name title kind status args out-text &optional meta loc exit-code sig reason)
  "Render or update tool fragment for CALL-ID."
  (let* ((status-note (pcase status
                        ("pending" (propertize "  [pending]" 'face 'dsh-emash-tool-pending-face))
                        ("in_progress" (propertize "  …" 'face 'dsh-emash-meta-face))
                        ("stopped" (propertize "  [stopped]" 'face 'dsh-emash-meta-face))
                        ((or "failed" "error")
                         (propertize "  [failed]" 'face 'dsh-emash-tool-error-face))
                        ("cancelled" (propertize "  [cancelled]" 'face 'dsh-emash-meta-face))
                        (_ "")))
         (header (concat (dsh-emash-render--tool-dot status)
                         " "
                         (propertize title 'face 'dsh-emash-tool-title-face)
                         status-note))
         (body (dsh-emash-render--format-tool-body
                name kind args out-text meta exit-code sig reason)))
    (dsh-emash-ui-upsert-fragment
     (format "tool-%s" call-id)
     :header header
     :body body
     :folded t
     :location loc)
    (setq dsh-emash-render--last-block-kind 'process)))

(defun dsh-emash-render-tool-call (data)
  "Render a dsh `tool/call' event DATA hash-table."
  (let ((was-assistant (eq dsh-emash-render--last-block-kind 'assistant)))
    (dsh-emash-render-flush-stream t)
    (when was-assistant
      (dsh-emash-render--ensure-blank-line)))
  (setq dsh-emash-render--thought-id nil
        dsh-emash-render--thought-text "")
  (let* ((call-id (or (dsh-emash-dsh--hash-get data "callId") "tool"))
         (name (or (dsh-emash-dsh--hash-get data "name") "tool"))
         (raw-args (dsh-emash-dsh--hash-get data "arguments"))
         (args (cond
                ((hash-table-p raw-args) raw-args)
                ((and (stringp raw-args) (not (string-empty-p (string-trim raw-args))))
                 (ignore-errors (json-parse-string raw-args :object-type 'hash-table)))
                (t nil)))
         (kind (dsh-emash-render--tool-kind name))
         (tl (dsh-emash-render--tool-title-and-loc name args))
         (title (car tl))
         (loc (cdr tl)))
    (unless (hash-table-p dsh-emash-render--tools)
      (setq dsh-emash-render--tools (make-hash-table :test 'equal)))
    (puthash call-id (list :name name :kind kind :title title :loc loc :args args)
             dsh-emash-render--tools)
    (dsh-emash-render--upsert-tool-card
     call-id name title kind "in_progress" args nil nil loc)))

(defun dsh-emash-render--extract-result-text (message)
  "Extract text content from dsh `tool/result' MESSAGE hash-table."
  (let ((content (dsh-emash-dsh--hash-get message "content"))
        (chunks nil))
    (when (sequencep content)
      (seq-doseq (blk content)
        (let ((btype (dsh-emash-dsh--hash-get blk "type")))
          (cond
           ((equal btype "text")
            (when-let* ((txt (dsh-emash-dsh--hash-get blk "text")))
              (push txt chunks)))
           ((equal btype "tool-result")
            (when-let* ((inner (dsh-emash-dsh--hash-get blk "content")))
              (when (sequencep inner)
                (seq-doseq (ib inner)
                  (when (equal (dsh-emash-dsh--hash-get ib "type") "text")
                    (when-let* ((txt (dsh-emash-dsh--hash-get ib "text")))
                      (push txt chunks)))))))))))
    (string-join (nreverse chunks) "\n")))

(defun dsh-emash-render-tool-result (data)
  "Update existing tool card from dsh `tool/result' event DATA hash-table."
  (let* ((msg (dsh-emash-dsh--hash-get data "message"))
         (src (and msg (dsh-emash-dsh--hash-get msg "source")))
         (call-id (or (and msg (dsh-emash-dsh--hash-get msg "toolCallId"))
                      (and msg (dsh-emash-dsh--hash-get msg "callId"))
                      (and src (dsh-emash-dsh--hash-get src "callId"))
                      (dsh-emash-dsh--hash-get data "callId")
                      "tool"))
         (prev (and (hash-table-p dsh-emash-render--tools)
                    (gethash call-id dsh-emash-render--tools)))
         (name (or (plist-get prev :name) "tool"))
         (kind (or (plist-get prev :kind) (dsh-emash-render--tool-kind name)))
         (title (or (plist-get prev :title) name))
         (loc (plist-get prev :loc))
         (args (plist-get prev :args))
         (err (dsh-emash-dsh--hash-get data "error"))
         (err-code (and err (dsh-emash-dsh--hash-get err "code")))
         (err-reason (and err (dsh-emash-dsh--hash-get err "reason")))
         (is-error (or (eq (and msg (dsh-emash-dsh--hash-get msg "isError")) t)
                       (and err t)))
         (meta (dsh-emash-dsh--hash-get data "meta"))
         (raw-text (if msg (dsh-emash-render--extract-result-text msg) ""))
         (shell-parsed (if (equal kind "execute")
                           (dsh-emash-render--split-shell-status raw-text)
                         (list raw-text nil nil)))
         (out-text (nth 0 shell-parsed))
         (exit-code (nth 1 shell-parsed))
         (sig (nth 2 shell-parsed))
         (pending-ask (and (equal kind "question")
                           (ignore-errors
                             (let ((p (json-parse-string raw-text :object-type 'hash-table)))
                               (eq (dsh-emash-dsh--hash-get p "pending") t)))))
         (status (cond
                  (pending-ask "pending")
                  ((equal err-code "interrupted") "stopped")
                  ((equal err-code "ASK_CANCELLED") "completed")
                  ((equal err-code "ASK_ABORTED") "stopped")
                  ((or is-error (and (integerp exit-code) (/= exit-code 0)) sig)
                   "failed")
                  (t "completed"))))
    (dsh-emash-render--upsert-tool-card
     call-id name title kind status args out-text meta loc exit-code sig err-reason)))

;;; Assistant streaming text (50ms coalesced)

(defun dsh-emash-render--flush-pending-buffer (buf)
  "Flush pending assistant chunks into live buffer BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq dsh-emash-render--stream-timer nil)
      (unless (string-empty-p dsh-emash-render--stream-pending)
        (let ((chunk dsh-emash-render--stream-pending))
          (setq dsh-emash-render--stream-pending ""
                dsh-emash-render--stream-raw
                (concat dsh-emash-render--stream-raw chunk))
          (when (and (null dsh-emash-render--stream-start)
                     (eq dsh-emash-render--last-block-kind 'process))
            (dsh-emash-render--ensure-blank-line))
          (dsh-emash-ui-with-transcript-write
            (save-excursion
              (goto-char (dsh-emash-ui-insert-point))
              (unless dsh-emash-render--stream-start
                (unless (or (bobp) (eq (char-before) ?\n))
                  (insert (propertize "\n" 'read-only t
                                      'rear-nonsticky '(read-only))))
                (setq dsh-emash-render--stream-start (copy-marker (point))))
              (insert (propertize chunk
                                  'read-only t
                                  'front-sticky '(read-only)
                                  'rear-nonsticky '(read-only)))))
          (setq dsh-emash-render--last-block-kind 'assistant))))))

(defun dsh-emash-render-assistant-chunk (text)
  "Queue assistant text delta TEXT for coalesced insertion."
  (when (and (stringp text) (not (string-empty-p text)))
    (setq dsh-emash-render--thought-id nil
          dsh-emash-render--thought-text "")
    (setq dsh-emash-render--stream-pending
          (concat dsh-emash-render--stream-pending text))
    (if (or dsh-emash-render--replaying
            (null dsh-emash-render--stream-start))
        (dsh-emash-render--flush-pending-buffer (current-buffer))
      (unless (timerp dsh-emash-render--stream-timer)
        (setq dsh-emash-render--stream-timer
              (run-at-time 0.05 nil
                           #'dsh-emash-render--flush-pending-buffer
                           (current-buffer)))))))

(defun dsh-emash-render-flush-stream (&optional format-markdown)
  "Flush pending assistant text; optionally render Markdown and close block."
  (when (timerp dsh-emash-render--stream-timer)
    (cancel-timer dsh-emash-render--stream-timer)
    (setq dsh-emash-render--stream-timer nil))
  (dsh-emash-render--flush-pending-buffer (current-buffer))
  (when (and format-markdown
             (markerp dsh-emash-render--stream-start)
             (marker-buffer dsh-emash-render--stream-start))
    (let ((start (marker-position dsh-emash-render--stream-start))
          (end (dsh-emash-ui-insert-point)))
      (dsh-emash-ui-with-transcript-write
        (save-excursion
          (goto-char end)
          (unless (eq (char-before) ?\n)
            (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
          (dsh-emash-markdown-render-region
           start (point) (get-buffer-window (current-buffer) t))))
      (set-marker dsh-emash-render--stream-start nil)
      (setq dsh-emash-render--stream-start nil))))

;;; Reply footer & turn completion

(defun dsh-emash-render-finish-turn (&optional usage stop-reason)
  "Finalize the active turn, render Markdown, and paint reply footer."
  (let ((raw-copy dsh-emash-render--stream-raw)
        (u (or usage dsh-emash-render--turn-usage)))
    (dsh-emash-render-flush-stream t)
    (dsh-emash-render--reset-step-stream-tracking)
    (setq dsh-emash-render--busy nil
          dsh-emash-render--stream-raw ""
          dsh-emash-render--turn-usage nil
          dsh-emash-render--thought-id nil
          dsh-emash-render--thought-text "")
    (let* ((items nil)
           (in-tok (and (hash-table-p u) (or (dsh-emash-dsh--hash-get u "inputTokens") 0)))
           (out-tok (and (hash-table-p u) (or (dsh-emash-dsh--hash-get u "outputTokens") 0)))
           (cr-tok (and (hash-table-p u) (or (dsh-emash-dsh--hash-get u "cacheReadTokens") 0)))
           (cw-tok (and (hash-table-p u) (or (dsh-emash-dsh--hash-get u "cacheWriteTokens") 0)))
           (total (and (hash-table-p u)
                       (or (dsh-emash-dsh--hash-get u "totalTokens")
                           (+ in-tok out-tok cr-tok cw-tok)))))
      (when (and (stringp raw-copy) (not (string-empty-p (string-trim raw-copy))))
        (let ((map (make-sparse-keymap))
              (copy-fn (lambda ()
                         (interactive)
                         (kill-new raw-copy)
                         (message "Copied reply to kill ring"))))
          (define-key map (kbd "RET") copy-fn)
          (define-key map (kbd "<mouse-1>") copy-fn)
          (push (propertize "Copy"
                            'face 'dsh-emash-button-face
                            'mouse-face 'highlight
                            'keymap map
                            'help-echo "Copy raw Markdown reply")
                items)))
      (when (and (integerp total) (> total 0))
        (push (propertize (if (and (integerp out-tok) (> out-tok 0))
                              (format "%d tok (%d out)" total out-tok)
                            (format "%d tok" total))
                          'face 'dsh-emash-meta-face)
              items))
      (when (and (stringp stop-reason)
                 (not (member stop-reason '("completed" "end_turn"))))
        (push (propertize (format "[%s]" stop-reason)
                          'face 'dsh-emash-meta-face)
              items))
      (when items
        (dsh-emash-ui-with-transcript-write
          (save-excursion
            (goto-char (dsh-emash-ui-insert-point))
            (insert (propertize
                     (concat (string-join (nreverse items)
                                          (propertize " · " 'face 'dsh-emash-meta-face))
                             "\n\n")
                     'read-only t
                     'front-sticky '(read-only)
                     'rear-nonsticky '(read-only keymap mouse-face)))))))
    (force-mode-line-update)))

(defun dsh-emash-render-error (text)
  "Render a standalone error notice TEXT in the transcript."
  (dsh-emash-render-flush-stream t)
  (setq dsh-emash-render--busy nil)
  (dsh-emash-ui-with-transcript-write
    (save-excursion
      (goto-char (dsh-emash-ui-insert-point))
      (insert (propertize (format "● Error: %s\n\n" text)
                          'face 'dsh-emash-tool-error-face
                          'read-only t
                          'front-sticky '(read-only)
                          'rear-nonsticky '(read-only)))))
  (force-mode-line-update))

;;; `assistant-stream' handling & `assistant/message' settlement

(defun dsh-emash-render--reset-step-stream-tracking ()
  "Reset per-step streaming deduplication state."
  (setq dsh-emash-render--step-streamed-text nil
        dsh-emash-render--step-streamed-thought nil)
  (if (hash-table-p dsh-emash-render--stream-blocks)
      (clrhash dsh-emash-render--stream-blocks)
    (setq dsh-emash-render--stream-blocks (make-hash-table :test 'equal))))

(defun dsh-emash-render--record-stream-delta (index kind text)
  "Apply streaming delta TEXT of KIND (`\"text\"' or `\"reasoning\"') at INDEX."
  (when (and (stringp text) (not (string-empty-p text)))
    (unless (hash-table-p dsh-emash-render--stream-blocks)
      (setq dsh-emash-render--stream-blocks (make-hash-table :test 'equal)))
    (let* ((idx (or index 0))
           (entry (gethash idx dsh-emash-render--stream-blocks)))
      ;; Ignore straggler deltas once `block-end' has closed this block index.
      (unless (cdr entry)
        (puthash idx (cons (concat (or (car entry) "") text) nil)
                 dsh-emash-render--stream-blocks)
        (pcase kind
          ("text"
           (setq dsh-emash-render--step-streamed-text t)
           (dsh-emash-render-assistant-chunk text))
          ("reasoning"
           (setq dsh-emash-render--step-streamed-thought t)
           (dsh-emash-render-thought-chunk text)))))))

(defun dsh-emash-render--replay-stream-records (records)
  "Render packed `AssistantStreamRecord[]' RECORDS (thinking then text)."
  (when (sequencep records)
    (seq-doseq (rec records)
      (pcase (dsh-emash-dsh--hash-get rec "type")
        ("reasoning-chunks"
         (let ((idx (or (dsh-emash-dsh--hash-get rec "index") 0)))
           (when-let* ((texts (dsh-emash-dsh--hash-get rec "texts")))
             (seq-doseq (txt texts)
               (dsh-emash-render--record-stream-delta idx "reasoning" txt)))))
        ("text-chunks"
         (let ((idx (or (dsh-emash-dsh--hash-get rec "index") 0)))
           (when-let* ((texts (dsh-emash-dsh--hash-get rec "texts")))
             (seq-doseq (txt texts)
               (dsh-emash-render--record-stream-delta idx "text" txt)))))
        ("chunk"
         (when-let* ((chunk (dsh-emash-dsh--hash-get rec "chunk")))
           (dsh-emash-render--apply-stream-chunk chunk)))))))

(defun dsh-emash-render--apply-stream-chunk (chunk)
  "Apply one `assistant-stream' CHUNK object."
  (when (hash-table-p chunk)
    (let ((ctype (dsh-emash-dsh--hash-get chunk "type"))
          (idx (or (dsh-emash-dsh--hash-get chunk "index") 0))
          (text (dsh-emash-dsh--hash-get chunk "text")))
      (unless (hash-table-p dsh-emash-render--stream-blocks)
        (setq dsh-emash-render--stream-blocks (make-hash-table :test 'equal)))
      (pcase ctype
        ("block-start"
         (unless (gethash idx dsh-emash-render--stream-blocks)
           (puthash idx (cons "" nil) dsh-emash-render--stream-blocks)))
        ((or "text-delta" "text")
         (dsh-emash-render--record-stream-delta idx "text" text))
        ((or "reasoning-delta" "reasoning")
         (dsh-emash-render--record-stream-delta idx "reasoning" text))
        ("block-end"
         (when-let* ((blk (dsh-emash-dsh--hash-get chunk "block")))
           (let* ((btype (dsh-emash-dsh--hash-get blk "type"))
                  (btext (dsh-emash-dsh--hash-get blk "text"))
                  (entry (gethash idx dsh-emash-render--stream-blocks)))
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
                          dsh-emash-render--stream-blocks)
                 (when (and (stringp tail) (not (string-empty-p tail)))
                   (pcase btype
                     ("text"
                      (setq dsh-emash-render--step-streamed-text t)
                      (dsh-emash-render-assistant-chunk tail))
                     ("reasoning"
                      (setq dsh-emash-render--step-streamed-thought t)
                      (dsh-emash-render-thought-chunk tail)))))))))))))

(defun dsh-emash-render-handle-assistant-stream (frame)
  "Handle one `assistant-stream' FRAME (`start' / `chunk' / `end')."
  (when (hash-table-p frame)
    (let ((type (dsh-emash-dsh--hash-get frame "type"))
          (rev (dsh-emash-dsh--hash-get frame "revision"))
          (aid (dsh-emash-dsh--hash-get frame "attemptId")))
      (when (and (equal type "start") (eql rev 1)
                 (integerp dsh-emash-render--stream-revision)
                 (> dsh-emash-render--stream-revision 1))
        (setq dsh-emash-render--stream-revision nil
              dsh-emash-render--stream-attempt nil))
      (when (and (integerp rev)
                 (or (null dsh-emash-render--stream-revision)
                     (> rev dsh-emash-render--stream-revision)))
        (setq dsh-emash-render--stream-revision rev)
        (pcase type
          ("start"
           (dsh-emash-render--reset-step-stream-tracking)
           (setq dsh-emash-render--busy t
                 dsh-emash-render--stream-attempt
                 (list :id aid
                       :turn (dsh-emash-dsh--hash-get frame "turn")
                       :step (dsh-emash-dsh--hash-get frame "step")
                       :next-index 0))
           (force-mode-line-update))
          ("chunk"
           (when (and dsh-emash-render--stream-attempt
                      (or (null aid)
                          (equal aid (plist-get dsh-emash-render--stream-attempt :id))))
             (cl-incf (plist-get dsh-emash-render--stream-attempt :next-index))
             (dsh-emash-render--apply-stream-chunk
              (dsh-emash-dsh--hash-get frame "chunk"))))
          ("end"
           (when (and dsh-emash-render--stream-attempt
                      (or (null aid)
                          (equal aid (plist-get dsh-emash-render--stream-attempt :id))))
             (let ((okind (dsh-emash-dsh--hash-get
                           (dsh-emash-dsh--hash-get frame "outcome")
                           "kind")))
               (when (equal okind "abandoned")
                 (dsh-emash-render-flush-stream t))
               (setq dsh-emash-render--stream-attempt nil)))))))))

(defun dsh-emash-render--extract-stream-reasoning (records)
  "Extract concatenated reasoning text from `AssistantStreamRecord[]' RECORDS."
  (let ((out nil))
    (when (sequencep records)
      (seq-doseq (rec records)
        (pcase (dsh-emash-dsh--hash-get rec "type")
          ("reasoning-chunks"
           (when-let* ((texts (dsh-emash-dsh--hash-get rec "texts")))
             (seq-doseq (txt texts)
               (when (stringp txt) (push txt out)))))
          ("chunk"
           (when-let* ((ch (dsh-emash-dsh--hash-get rec "chunk"))
                       (ct (dsh-emash-dsh--hash-get ch "type"))
                       ((member ct '("reasoning-delta" "reasoning")))
                       (txt (dsh-emash-dsh--hash-get ch "text")))
             (push txt out))))))
    (apply #'concat (nreverse out))))

(defun dsh-emash-render--extract-message-text (blocks &optional block-type)
  "Concatenate text of BLOCK-TYPE (default `text') in content BLOCKS."
  (let ((target (or block-type "text"))
        (out nil))
    (when (sequencep blocks)
      (seq-doseq (blk blocks)
        (when (equal (dsh-emash-dsh--hash-get blk "type") target)
          (when-let* ((txt (dsh-emash-dsh--hash-get blk "text")))
            (push txt out)))))
    (string-join (nreverse out) "\n")))

(defun dsh-emash-render--note-usage (usage)
  "Accumulate USAGE token counts into `dsh-emash-render--turn-usage'."
  (when (hash-table-p usage)
    (unless (hash-table-p dsh-emash-render--turn-usage)
      (setq dsh-emash-render--turn-usage (make-hash-table :test 'equal)))
    (dolist (k '("inputTokens" "outputTokens" "cacheReadTokens" "cacheWriteTokens"))
      (when-let* ((v (dsh-emash-dsh--hash-get usage k)))
        (when (numberp v)
          (puthash k (+ (or (gethash k dsh-emash-render--turn-usage) 0) v)
                   dsh-emash-render--turn-usage))))))

;;; Main `dsh` durable event dispatcher

(defun dsh-emash-render-handle-event (event)
  "Dispatch one durable `dsh' SessionWireEvent hash-table EVENT."
  (when (hash-table-p event)
    (let* ((seq (dsh-emash-dsh--hash-get event "seq"))
           (type (dsh-emash-dsh--hash-get event "type"))
           (data (dsh-emash-dsh--hash-get event "data"))
           (sop (dsh-emash-dsh--hash-get event "surfaceOp"))
           (replace-p (equal (dsh-emash-dsh--hash-get sop "op") "replace")))
      (when (or (not (integerp seq))
                (> seq (or dsh-emash-render--anchor-seq 0)))
        (when (integerp seq)
          (setq dsh-emash-render--anchor-seq seq))
        (pcase type
          ("turn/start"
           (dsh-emash-render--reset-step-stream-tracking)
           (setq dsh-emash-render--busy t
                 dsh-emash-render--turn-usage nil
                 dsh-emash-render--stream-raw "")
           (force-mode-line-update))
          ("turn/end"
           (let* ((reason (and data (dsh-emash-dsh--hash-get data "reason")))
                  (rkind (and reason (dsh-emash-dsh--hash-get reason "kind")))
                  (rerr (and reason (dsh-emash-dsh--hash-get reason "error")))
                  (rmsg (and rerr (dsh-emash-dsh--hash-get rerr "message"))))
             (dsh-emash-render-finish-turn nil rkind)
             (when (and (equal rkind "error") (stringp rmsg) (not (string-empty-p rmsg)))
               (dsh-emash-render-error rmsg))))
          ("user/message"
           (when (hash-table-p data)
             (let* ((src (dsh-emash-dsh--hash-get data "source"))
                    (skind (and src (dsh-emash-dsh--hash-get src "kind")))
                    (rpc-id (and src (dsh-emash-dsh--hash-get src "rpcId")))
                    (text (dsh-emash-render--extract-message-text
                           (dsh-emash-dsh--hash-get data "content") "text")))
               (when (and (or (null skind) (equal skind "user"))
                          (stringp text) (not (string-empty-p (string-trim text))))
                 (cond
                  ((and (not dsh-emash-render--replaying)
                        rpc-id
                        (member rpc-id dsh-emash-render--pending-user-ids))
                   (setq dsh-emash-render--pending-user-ids
                         (delete rpc-id dsh-emash-render--pending-user-ids)
                         dsh-emash-render--last-user-text nil))
                  ((and (not dsh-emash-render--replaying)
                        (equal (string-trim text) dsh-emash-render--last-user-text))
                   (setq dsh-emash-render--last-user-text nil))
                  (t
                   (dsh-emash-render-user-message text)))))))
          ("assistant/message"
           (when (and (not replace-p) (hash-table-p data))
             (dsh-emash-render--note-usage (dsh-emash-dsh--hash-get data "usage"))
             (let* ((msg (dsh-emash-dsh--hash-get data "message"))
                    (blocks (and msg (dsh-emash-dsh--hash-get msg "content")))
                    (text (dsh-emash-render--extract-message-text blocks "text"))
                    (reasoning (dsh-emash-render--extract-message-text blocks "reasoning"))
                    (thought (dsh-emash-render--extract-message-text blocks "thinking"))
                    (stream-think (dsh-emash-render--extract-stream-reasoning
                                   (dsh-emash-dsh--hash-get data "stream")))
                    (all-think (cond
                                ((not (string-empty-p reasoning)) reasoning)
                                ((not (string-empty-p thought)) thought)
                                (t stream-think)))
                    (already-streamed-text
                     (or dsh-emash-render--step-streamed-text
                         (and (markerp dsh-emash-render--stream-start)
                              (marker-buffer dsh-emash-render--stream-start))
                         (not (string-empty-p dsh-emash-render--stream-pending))))
                    (already-streamed-think
                     (or dsh-emash-render--step-streamed-thought
                         (not (string-empty-p dsh-emash-render--thought-text)))))
               (when (and (not already-streamed-think)
                          (not (string-empty-p all-think)))
                 (dsh-emash-render-thought-chunk all-think))
               (when (and (not already-streamed-text) (not (string-empty-p text)))
                 (dsh-emash-render-assistant-chunk text))
               (when (not (string-empty-p text))
                 (setq dsh-emash-render--stream-raw text))
               (dsh-emash-render--reset-step-stream-tracking)
               (dsh-emash-render-flush-stream t))))
          ("assistant/attempt"
           ;; Diagnostic record for failed/abandoned attempts; do not replay
           ;; duplicate text into the transcript, just settle any open stream.
           (dsh-emash-render--reset-step-stream-tracking)
           (dsh-emash-render-flush-stream t))
          ("tool/call"
           (when (hash-table-p data)
             (dsh-emash-render-tool-call data)))
          ("tool/result"
           (when (and (not replace-p) (hash-table-p data))
             (dsh-emash-render-tool-result data)))
          ("command/run"
           (when (hash-table-p data)
             (let* ((cid (or (dsh-emash-dsh--hash-get data "commandId") "cmd"))
                    (name (or (dsh-emash-dsh--hash-get data "name") "command"))
                    (args (dsh-emash-dsh--hash-get data "args"))
                    (header (concat (propertize "●" 'face 'dsh-emash-tool-running-face)
                                    " "
                                    (propertize (format "/%s%s" name
                                                        (if (and (stringp args)
                                                                 (not (string-empty-p args)))
                                                            (concat " " args)
                                                          ""))
                                                'face 'dsh-emash-tool-title-face))))
               (dsh-emash-ui-upsert-fragment (format "cmd-%s" cid) :header header :folded t))))
          ("command/done"
           (when (hash-table-p data)
             (let* ((cid (or (dsh-emash-dsh--hash-get data "commandId") "cmd"))
                    (kind (dsh-emash-dsh--hash-get data "kind"))
                    (text (dsh-emash-dsh--hash-get data "text"))
                    (ok (not (equal kind "error")))
                    (header (concat (propertize "●" 'face (if ok 'dsh-emash-tool-success-face
                                                            'dsh-emash-tool-error-face))
                                    " "
                                    (propertize (if ok "Command completed" "Command failed")
                                                'face 'dsh-emash-tool-title-face)))
                    (body (when (and (stringp text) (not (string-empty-p (string-trim text))))
                            (concat "  " (replace-regexp-in-string "\n" "\n  " (string-trim text))))))
               (dsh-emash-ui-upsert-fragment (format "cmd-%s" cid)
                                             :header header :body body :folded t))))
          ("compaction/summary"
           (when (and (hash-table-p data)
                      (null (dsh-emash-dsh--hash-get data "sourceCommandId")))
             (let* ((cid (or (dsh-emash-dsh--hash-get data "compactionId")
                             (format "%s" (or seq 0))))
                    (summary (or (dsh-emash-dsh--hash-get data "summary") ""))
                    (header (concat (propertize "●" 'face 'dsh-emash-meta-face)
                                    " "
                                    (propertize "Automatic compaction" 'face 'dsh-emash-tool-title-face)))
                    (body (unless (string-empty-p summary)
                            (concat "  " (replace-regexp-in-string
                                          "\n" "\n  "
                                          (dsh-emash-render--truncate-output summary))))))
               (dsh-emash-ui-upsert-fragment (format "compact-%s" cid)
                                             :header header :body body :folded t))))
          ("deliverables/presented"
           (when (hash-table-p data)
             (let* ((cid (or (dsh-emash-dsh--hash-get data "callId")
                             (format "%s" (or seq 0))))
                    (files (dsh-emash-dsh--hash-get data "files"))
                    (count (if (sequencep files) (length files) 0))
                    (lines nil))
               (when (sequencep files)
                 (seq-doseq (f files)
                   (let ((p (dsh-emash-dsh--hash-get f "path"))
                         (d (dsh-emash-dsh--hash-get f "description")))
                     (when p
                       (push (concat "  " p (if d (format " — %s" d) "")) lines)))))
               (dsh-emash-ui-upsert-fragment
                (format "deliver-%s" cid)
                :header (concat (propertize "●" 'face 'dsh-emash-tool-success-face)
                                " "
                                (propertize (format "Deliverables · %d file%s"
                                                    count (if (= count 1) "" "s"))
                                            'face 'dsh-emash-tool-title-face))
                :body (when lines (string-join (nreverse lines) "\n"))
                :folded t))))
          ("session/title"
           (when (hash-table-p data)
             (dsh-emash-render-apply-projection
              "title" (dsh-emash-dsh--hash-get data "title")))))))))

;;; `session/follow' snapshot replay

(defun dsh-emash-render--human-user-event-p (ev)
  "Return non-nil when durable event EV is a human-authored `user/message'."
  (when (equal (dsh-emash-dsh--hash-get ev "type") "user/message")
    (let* ((data (dsh-emash-dsh--hash-get ev "data"))
           (src (and data (dsh-emash-dsh--hash-get data "source")))
           (skind (and src (dsh-emash-dsh--hash-get src "kind"))))
      (or (null skind) (equal skind "user")))))

(defun dsh-emash-render--slice-recent-turns (events max-turns)
  "Keep only events belonging to the latest MAX-TURNS human turns in EVENTS.
Returns (HIDDEN-TURNS . KEPT-EVENTS)."
  (if (not (and (integerp max-turns) (> max-turns 0)))
      (cons 0 events)
    (let ((turn-starts nil)
          (idx 0))
      (dolist (ev events)
        (when (dsh-emash-render--human-user-event-p ev)
          (push idx turn-starts))
        (setq idx (1+ idx)))
      (setq turn-starts (nreverse turn-starts))
      (let ((total (length turn-starts)))
        (if (<= total max-turns)
            (cons 0 events)
          (let* ((hidden (- total max-turns))
                 (cut-idx (nth hidden turn-starts)))
            (cons hidden (nthcdr cut-idx events))))))))

(defun dsh-emash-render-apply-snapshot (snapshot &optional load-all)
  "Render a `session/follow' SNAPSHOT hash-table into the current buffer."
  (when (hash-table-p snapshot)
    (let* ((cursor (dsh-emash-dsh--hash-get snapshot "cursor"))
           (has-more (eq (dsh-emash-dsh--hash-get snapshot "hasMore") t))
           (raw-records (dsh-emash-dsh--hash-get snapshot "records"))
           (events nil))
      (when (sequencep raw-records)
        (seq-doseq (rec raw-records)
          (when (equal (dsh-emash-dsh--hash-get rec "type") "event")
            (when-let* ((ev (dsh-emash-dsh--hash-get rec "event")))
              (push ev events)))))
      (setq events (nreverse events))
      ;; Filter to events strictly newer than our anchor so reconnects don't duplicate
      (let* ((anchor (or dsh-emash-render--anchor-seq 0))
             (unseen (cl-remove-if
                      (lambda (ev)
                        (let ((s (dsh-emash-dsh--hash-get ev "seq")))
                          (and (integerp s) (<= s anchor))))
                      events))
             (limit (if (or load-all (> anchor 0)) nil dsh-emash-max-replay-turns))
             (sliced (dsh-emash-render--slice-recent-turns unseen limit))
             (hidden (car sliced))
             (kept (cdr sliced))
             (inhibit-redisplay t))
        (when (and (= anchor 0) (or (> hidden 0) has-more))
          (dsh-emash-ui-with-transcript-write
            (save-excursion
              (goto-char (dsh-emash-ui-insert-point))
              (insert (propertize
                       (if (> hidden 0)
                           (format "… %d earlier turn%s hidden (showing latest %d; press C-u C-c C-r to load more) …\n\n"
                                   hidden (if (= hidden 1) "" "s") limit)
                         "… earlier history exists (press C-u C-c C-r to load more) …\n\n")
                       'face 'dsh-emash-meta-face
                       'font-lock-face 'dsh-emash-meta-face
                       'read-only t
                       'front-sticky '(read-only)
                       'rear-nonsticky '(read-only))))))
        (let ((dsh-emash-render--replaying t))
          (dolist (ev kept)
            (dsh-emash-render-handle-event ev)))
        (dsh-emash-render-flush-stream t)
        (when (integerp cursor)
          (setq dsh-emash-render--anchor-seq
                (max dsh-emash-render--anchor-seq cursor))))
      ;; Replay active mid-stream attempt if any
      (when-let* ((astream (dsh-emash-dsh--hash-get snapshot "assistantStream")))
        (let ((prev-rev dsh-emash-render--stream-revision)
              (prev-aid (plist-get dsh-emash-render--stream-attempt :id))
              (new-rev (dsh-emash-dsh--hash-get astream "revision")))
          (setq dsh-emash-render--stream-revision new-rev)
          (when-let* ((active (dsh-emash-dsh--hash-get astream "activeAttempt")))
            (let ((aid (dsh-emash-dsh--hash-get active "attemptId")))
              (setq dsh-emash-render--busy t
                    dsh-emash-render--stream-attempt
                    (list :id aid
                          :turn (dsh-emash-dsh--hash-get active "turn")
                          :step (dsh-emash-dsh--hash-get active "step")
                          :next-index (or (dsh-emash-dsh--hash-get active "nextIndex") 0)))
              (unless (and aid (equal aid prev-aid)
                           (integerp prev-rev) (integerp new-rev)
                           (<= new-rev prev-rev))
                (dsh-emash-render--reset-step-stream-tracking)
                (dsh-emash-render--replay-stream-records
                 (dsh-emash-dsh--hash-get active "stream")))))))
      ;; Apply snapshot projections
      (when-let* ((projs (dsh-emash-dsh--hash-get snapshot "projections"))
                  (vals (dsh-emash-dsh--hash-get projs "values")))
        (when (hash-table-p vals)
          (maphash (lambda (k v) (dsh-emash-render-apply-projection k v))
                   vals))))))

(provide 'dsh-emash-render)
;;; dsh-emash-render.el ends here
