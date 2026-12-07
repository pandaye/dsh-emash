;;; dsh-emash-input.el --- Composer input, history, completion, and interactions -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Owns the editable `❯ ' composer region at the bottom of a chat buffer:
;; - Boundary protection and auto-jump when typing from the read-only transcript
;; - Input-scoped undo (transcript writes bind `buffer-undo-list' to t)
;; - Prompt history (`M-p' / `M-n')
;; - Standard CAPF completion for `/` (dsh commands + skills) and `@` files
;; - Non-intrusive handler for dsh `$events` `approval/request' &
;;   `user-questions/request' waterfalls (and per-chat auto-approve rules)

;;; Code:

(require 'cl-lib)
(require 'crm)
(require 'project)
(require 'subr-x)
(require 'dsh-emash-dsh)
(require 'dsh-emash-ui)
(require 'dsh-emash-render)

(defcustom dsh-emash-input-files-cache-ttl 5.0
  "Seconds to cache workspace file candidates for `@' completion (nil disables)."
  :type '(choice (number :tag "TTL in seconds")
                 (const :tag "Disable cache" nil))
  :group 'dsh-emash)

(defcustom dsh-emash-input-max-files 4000
  "Maximum number of workspace files indexed for `@' completion (nil = all)."
  :type '(choice (integer :tag "Max files")
                 (const :tag "Unlimited" nil))
  :group 'dsh-emash)

(defvar-local dsh-emash-input--files-cache nil
  "Cached workspace file list as (TIMESTAMP ROOT . FILES).")

(defvar-local dsh-emash-input--available-commands nil
  "Sequence of `commands/list' descriptor hash-tables for this session.")

(defvar-local dsh-emash-input--available-skills nil
  "Sequence of `skills/list' entry hash-tables for this session.")

(defvar-local dsh-emash-input--start nil
  "Marker (insertion-type nil) right after the read-only `❯ ' prompt.")

(defvar-local dsh-emash-input--history nil
  "Newest-first list of submitted user prompts in this buffer.")

(defvar-local dsh-emash-input--history-index nil
  "Current index into `dsh-emash-input--history', or nil when editing draft.")

(defvar-local dsh-emash-input--history-draft ""
  "Saved unsent draft before navigating prompt history.")

(defvar dsh-emash-input-permission-reader nil
  "Optional override (PROMPT CHOICES) for approval prompts in tests.")

(defvar dsh-emash-input-question-reader nil
  "Optional override (PROMPT CHOICES MULTI-P) for question prompts in tests.")

(defcustom dsh-emash-auto-approve-policy nil
  "Client-side auto-approval policy for dsh `approval/request' waterfalls.
- nil        : Always ask the user (respecting `dsh' server permission preset).
- `rules'    : Auto-approve safe tools and safe command prefixes unless denied.
- `all-safe' : Auto-approve everything except commands matching deny regexps.
- `all'      : Auto-approve all permission requests without asking.
Can be set buffer-locally per chat via `dsh-emash-toggle-auto-approve'."
  :type '(choice (const :tag "Always ask" nil)
                 (const :tag "Allowlist + denylist rules" rules)
                 (const :tag "Auto-approve except dangerous commands" all-safe)
                 (const :tag "Auto-approve all (unsafe)" all))
  :group 'dsh-emash)

(defcustom dsh-emash-auto-approve-safe-tools
  '("read" "grep" "glob" "search" "edit" "write")
  "Tool names auto-approved under `rules' policy."
  :type '(repeat string)
  :group 'dsh-emash)

(defcustom dsh-emash-auto-approve-safe-command-prefixes
  '("git status" "git diff" "git log" "git branch"
    "ls" "pwd" "rg " "grep " "cat " "head " "tail " "wc " "find "
    "make test" "pytest" "python3 -m pytest" "python3 -m unittest"
    "bash scripts/verify.sh")
  "Simple shell command prefixes auto-approved under `rules' policy.
Commands containing shell chaining operators (`;', `&&', `||', `|', backticks,
or `$(') are never auto-approved via prefix matching."
  :type '(repeat string)
  :group 'dsh-emash)

(defcustom dsh-emash-auto-approve-deny-regexps
  '("\\brm\\s-+.*-[[:alnum:]]*[rf]"
    "\\brm\\s-+--force\\b"
    "\\brm\\s-+--recursive\\b"
    "\\bgit\\s-+push\\b.*\\(--force\\|-f\\b\\)"
    "\\bgit\\s-+reset\\s-+--hard\\b"
    "\\bgit\\s-+clean\\b.*-[[:alnum:]]*f"
    "\\bsudo\\b"
    "\\b\\(mkfs\\|dd\\|shutdown\\|reboot\\)\\b"
    "\\(curl\\|wget\\)[^|]*|\\s-*\\(ba\\)?sh\\b"
    "\\bchmod\\s-+.*-R\\s-+777\\b")
  "Regexps for dangerous shell commands that ALWAYS require manual approval
under `rules' and `all-safe' policies."
  :type '(repeat regexp)
  :group 'dsh-emash)

(defcustom dsh-emash-permission-prompt-policy 'active-chat-only
  "When to automatically open the minibuffer for an approval/question request.
- `active-chat-only' (recommended): Only prompt immediately when no minibuffer
  is active AND the current buffer is the owning chat buffer; otherwise queue
  and alert in mode-line / echo area.
- `always-queue': Never pop up unexpectedly; always queue for `C-c C-a'.
- `always-prompt': Prompt immediately whenever no minibuffer is active."
  :type '(choice (const :tag "Only when in the chat buffer" active-chat-only)
                 (const :tag "Always queue (manual C-c C-a)" always-queue)
                 (const :tag "Always prompt when minibuffer is idle" always-prompt))
  :group 'dsh-emash)

(defvar dsh-emash-input--pending-interactions nil
  "FIFO queue of deferred waterfall plists waiting for `C-c C-a'.
Each item has keys `:kind' (`approval' or `question'), `:event-id',
`:client-id', `:session-id', `:buffer', `:title', `:request'.")

(defvar dsh-emash-input--prompting nil
  "Non-nil while an interaction minibuffer prompt is active.")

(defvar dsh-emash-input-session-buffer-fn nil
  "Function (SESSION-ID) returning the owning chat buffer.")

;;; Composer setup & geometry

(defun dsh-emash-input-setup ()
  "Initialize the read-only separator and editable `❯ ' prompt at `point-max'."
  (let ((inhibit-read-only t)
        (buffer-undo-list t))
    (goto-char (point-max))
    (let ((sep-start (point))
          (sep (propertize "────────────────────────────────────────\n"
                           'face 'dsh-emash-divider-face
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face)))
          (prompt (propertize "❯ "
                              'face 'dsh-emash-prompt-face
                              'read-only t
                              'front-sticky '(read-only)
                              'rear-nonsticky '(read-only face font-lock-face))))
      (insert sep prompt)
      (setq dsh-emash-ui--composer-start (copy-marker sep-start t)
            dsh-emash-input--start (copy-marker (point) nil))))
  (setq dsh-emash-input--files-cache nil
        buffer-undo-list nil)
  (set-buffer-modified-p nil)
  (add-hook 'pre-command-hook #'dsh-emash-input--pre-command-jump nil t))

(defun dsh-emash-input-start-pos ()
  "Return the start position of the editable input area."
  (if (and (markerp dsh-emash-input--start)
           (marker-buffer dsh-emash-input--start))
      (marker-position dsh-emash-input--start)
    (point-max)))

(defun dsh-emash-input-text ()
  "Return the current plain text in the editable input area."
  (buffer-substring-no-properties (dsh-emash-input-start-pos) (point-max)))

(defun dsh-emash-input-replace (text)
  "Replace the editable input area with TEXT and move point to the end."
  (let ((start (dsh-emash-input-start-pos)))
    (delete-region start (point-max))
    (goto-char start)
    (when (stringp text)
      (insert text))))

(defun dsh-emash-input-clear ()
  "Clear the editable input area and return the consumed text."
  (let ((text (dsh-emash-input-text)))
    (dsh-emash-input-replace "")
    (setq dsh-emash-input--history-index nil
          dsh-emash-input--history-draft "")
    text))

(defun dsh-emash-input-goto-bottom ()
  "Move point to the end of the composer input and recenter."
  (interactive)
  (goto-char (point-max))
  (recenter -1))

(defun dsh-emash-input-beginning-of-line ()
  "Move to beginning of line, stopping after `❯ ' on the first input line."
  (interactive)
  (let ((start (dsh-emash-input-start-pos))
        (bol (line-beginning-position)))
    (if (and (>= (point) start) (< bol start))
        (goto-char start)
      (beginning-of-line))))

(defun dsh-emash-input--pre-command-jump ()
  "When typing in the read-only transcript, jump to the end of the input."
  (when (and (< (point) (dsh-emash-input-start-pos))
             (memq this-command '(self-insert-command
                                  quoted-insert
                                  yank
                                  yank-pop
                                  newline
                                  newline-and-indent)))
    (goto-char (point-max))))

;;; Prompt history (`M-p' / `M-n')

(defun dsh-emash-input-record-history (text)
  "Record non-empty TEXT in buffer-local prompt history."
  (let ((trimmed (string-trim text)))
    (unless (or (string-empty-p trimmed)
                (equal trimmed (car dsh-emash-input--history)))
      (push trimmed dsh-emash-input--history))
    (setq dsh-emash-input--history-index nil
          dsh-emash-input--history-draft "")))

(defun dsh-emash-input-history-prev ()
  "Recall the previous submitted prompt."
  (interactive)
  (unless dsh-emash-input--history
    (user-error "No previous input"))
  (let* ((len (length dsh-emash-input--history))
         (next-idx (if (null dsh-emash-input--history-index)
                       (progn
                         (setq dsh-emash-input--history-draft
                               (dsh-emash-input-text))
                         0)
                     (min (1- len) (1+ dsh-emash-input--history-index)))))
    (setq dsh-emash-input--history-index next-idx)
    (dsh-emash-input-replace (nth next-idx dsh-emash-input--history))))

(defun dsh-emash-input-history-next ()
  "Move forward in prompt history, returning to the saved draft."
  (interactive)
  (cond
   ((null dsh-emash-input--history-index)
    (user-error "End of input history"))
   ((= dsh-emash-input--history-index 0)
    (setq dsh-emash-input--history-index nil)
    (dsh-emash-input-replace dsh-emash-input--history-draft))
   (t
    (setq dsh-emash-input--history-index (1- dsh-emash-input--history-index))
    (dsh-emash-input-replace
     (nth dsh-emash-input--history-index dsh-emash-input--history)))))

;;; CAPF completion (`/` commands+skills & `@` workspace files)

(defun dsh-emash-input--workspace-files ()
  "Return relative file paths in the current workspace, cached briefly."
  (let* ((root (file-name-as-directory (expand-file-name default-directory)))
         (now (float-time))
         (ttl dsh-emash-input-files-cache-ttl)
         (cached dsh-emash-input--files-cache))
    (if (and (numberp ttl) (> ttl 0)
             cached
             (equal (cadr cached) root)
             (< (- now (car cached)) ttl))
        (cddr cached)
      (let* ((proj (ignore-errors (project-current nil root)))
             (files (if proj
                        (ignore-errors (project-files proj))
                      (directory-files-recursively
                       root ".*" nil
                       (lambda (dir)
                         (not (string-match-p "/\\.\\(?:git\\|hg\\|svn\\)\\'" dir))))))
             (root-len (length root))
             (limit dsh-emash-input-max-files)
             (res nil)
             (count 0))
        (cl-block nil
          (dolist (f files)
            (when (and (integerp limit) (>= count limit))
              (cl-return))
            (let ((rel (if (string-prefix-p root f)
                           (substring f root-len)
                         (file-relative-name f root))))
              (unless (string-empty-p rel)
                (push rel res)
                (setq count (1+ count))))))
        (setq res (nreverse res))
        (when (and (numberp ttl) (> ttl 0))
          (setq dsh-emash-input--files-cache (cons now (cons root res))))
        res))))

(defun dsh-emash-input--capf-exit (_cand status)
  "Insert a trailing space after completing a `/` command or `@' file."
  (when (memq status '(finished sole))
    (unless (memq (char-after) '(?\s ?\t))
      (insert " "))))

(defun dsh-emash-input--token-bounds (regexp)
  "Match REGEXP group 1 before point inside editable input; return (BEG . PT)."
  (when (>= (point) (dsh-emash-input-start-pos))
    (let ((input-start (dsh-emash-input-start-pos))
          (pt (point)))
      (save-excursion
        (save-restriction
          (narrow-to-region input-start pt)
          (when (re-search-backward regexp nil t)
            (cons (match-beginning 1) pt)))))))

(defun dsh-emash-input-command-capf ()
  "Completion-at-point function for `/` dsh commands and skills."
  (when-let* ((bounds (dsh-emash-input--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(/[[:alnum:]_:.-]*\\)\\="))
              (table (let ((alist nil)
                           (seen (make-hash-table :test 'equal)))
                       (when dsh-emash-input--available-commands
                         (seq-doseq (cmd dsh-emash-input--available-commands)
                           (let ((name (dsh-emash-dsh--hash-get cmd "name"))
                                 (desc (dsh-emash-dsh--hash-get cmd "description")))
                             (when (and (stringp name) (not (gethash name seen)))
                               (puthash name t seen)
                               (push (cons (concat "/" name) (or desc "")) alist)))))
                       (when dsh-emash-input--available-skills
                         (seq-doseq (sk dsh-emash-input--available-skills)
                           (let ((name (dsh-emash-dsh--hash-get sk "name"))
                                 (desc (dsh-emash-dsh--hash-get sk "description")))
                             (when (and (stringp name) (not (gethash name seen)))
                               (puthash name t seen)
                               (push (cons (concat "/" name)
                                           (if (and (stringp desc)
                                                    (not (string-empty-p desc)))
                                               (concat "[skill] " desc)
                                             "[skill]"))
                                     alist)))))
                       (nreverse alist))))
    (list (car bounds) (cdr bounds) (mapcar #'car table)
          :exclusive 'no
          :company-prefix-length t
          :company-kind (lambda (_) 'function)
          :exit-function #'dsh-emash-input--capf-exit
          :annotation-function
          (lambda (cand)
            (when-let* ((desc (cdr (assoc cand table))))
              (unless (string-empty-p desc)
                (concat "  " (truncate-string-to-width desc 56 nil nil "…"))))))))

(defun dsh-emash-input-file-capf ()
  "Completion-at-point function for `@' workspace files."
  (when-let* ((bounds (dsh-emash-input--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(@[^ \t\n]*\\)\\="))
              (files (dsh-emash-input--workspace-files)))
    (list (1+ (car bounds)) (cdr bounds) files
          :exclusive 'no
          :category 'dsh-emash-file
          :company-prefix-length t
          :company-kind (lambda (_) 'file)
          :exit-function #'dsh-emash-input--capf-exit)))

(defun dsh-emash-input-capf ()
  "Combined CAPF for `/` commands/skills and `@` workspace files."
  (or (dsh-emash-input-command-capf)
      (dsh-emash-input-file-capf)))

;;; Waterfall interactions (`approval/request' & `user-questions/request')

(defun dsh-emash-input--extract-command (chat-buf request)
  "Resolve shell command string for approval REQUEST from CHAT-BUF's tool table."
  (let* ((call-id (dsh-emash-dsh--hash-get request "callId"))
         (stored (and call-id (buffer-live-p chat-buf)
                      (with-current-buffer chat-buf
                        (and (hash-table-p dsh-emash-render--tools)
                             (gethash call-id dsh-emash-render--tools)))))
         (args (plist-get stored :args)))
    (or (and (hash-table-p args)
             (or (dsh-emash-dsh--hash-get args "command")
                 (dsh-emash-dsh--hash-get args "code")))
        (dsh-emash-dsh--hash-get request "reason"))))

(defun dsh-emash-input--dangerous-command-p (cmd)
  "Return non-nil if shell command CMD matches any deny regexp."
  (and (stringp cmd)
       (cl-some (lambda (re) (string-match-p re cmd))
                dsh-emash-auto-approve-deny-regexps)))

(defun dsh-emash-input--simple-safe-command-p (cmd)
  "Return non-nil if CMD is a single command matching a safe prefix."
  (and (stringp cmd)
       (let ((trimmed (string-trim cmd)))
         (and (not (string-match-p "[;&|`\n]\\|\\$(" trimmed))
              (cl-some (lambda (prefix)
                         (or (string= trimmed (string-trim-right prefix))
                             (string-prefix-p prefix trimmed)))
                       dsh-emash-auto-approve-safe-command-prefixes)))))

(defun dsh-emash-input--should-auto-approve-p (tool-name cmd policy)
  "Return non-nil if TOOL-NAME with CMD should be auto-approved under POLICY."
  (pcase policy
    ('all t)
    ('all-safe
     (not (dsh-emash-input--dangerous-command-p cmd)))
    ('rules
     (and (not (dsh-emash-input--dangerous-command-p cmd))
          (or (and (stringp tool-name)
                   (member tool-name dsh-emash-auto-approve-safe-tools))
              (dsh-emash-input--simple-safe-command-p cmd))))
    (_ nil)))

(defun dsh-emash-input--localized-reason (request)
  "Pick the best human-readable reason from dsh approval REQUEST."
  (let* ((disp (dsh-emash-dsh--hash-get request "displayReason"))
         (raw (dsh-emash-dsh--hash-get request "reason"))
         (en (and (hash-table-p disp) (dsh-emash-dsh--hash-get disp "en"))))
    (or en raw "permission requested")))

(defun dsh-emash-input-pending-count (&optional buffer)
  "Return number of queued interactions (for BUFFER, or globally)."
  (if buffer
      (cl-count-if (lambda (item) (eq (plist-get item :buffer) buffer))
                   dsh-emash-input--pending-interactions)
    (length dsh-emash-input--pending-interactions)))

(defun dsh-emash-input--can-prompt-now-p (chat-buf)
  "Return non-nil when it is safe to open an interaction prompt for CHAT-BUF."
  (and (not dsh-emash-input--prompting)
       (zerop (minibuffer-depth))
       (pcase dsh-emash-permission-prompt-policy
         ('always-queue nil)
         ('always-prompt t)
         (_ (or (null chat-buf)
                (not (buffer-live-p chat-buf))
                (eq (current-buffer) chat-buf))))))

(defun dsh-emash-input--prompt-approval (item)
  "Interactively resolve one queued approval ITEM via `completing-read'."
  (let* ((cid (plist-get item :client-id))
         (eid (plist-get item :event-id))
         (chat-buf (plist-get item :buffer))
         (title (plist-get item :title))
         (req (plist-get item :request))
         (cmd (dsh-emash-input--extract-command chat-buf req))
         (detail (if (and cmd (not (equal cmd title)))
                     (format "%s — %s" title cmd)
                   title))
         (choices '(("Allow once" . "allowed-once")
                    ("Reject" . "rejected"))))
    (when (buffer-live-p chat-buf)
      (with-current-buffer chat-buf (force-mode-line-update)))
    (let ((dsh-emash-input--prompting t))
      (condition-case nil
          (let* ((prompt (format "dsh approval [%s]: " detail))
                 (picked (if (functionp dsh-emash-input-permission-reader)
                             (funcall dsh-emash-input-permission-reader
                                      prompt (mapcar #'car choices))
                           (completing-read prompt (mapcar #'car choices) nil t)))
                 (decision (or (cdr (assoc picked choices)) "rejected")))
            (dsh-emash-dsh-events-result
             cid eid (dsh-emash-dsh--ht "kind" "result" "value" decision) nil))
        (quit
         (dsh-emash-dsh-events-result
          cid eid (dsh-emash-dsh--ht "kind" "result" "value" "rejected") nil))))))

(defun dsh-emash-input--read-single-question (q idx total)
  "Prompt user for one dsh AskUserQuestionItem Q (IDX of TOTAL)."
  (let* ((qid (dsh-emash-dsh--hash-get q "id"))
         (qtext (or (dsh-emash-dsh--hash-get q "question") "Question"))
         (multi (eq (dsh-emash-dsh--hash-get q "multiSelect") t))
         (opts (dsh-emash-dsh--hash-get q "options"))
         (labels nil))
    (when (sequencep opts)
      (seq-doseq (o opts)
        (when-let* ((lbl (dsh-emash-dsh--hash-get o "label")))
          (push lbl labels))))
    (setq labels (nreverse labels))
    (let* ((prefix (if (> total 1) (format "Question %d/%d: " idx total) ""))
           (prompt (format "%s%s%s: " prefix qtext
                           (if multi " (comma-separated, empty to skip)"
                             " (empty to skip)"))))
      (cond
       ((functionp dsh-emash-input-question-reader)
        (let ((ans (funcall dsh-emash-input-question-reader prompt labels multi)))
          (cond
           ((or (null ans) (equal ans ""))
            (dsh-emash-dsh--ht "id" qid "selected" []))
           ((listp ans)
            (dsh-emash-dsh--ht "id" qid "selected" (vconcat ans)))
           ((member ans labels)
            (dsh-emash-dsh--ht "id" qid "selected" (vector ans)))
           (t
            (dsh-emash-dsh--ht "id" qid "selected" [] "custom" ans)))))
       ((and labels multi)
        (let* ((picked (completing-read-multiple prompt labels nil nil))
               (known (cl-remove-if-not (lambda (s) (member s labels)) picked))
               (custom (cl-remove-if (lambda (s) (member s labels)) picked))
               (obj (dsh-emash-dsh--ht "id" qid "selected" (vconcat known))))
          (when custom
            (puthash "custom" (string-join custom ", ") obj))
          obj))
       (labels
        (let ((picked (completing-read prompt labels nil nil)))
          (cond
           ((string-empty-p (string-trim picked))
            (dsh-emash-dsh--ht "id" qid "selected" []))
           ((member picked labels)
            (dsh-emash-dsh--ht "id" qid "selected" (vector picked)))
           (t
            (dsh-emash-dsh--ht "id" qid "selected" [] "custom" picked)))))
       (t
        (let ((typed (read-string prompt)))
          (if (string-empty-p (string-trim typed))
              (dsh-emash-dsh--ht "id" qid "selected" [])
            (dsh-emash-dsh--ht "id" qid "selected" [] "custom" typed))))))))

(defun dsh-emash-input--prompt-question (item)
  "Interactively resolve one queued question waterfall ITEM."
  (let* ((cid (plist-get item :client-id))
         (eid (plist-get item :event-id))
         (chat-buf (plist-get item :buffer))
         (req (plist-get item :request))
         (questions (dsh-emash-dsh--hash-get req "questions"))
         (qlist (if (sequencep questions) (append questions nil) nil))
         (total (length qlist)))
    (when (buffer-live-p chat-buf)
      (with-current-buffer chat-buf (force-mode-line-update)))
    (let ((dsh-emash-input--prompting t))
      (condition-case nil
          (let ((answers nil)
                (idx 0))
            (dolist (q qlist)
              (setq idx (1+ idx))
              (push (dsh-emash-input--read-single-question q idx total) answers))
            (dsh-emash-dsh-events-result
             cid eid
             (dsh-emash-dsh--ht
              "kind" "result"
              "value" (dsh-emash-dsh--ht "answers" (vconcat (nreverse answers))))
             nil))
        (quit
         (dsh-emash-dsh-events-result
          cid eid
          (dsh-emash-dsh--ht
           "kind" "rejected"
           "error" (dsh-emash-dsh--ht "name" "cancelled"
                                      "message" "User abandoned the questions"))
          nil))))))

(defun dsh-emash-input--prompt-item (item)
  "Dispatch queued interaction ITEM to the matching reader."
  (pcase (plist-get item :kind)
    ('question (dsh-emash-input--prompt-question item))
    (_ (dsh-emash-input--prompt-approval item))))

(defun dsh-emash-input-answer-pending (&optional buffer)
  "Answer the next pending approval/question (preferring BUFFER if given)."
  (interactive)
  (let ((item (or (and buffer
                       (cl-find-if (lambda (it) (eq (plist-get it :buffer) buffer))
                                   dsh-emash-input--pending-interactions))
                  (car dsh-emash-input--pending-interactions))))
    (unless item
      (user-error "No pending approval or question requests"))
    (setq dsh-emash-input--pending-interactions
          (delq item dsh-emash-input--pending-interactions))
    (dsh-emash-input--prompt-item item)))

(defun dsh-emash-input-cancel-event (event-id)
  "Drop any queued interaction matching EVENT-ID."
  (setq dsh-emash-input--pending-interactions
        (cl-remove-if (lambda (it) (equal (plist-get it :event-id) event-id))
                      dsh-emash-input--pending-interactions))
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'dsh-emash-mode)
          (force-mode-line-update))))))

(defun dsh-emash-input-cancel-pending-for-buffer (buffer)
  "Reject/cancel and drop any pending interactions owned by BUFFER."
  (let ((kept nil))
    (dolist (item dsh-emash-input--pending-interactions)
      (if (eq (plist-get item :buffer) buffer)
          (let ((cid (plist-get item :client-id))
                (eid (plist-get item :event-id)))
            (when (and cid eid)
              (dsh-emash-dsh-events-result
               cid eid
               (if (eq (plist-get item :kind) 'question)
                   (dsh-emash-dsh--ht
                    "kind" "rejected"
                    "error" (dsh-emash-dsh--ht "name" "cancelled"
                                               "message" "Buffer closed"))
                 (dsh-emash-dsh--ht "kind" "result" "value" "rejected"))
               nil)))
        (push item kept)))
    (setq dsh-emash-input--pending-interactions (nreverse kept))))

(defun dsh-emash-input-retire-generation ()
  "Drop all queued interactions from an expired `$events' generation."
  (setq dsh-emash-input--pending-interactions nil))

(defun dsh-emash-input-handle-waterfall (event-name event-id agent-id request)
  "Handle dsh `$events' waterfall EVENT-NAME with auto-approve and safe queueing.
Never steals focus from another buffer or an active minibuffer."
  (let* ((chat-buf (and agent-id (functionp dsh-emash-input-session-buffer-fn)
                        (funcall dsh-emash-input-session-buffer-fn agent-id)))
         (cid dsh-emash-dsh--client-id))
    (cond
     ((equal event-name "approval/request")
      (let* ((tool-name (or (dsh-emash-dsh--hash-get request "toolName") "tool"))
             (cmd (dsh-emash-input--extract-command chat-buf request))
             (reason (dsh-emash-input--localized-reason request))
             (title (format "%s: %s" tool-name reason))
             (policy (if (buffer-live-p chat-buf)
                         (buffer-local-value 'dsh-emash-auto-approve-policy chat-buf)
                       dsh-emash-auto-approve-policy)))
        (if (and policy (dsh-emash-input--should-auto-approve-p tool-name cmd policy))
            (dsh-emash-dsh-events-result
             cid event-id (dsh-emash-dsh--ht "kind" "result" "value" "allowed-once") nil)
          (dsh-emash-input--enqueue-or-prompt
           (list :kind 'approval
                 :client-id cid
                 :event-id event-id
                 :session-id agent-id
                 :buffer chat-buf
                 :title title
                 :request request)))))
     ((equal event-name "user-questions/request")
      (dsh-emash-input--enqueue-or-prompt
       (list :kind 'question
             :client-id cid
             :event-id event-id
             :session-id agent-id
             :buffer chat-buf
             :title "Ask question"
             :request request))))))

(defun dsh-emash-input--enqueue-or-prompt (item)
  "Prompt immediately for ITEM if safe, otherwise enqueue for `C-c C-a'."
  (let ((chat-buf (plist-get item :buffer))
        (title (plist-get item :title)))
    (if (dsh-emash-input--can-prompt-now-p chat-buf)
        (if (or (functionp dsh-emash-input-permission-reader)
                (functionp dsh-emash-input-question-reader))
            (dsh-emash-input--prompt-item item)
          (run-at-time 0 nil
                       (lambda (it)
                         (if (dsh-emash-input--can-prompt-now-p
                              (plist-get it :buffer))
                             (dsh-emash-input--prompt-item it)
                           (setq dsh-emash-input--pending-interactions
                                 (append dsh-emash-input--pending-interactions
                                         (list it)))
                           (when (buffer-live-p (plist-get it :buffer))
                             (with-current-buffer (plist-get it :buffer)
                               (force-mode-line-update)))
                           (message "dsh-emash: interaction pending [%s] (C-c C-a to review)"
                                    (plist-get it :title))))
                       item))
      (setq dsh-emash-input--pending-interactions
            (append dsh-emash-input--pending-interactions (list item)))
      (when (buffer-live-p chat-buf)
        (with-current-buffer chat-buf (force-mode-line-update)))
      (when (zerop (minibuffer-depth))
        (message "dsh-emash: interaction pending in %s [%s] — press C-c C-a"
                 (if (buffer-live-p chat-buf) (buffer-name chat-buf) "dsh")
                 title)))))

(provide 'dsh-emash-input)
;;; dsh-emash-input.el ends here
