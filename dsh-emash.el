;;; dsh-emash.el --- TUI-friendly Emacs client for DeepSeek Harness (dsh) -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, ai, dsh
;; URL: https://github.com/pandaye/dsh-emash

;;; Commentary:
;; `dsh-emash' combines `agy-emash''s clean, TUI-first Emacs frontend and
;; keyboard-centric UX with `dsh-emacs''s DeepSeek Harness (`dsh web') backend
;; transport (HTTP RPC + cookie auth + `/api/remote.mux' WebSocket).
;;
;; Entry commands:
;;   `M-x dsh-emash'              — open the session list
;;   `M-x dsh-emash-new-session'  — start a fresh chat session in a directory
;;   `M-x dsh-emash-disconnect'   — disconnect streams and stop managed server
;;   `M-x dsh-emash-open-web'     — open dsh web UI in browser
;;
;; Chat buffer keys:
;;   `C-c C-c'  Send prompt (queue if busy, steer with C-u, cancel if busy+empty)
;;   `C-c C-b'  Cancel the running turn (`session/cancel')
;;   `C-c C-a'  Answer queued approval or question (`$events/result')
;;   `C-c C-t'  Toggle per-chat auto-approve (`off' <-> `all-safe')
;;   `C-c C-m'  Switch model (`session/selectModel')
;;   `C-c C-e'  Switch reasoning effort (`session/selectModel')
;;   `C-c C-p'  Switch permission preset (`permissionPresets/catalog')
;;   `C-c C-l'  Open session list
;;   `C-c C-r'  Reload current session (`C-u' loads fuller history)
;;   `C-c >'    Jump to composer input bottom
;;   `M-p/M-n'  Recall previous / next input
;;   `TAB'      Complete `/` commands/skills or `@` workspace files
;;   `RET'      Toggle folded card or open file link (`M-,' returns)

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'dsh-emash-dsh)
(require 'dsh-emash-ui)
(require 'dsh-emash-markdown)
(require 'dsh-emash-render)
(require 'dsh-emash-input)
(require 'dsh-emash-session)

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

(defvar-local dsh-emash--session-id nil
  "dsh session ID bound to this chat buffer.")

(defvar-local dsh-emash--load-all nil
  "Non-nil when the next `session/follow' snapshot should keep full history.")

(defvar-local dsh-emash--session-questions nil
  "Latest `userQuestions' projection hash-table for this chat buffer.")

(defvar dsh-emash--chat-buffers (make-hash-table :test 'equal)
  "Map from dsh session ID to live chat buffer.")

(defvar dsh-emash-mode-map (make-sparse-keymap)
  "Keymap for `dsh-emash-mode'.")

(define-key dsh-emash-mode-map (kbd "C-c C-c") #'dsh-emash-send-or-cancel)
(define-key dsh-emash-mode-map (kbd "C-c C-b") #'dsh-emash-cancel)
(define-key dsh-emash-mode-map (kbd "C-c C-a") #'dsh-emash-answer-permission)
(define-key dsh-emash-mode-map (kbd "C-c C-t") #'dsh-emash-toggle-auto-approve)
(define-key dsh-emash-mode-map (kbd "C-c C-m") #'dsh-emash-select-model)
(define-key dsh-emash-mode-map (kbd "C-c C-e") #'dsh-emash-select-effort)
(define-key dsh-emash-mode-map (kbd "C-c C-p") #'dsh-emash-select-mode)
(define-key dsh-emash-mode-map (kbd "C-c C-l") #'dsh-emash)
(define-key dsh-emash-mode-map (kbd "C-c C-r") #'dsh-emash-reload-session)
(define-key dsh-emash-mode-map (kbd "C-c >") #'dsh-emash-input-goto-bottom)
(define-key dsh-emash-mode-map (kbd "C-a") #'dsh-emash-input-beginning-of-line)
(define-key dsh-emash-mode-map (kbd "M-p") #'dsh-emash-input-history-prev)
(define-key dsh-emash-mode-map (kbd "M-n") #'dsh-emash-input-history-next)
(define-key dsh-emash-mode-map (kbd "TAB") #'completion-at-point)

(defun dsh-emash--on-kill-buffer ()
  "Clean up follow socket, routing, and pending interactions on buffer kill."
  (dsh-emash-input-cancel-pending-for-buffer (current-buffer))
  (dsh-emash-dsh-follow-disconnect (current-buffer))
  (when dsh-emash--session-id
    (remhash dsh-emash--session-id dsh-emash--chat-buffers))
  (unless (dsh-emash--host-needed-p (current-buffer))
    (dsh-emash-dsh-host-disconnect)))

(define-derived-mode dsh-emash-mode text-mode "DSH"
  "Major mode for interacting with DeepSeek Harness (`dsh') in a TUI-first UI."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local mode-line-misc-info
              (append (copy-sequence (default-value 'mode-line-misc-info))
                      '((:eval (dsh-emash-render-mode-line)))))
  (add-hook 'completion-at-point-functions #'dsh-emash-input-file-capf nil t)
  (add-hook 'completion-at-point-functions #'dsh-emash-input-command-capf nil t)
  (add-hook 'kill-buffer-hook #'dsh-emash--on-kill-buffer nil t)
  (dsh-emash-render-reset-state)
  (dsh-emash-input-setup))

(defun dsh-emash--default-cwd ()
  "Return the current project root or `default-directory'."
  (let ((proj (ignore-errors (project-current nil default-directory))))
    (expand-file-name (if proj (project-root proj) default-directory))))

(defun dsh-emash--buffer-name (session-id &optional title)
  "Compute a readable buffer name for SESSION-ID and optional TITLE."
  (let ((short (if (and (stringp title) (not (string-empty-p title)))
                   (truncate-string-to-width title 28 nil nil "…")
                 (substring session-id 0 (min 8 (length session-id))))))
    (format "*%s*" short)))

(defun dsh-emash--update-buffer-title (title)
  "Rename the current chat buffer to reflect updated session TITLE."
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

(defun dsh-emash--refresh-slash-catalog (buf sid)
  "Fetch `commands/list' and `skills/list' for SID into BUF."
  (dsh-emash-dsh-commands-list
   sid
   (lambda (ok val)
     (when (and ok (buffer-live-p buf))
       (with-current-buffer buf
         (setq dsh-emash-input--available-commands val)))))
  (dsh-emash-dsh-skills-list
   sid
   (lambda (ok val)
     (when (and ok (buffer-live-p buf))
       (with-current-buffer buf
         (setq dsh-emash-input--available-skills
               (dsh-emash-dsh--hash-get val "skills")))))))

(defun dsh-emash--apply-default-model (buf sid)
  "Apply `dsh-emash-default-model' / `dsh-emash-default-effort' to SID in BUF."
  (when (and (or dsh-emash-default-model dsh-emash-default-effort)
             (buffer-live-p buf))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (when (and ok (buffer-live-p buf) (hash-table-p cat))
         (let* ((groups (dsh-emash-dsh--hash-get cat "groups"))
                (def (dsh-emash-dsh--hash-get cat "default"))
                (want-prov (or dsh-emash-default-provider
                               (and def (dsh-emash-dsh--hash-get def "provider"))))
                (want-model (or dsh-emash-default-model
                                (and def (dsh-emash-dsh--hash-get def "model"))))
                (matched-prov nil)
                (matched-effort nil))
           (when (and want-model (sequencep groups))
             (seq-doseq (grp groups)
               (let ((gid (dsh-emash-dsh--hash-get grp "id"))
                     (models (dsh-emash-dsh--hash-get grp "models")))
                 (when (and (or (null want-prov) (equal gid want-prov))
                            (sequencep models))
                   (seq-doseq (m models)
                     (when (equal (dsh-emash-dsh--hash-get m "id") want-model)
                       (setq matched-prov gid)
                       (let* ((reas (dsh-emash-dsh--hash-get m "reasoning"))
                              (effs (and reas (dsh-emash-dsh--hash-get reas "efforts")))
                              (def-eff (and reas (dsh-emash-dsh--hash-get reas "defaultEffort"))))
                         (when (and dsh-emash-default-effort (sequencep effs))
                           (seq-doseq (e effs)
                             (when (equal (dsh-emash-dsh--hash-get e "id")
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
                    (when-let* ((selected (dsh-emash-dsh--hash-get res "selected")))
                      (setq dsh-emash-render--model-selection selected)
                      (force-mode-line-update)))))))))))))

;;; Wire `dsh-emash-dsh' callbacks to frontend handlers

(setq dsh-emash-render-title-fn #'dsh-emash--update-buffer-title)
(setq dsh-emash-input-session-buffer-fn
      (lambda (sid) (gethash sid dsh-emash--chat-buffers)))
(setq dsh-emash-dsh-session-buffer-fn
      (lambda (sid) (gethash sid dsh-emash--chat-buffers)))
(setq dsh-emash-dsh-host-needed-fn #'dsh-emash--host-needed-p)
(setq dsh-emash-dsh-interaction-handler #'dsh-emash-input-handle-waterfall)
(setq dsh-emash-dsh-interaction-cancel-fn #'dsh-emash-input-cancel-event)
(setq dsh-emash-dsh-generation-retired-fn #'dsh-emash-input-retire-generation)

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
            (let ((initial (zerop dsh-emash-render--anchor-seq))
                  (load-all dsh-emash--load-all))
              (setq dsh-emash--load-all nil)
              (when-let* ((projs (dsh-emash-dsh--hash-get snapshot "projections"))
                          (vals (dsh-emash-dsh--hash-get projs "values")))
                (setq dsh-emash--session-questions
                      (dsh-emash-dsh--hash-get vals "userQuestions")))
              (dsh-emash-render-apply-snapshot snapshot load-all)
              (when initial
                (goto-char (point-max))))))))

(setq dsh-emash-dsh-follow-event-fn
      (lambda (buf event)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (dsh-emash-render-handle-event event)))))

(setq dsh-emash-dsh-follow-stream-fn
      (lambda (buf frame)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (dsh-emash-render-handle-assistant-stream frame)))))

;;; Buffer preparation & binding

(defun dsh-emash--prepare-chat-buffer (session-id cwd &optional title)
  "Return a fresh initialized chat buffer for SESSION-ID in CWD."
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
          dsh-emash-render--title title)
    (puthash session-id buf dsh-emash--chat-buffers)))

;;; Interactive commands

;;;###autoload
(defun dsh-emash ()
  "Open the dsh-emash session list."
  (interactive)
  (let ((cwd (dsh-emash--default-cwd)))
    (with-current-buffer (get-buffer-create dsh-emash-session-buffer-name)
      (setq dsh-emash-session--cwd cwd))
    (dsh-emash-session-refresh)))

;;;###autoload
(defun dsh-emash-new-session (&optional cwd)
  "Start a new DeepSeek Harness session in CWD (defaults to project root)."
  (interactive)
  (let ((dir (expand-file-name (or cwd (dsh-emash--default-cwd)))))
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
              (let* ((sid (dsh-emash-dsh--hash-get res "sessionId"))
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
      (let* ((dir (expand-file-name (or cwd (dsh-emash--default-cwd))))
             (buf (dsh-emash--prepare-chat-buffer session-id dir title)))
        (pop-to-buffer buf)
        (dsh-emash-dsh-ensure
         (lambda (ok err)
           (when (buffer-live-p buf)
             (if (not ok)
                 (with-current-buffer buf
                   (dsh-emash-render-error (dsh-emash-dsh-error-message err)))
               (dsh-emash--bind-session buf session-id dir title)
               (dsh-emash-dsh-follow-connect buf session-id)
               (dsh-emash--refresh-slash-catalog buf session-id)))))))))

(defun dsh-emash-reload-session (&optional load-all)
  "Clear the current transcript and reload it from dsh `session/follow'.
With prefix argument LOAD-ALL (`C-u C-c C-r'), request fuller history."
  (interactive "P")
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id))
    (let ((inhibit-read-only t)
          (buffer-undo-list t))
      (erase-buffer))
    (dsh-emash-render-reset-state)
    (dsh-emash-input-setup)
    (setq dsh-emash--load-all (and load-all t))
    (dsh-emash-dsh-follow-connect buf sid (and load-all t))
    (dsh-emash--refresh-slash-catalog buf sid)))

(defun dsh-emash--send-prompt (buf sid raw text mode)
  "Submit TEXT (from RAW) to dsh SID in BUF with MODE (`queue' or `steer')."
  (let ((req-id (dsh-emash-dsh--next-id "msg")))
    (with-current-buffer buf
      (push req-id dsh-emash-render--pending-user-ids)
      (setq dsh-emash-render--busy t
            dsh-emash-render--last-user-text text)
      (dsh-emash-render-user-message text)
      (force-mode-line-update))
    (dsh-emash-dsh-session-prompt
     sid req-id text mode
     (lambda (ok res)
       (when (and (not ok) (buffer-live-p buf))
         (with-current-buffer buf
           (setq dsh-emash-render--pending-user-ids
                 (delete req-id dsh-emash-render--pending-user-ids))
           (dsh-emash-render-error (dsh-emash-dsh-error-message res))
           (when (string-empty-p (string-trim (dsh-emash-input-text)))
             (dsh-emash-input-replace raw))))))))

(defun dsh-emash-send-or-cancel (&optional steer)
  "Submit input, queue/steer if busy, or cancel if busy with empty input.
With prefix argument STEER (`C-u C-c C-c') while busy, steers the running turn."
  (interactive "P")
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let* ((raw (dsh-emash-input-text))
         (text (string-trim raw))
         (buf (current-buffer))
         (sid dsh-emash--session-id))
    (cond
     ((and dsh-emash-render--busy (string-empty-p text))
      (dsh-emash-cancel))
     ((string-empty-p text)
      (message "Please enter a message"))
     ((string-prefix-p "/" text)
      (dsh-emash-input-record-history text)
      (dsh-emash-input-clear)
      (dsh-emash-dsh-commands-execute
       sid text
       (lambda (ok val)
         (when (buffer-live-p buf)
           (cond
            ((not ok)
             (with-current-buffer buf
               (dsh-emash-render-error (dsh-emash-dsh-error-message val))
               (when (string-empty-p (string-trim (dsh-emash-input-text)))
                 (dsh-emash-input-replace raw))))
            ;; Admission miss (e.g. a `/skill' invocation): forward as prompt
            ((null val)
             (dsh-emash--send-prompt buf sid raw text
                                     (if (and steer dsh-emash-render--busy)
                                         "steer" "queue"))))))))
     (t
      (dsh-emash-input-record-history text)
      (dsh-emash-input-clear)
      (dsh-emash--send-prompt buf sid raw text
                              (if (and steer dsh-emash-render--busy)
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
  "Switch the active model (and optional effort) via `session/modelCatalog'."
  (interactive)
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id)
        (cur dsh-emash-render--model-selection))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch model catalog: %s"
                    (dsh-emash-dsh-error-message cat))
         (let* ((groups (dsh-emash-dsh--hash-get cat "groups"))
                (cur-model (and cur (dsh-emash-dsh--hash-get cur "model")))
                (cur-eff (and cur (dsh-emash-dsh--hash-get cur "reasoningEffort")))
                (choices nil))
           (when (sequencep groups)
             (seq-doseq (grp groups)
               (let ((gid (dsh-emash-dsh--hash-get grp "id"))
                     (gname (or (dsh-emash-dsh--hash-get grp "name")
                                (dsh-emash-dsh--hash-get grp "id")))
                     (models (dsh-emash-dsh--hash-get grp "models")))
                 (when (sequencep models)
                   (seq-doseq (m models)
                     (let* ((mid (dsh-emash-dsh--hash-get m "id"))
                            (mname (or (dsh-emash-dsh--hash-get m "name") mid))
                            (reas (dsh-emash-dsh--hash-get m "reasoning"))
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
                      (efforts (and reas (dsh-emash-dsh--hash-get reas "efforts")))
                      (def-eff (and reas (dsh-emash-dsh--hash-get reas "defaultEffort")))
                      (effort nil))
                 (when (and (sequencep efforts) (> (length efforts) 0))
                   (let ((ec nil))
                     (seq-doseq (e efforts)
                       (let* ((eid (dsh-emash-dsh--hash-get e "id"))
                              (ename (or (dsh-emash-dsh--hash-get e "name") eid)))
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
                            (when-let* ((sel (dsh-emash-dsh--hash-get res "selected")))
                              (setq dsh-emash-render--model-selection sel)
                              (force-mode-line-update))
                            (message "Model set to %s%s"
                                     mid (if effort (format " (%s)" effort) ""))))
                      (message "Failed to switch model: %s"
                               (dsh-emash-dsh-error-message res))))))
             (quit (message "Model selection cancelled")))))))))

(defun dsh-emash-select-effort ()
  "Switch the reasoning effort for the current session's active model."
  (interactive)
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((buf (current-buffer))
        (sid dsh-emash--session-id)
        (cur dsh-emash-render--model-selection))
    (dsh-emash-dsh-model-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch model catalog: %s"
                    (dsh-emash-dsh-error-message cat))
         (let* ((def (dsh-emash-dsh--hash-get cat "default"))
                (prov (or (and cur (dsh-emash-dsh--hash-get cur "provider"))
                          (and def (dsh-emash-dsh--hash-get def "provider"))))
                (mid (or (and cur (dsh-emash-dsh--hash-get cur "model"))
                         (and def (dsh-emash-dsh--hash-get def "model"))))
                (cur-eff (and cur (dsh-emash-dsh--hash-get cur "reasoningEffort")))
                (groups (dsh-emash-dsh--hash-get cat "groups"))
                (efforts nil))
           (when (and prov mid (sequencep groups))
             (seq-doseq (grp groups)
               (when (equal (dsh-emash-dsh--hash-get grp "id") prov)
                 (when-let* ((models (dsh-emash-dsh--hash-get grp "models")))
                   (seq-doseq (m models)
                     (when (equal (dsh-emash-dsh--hash-get m "id") mid)
                       (when-let* ((reas (dsh-emash-dsh--hash-get m "reasoning")))
                         (setq efforts (dsh-emash-dsh--hash-get reas "efforts")))))))))
           (if (not (and (sequencep efforts) (> (length efforts) 0)))
               (message "Model `%s' has no reasoning effort options" (or mid "-"))
             (condition-case nil
                 (let ((ec nil))
                   (seq-doseq (e efforts)
                     (let* ((eid (dsh-emash-dsh--hash-get e "id"))
                            (ename (or (dsh-emash-dsh--hash-get e "name") eid)))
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
                                  (when-let* ((sel (dsh-emash-dsh--hash-get res "selected")))
                                    (setq dsh-emash-render--model-selection sel)
                                    (force-mode-line-update))
                                  (message "Reasoning effort set to %s" val)))
                            (message "Failed to update effort: %s"
                                     (dsh-emash-dsh-error-message res))))))))
               (quit (message "Effort selection cancelled"))))))))))

(defun dsh-emash-select-mode ()
  "Switch the dsh permission preset via `permissionPresets/catalog'."
  (interactive)
  (unless dsh-emash--session-id
    (user-error "No active dsh session in this buffer"))
  (let ((sid dsh-emash--session-id)
        (cur dsh-emash-render--permission-preset))
    (dsh-emash-dsh-permission-catalog
     (lambda (ok cat)
       (if (not ok)
           (message "Failed to fetch permission presets: %s"
                    (dsh-emash-dsh-error-message cat))
         (let ((options (dsh-emash-dsh--hash-get cat "options"))
               (choices nil))
           (when (sequencep options)
             (seq-doseq (opt options)
               (let* ((val (dsh-emash-dsh--hash-get opt "value"))
                      (name (or (dsh-emash-dsh--hash-get opt "name") val))
                      (desc (dsh-emash-dsh--hash-get opt "description"))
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
  "Answer the next pending approval/question request (preferring current chat).
If none is queued on `$events', checks `continued' timed questions in this chat."
  (interactive)
  (let ((buf (when (derived-mode-p 'dsh-emash-mode) (current-buffer))))
    (if (> (dsh-emash-input-pending-count) 0)
        (dsh-emash-input-answer-pending buf)
      (let* ((active (and buf dsh-emash--session-questions
                          (dsh-emash-dsh--hash-get dsh-emash--session-questions "active")))
             (continued nil))
        (when (sequencep active)
          (seq-doseq (q active)
            (when (equal (dsh-emash-dsh--hash-get q "state") "continued")
              (push q continued))))
        (setq continued (nreverse continued))
        (if (null continued)
            (user-error "No pending approval or question requests")
          (let* ((entry (car continued))
                 (call-id (dsh-emash-dsh--hash-get entry "callId"))
                 (qs (dsh-emash-dsh--hash-get entry "questions"))
                 (qlist (if (sequencep qs) (append qs nil) nil))
                 (total (length qlist))
                 (answers nil)
                 (idx 0))
            (dolist (q qlist)
              (setq idx (1+ idx))
              (push (dsh-emash-input--read-single-question q idx total) answers))
            (dsh-emash-dsh-question-answer
             dsh-emash--session-id call-id (vconcat (nreverse answers))
             (lambda (ok val)
               (if (and ok (eq val t))
                   (message "Submitted late answer")
                 (message "Question answer not accepted: %s"
                          (dsh-emash-dsh-error-message val)))))))))))

(defun dsh-emash-toggle-auto-approve (&optional choose)
  "Toggle buffer-local client auto-approval between off and `all-safe'.
With prefix argument CHOOSE (`C-u C-c C-t'), pick a specific policy
\(`off', `rules', `all-safe', or `all')."
  (interactive "P")
  (let* ((choices '(("off (always ask)" . nil)
                    ("rules (safe tools/commands + denylist)" . rules)
                    ("all-safe (auto-approve except dangerous commands)" . all-safe)
                    ("all (auto-approve everything, unsafe)" . all)))
         (next (if choose
                   (cdr (assoc (completing-read "Auto-approve policy: "
                                                (mapcar #'car choices) nil t)
                               choices))
                 (if dsh-emash-auto-approve-policy nil 'all-safe))))
    (setq-local dsh-emash-auto-approve-policy next)
    (when next
      (let ((buf (current-buffer))
            (remaining nil))
        (dolist (item dsh-emash-input--pending-interactions)
          (if (and (eq (plist-get item :buffer) buf)
                   (eq (plist-get item :kind) 'approval)
                   (let* ((req (plist-get item :request))
                          (tool (or (dsh-emash-dsh--hash-get req "toolName") "tool"))
                          (cmd (dsh-emash-input--extract-command buf req)))
                     (dsh-emash-input--should-auto-approve-p tool cmd next)))
              (dsh-emash-dsh-events-result
               (plist-get item :client-id)
               (plist-get item :event-id)
               (dsh-emash-dsh--ht "kind" "result" "value" "allowed-once")
               nil)
            (push item remaining)))
        (setq dsh-emash-input--pending-interactions (nreverse remaining))))
    (force-mode-line-update)
    (message "dsh-emash auto-approve (this chat): %s" (or next "off"))))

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
               (dsh-emash-dsh-follow-disconnect buf)))
           dsh-emash--chat-buffers)
  (dsh-emash-dsh-host-disconnect)
  (if (dsh-emash-dsh-stop-server)
      (message "dsh-emash disconnected and stopped managed server")
    (message "dsh-emash disconnected")))

;;;###autoload
(defun dsh-emash-reload ()
  "Reload all local `dsh-emash' source modules and refresh face defaults."
  (interactive)
  (let* ((dir (file-name-directory (or (locate-library "dsh-emash.el")
                                       (locate-library "dsh-emash")
                                       (user-error "Cannot locate dsh-emash source"))))
         (files '("dsh-emash-dsh.el"
                  "dsh-emash-ui.el"
                  "dsh-emash-markdown.el"
                  "dsh-emash-render.el"
                  "dsh-emash-input.el"
                  "dsh-emash-session.el"
                  "dsh-emash.el")))
    (dolist (face (face-list))
      (when (string-prefix-p "dsh-emash-" (symbol-name face))
        (put face 'face-defface-spec nil)))
    (dolist (f files)
      (load (expand-file-name f dir) nil t))
    (dolist (face (face-list))
      (when (string-prefix-p "dsh-emash-" (symbol-name face))
        (face-spec-recalc face nil)))
    (when (and (derived-mode-p 'dsh-emash-mode) dsh-emash--session-id)
      (dsh-emash-reload-session))
    (message "Reloaded dsh-emash from %s" dir)))

(provide 'dsh-emash)
;;; dsh-emash.el ends here
