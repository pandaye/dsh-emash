;;; dsh-emash-session.el --- Session list view for dsh-emash -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, TUI-friendly session list buffer (`*dsh-emash-sessions*') backed
;; by dsh `session/list'.  Groups sessions by `cwd' with a compact Recents
;; section at the top.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dsh-emash-dsh)
(require 'dsh-emash-ui)

(declare-function dsh-emash-open-session "dsh-emash" (session-id &optional cwd title))
(declare-function dsh-emash-new-session "dsh-emash" (&optional cwd))
(declare-function dsh-emash-open-web "dsh-emash" ())

(defconst dsh-emash-session-buffer-name "*dsh-emash-sessions*"
  "Name of the dsh-emash session list buffer.")

(defcustom dsh-emash-session-recents-limit 10
  "Maximum number of sessions shown in the top Recents section (0 hides it)."
  :type 'integer
  :group 'dsh-emash)

(defvar-local dsh-emash-session--cwd nil
  "Hint directory associated with this session list buffer.")

(defvar-local dsh-emash-session--items nil
  "Cached list of session hash-tables from the latest `session/list'.")

(defvar dsh-emash-session-list-mode-map (make-sparse-keymap)
  "Keymap for `dsh-emash-session-list-mode'.")

(define-key dsh-emash-session-list-mode-map (kbd "RET") #'dsh-emash-session-open-at-point)
(define-key dsh-emash-session-list-mode-map (kbd "c") #'dsh-emash-session-create-at-point)
(define-key dsh-emash-session-list-mode-map (kbd "r") #'dsh-emash-session-rename-at-point)
(define-key dsh-emash-session-list-mode-map (kbd "a") #'dsh-emash-session-archive-at-point)
(define-key dsh-emash-session-list-mode-map (kbd "w") #'dsh-emash-open-web)
(define-key dsh-emash-session-list-mode-map (kbd "g") #'dsh-emash-session-refresh)
(define-key dsh-emash-session-list-mode-map (kbd "n") #'next-line)
(define-key dsh-emash-session-list-mode-map (kbd "p") #'previous-line)

(define-derived-mode dsh-emash-session-list-mode special-mode "DSH-Sessions"
  "Major mode for browsing and opening dsh sessions."
  (setq truncate-lines t))

(defun dsh-emash-session--format-time (val)
  "Format epoch ms number or ISO-8601 string VAL as compact MM-DD HH:MM."
  (cond
   ((numberp val)
    (format-time-string "%m-%d %H:%M" (seconds-to-time (/ (float val) 1000.0))))
   ((and (stringp val)
         (string-match "\\`[0-9]\\{4\\}-\\([0-9]\\{2\\}-[0-9]\\{2\\}\\)T\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)"
                       val))
    (format "%s %s" (match-string 1 val) (match-string 2 val)))
   ((stringp val) val)
   (t "")))

(defun dsh-emash-session--extract-title (session)
  "Extract display title for dsh SessionSummary hash-table SESSION."
  (let* ((projs (dsh-emash-dsh--hash-get session "projections"))
         (vals (and projs (dsh-emash-dsh--hash-get projs "values")))
         (ptitle (and vals (dsh-emash-dsh--hash-get vals "title")))
         (title (or (and (stringp ptitle) (not (string-empty-p ptitle)) ptitle)
                    (dsh-emash-dsh--hash-get session "title"))))
    (if (and (stringp title) (not (string-empty-p title)))
        title
      (if (eq (dsh-emash-dsh--hash-get session "blank") t)
          "New Session"
        "Untitled"))))

(defun dsh-emash-session--insert-row (session &optional show-cwd)
  "Insert one selectable session row for SESSION hash-table."
  (let* ((sid (or (dsh-emash-dsh--hash-get session "sessionId") ""))
         (cwd (or (dsh-emash-dsh--hash-get session "cwd") ""))
         (title (dsh-emash-session--extract-title session))
         (running (eq (dsh-emash-dsh--hash-get session "running") t))
         (updated (dsh-emash-session--format-time
                   (dsh-emash-dsh--hash-get session "updatedAt")))
         (dir-tag (when (and show-cwd (not (string-empty-p cwd)))
                    (propertize (format "  [%s]" (file-name-nondirectory
                                                  (directory-file-name cwd)))
                                'face 'dsh-emash-meta-face)))
         (dot (propertize "● " 'face (if running
                                         'dsh-emash-tool-pending-face
                                       'dsh-emash-meta-face)))
         (line (concat "  "
                       dot
                       (propertize title 'face 'bold)
                       (or dir-tag "")
                       (unless (string-empty-p updated)
                         (propertize (format "  %s" updated)
                                     'face 'dsh-emash-meta-face))
                       "\n")))
    (insert (propertize line
                        'dsh-emash-session-id sid
                        'dsh-emash-session-cwd cwd
                        'dsh-emash-session-title title
                        'mouse-face 'highlight))))

(defun dsh-emash-session-render (sessions)
  "Render SESSIONS (sequence of SessionSummary hash-tables) into list buffer."
  (let* ((inhibit-read-only t)
         (raw (if (sequencep sessions) (append sessions nil) nil))
         ;; Hide subagent child sessions from the top-level list
         (items (cl-remove-if
                 (lambda (s)
                   (equal (dsh-emash-dsh--hash-get s "origin") "subagent"))
                 raw)))
    (setq dsh-emash-session--items items)
    (erase-buffer)
    (insert (propertize "dsh-emash Sessions" 'face 'bold)
            (propertize "   [RET: open  c: new  r: rename  a: archive  w: web  g: refresh  q: quit]\n"
                        'face 'dsh-emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'dsh-emash-divider-face))
    (if (null items)
        (insert (propertize "  No sessions found. Press `c' to start a new session.\n"
                            'face 'dsh-emash-meta-face))
      (when (> dsh-emash-session-recents-limit 0)
        (insert (propertize "Recents\n" 'face 'dsh-emash-prompt-face))
        (let ((count 0))
          (dolist (s items)
            (when (< count dsh-emash-session-recents-limit)
              (dsh-emash-session--insert-row s t)
              (setq count (1+ count)))))
        (insert "\n"))
      (let ((groups (make-hash-table :test 'equal))
            (order nil))
        (dolist (s items)
          (let ((cwd (or (dsh-emash-dsh--hash-get s "cwd") "(unknown)")))
            (unless (gethash cwd groups)
              (push cwd order))
            (push s (gethash cwd groups))))
        (dolist (cwd (nreverse order))
          (insert (propertize (concat (abbreviate-file-name cwd) "\n")
                              'face 'dsh-emash-prompt-face
                              'dsh-emash-group-cwd cwd))
          (dolist (s (nreverse (gethash cwd groups)))
            (dsh-emash-session--insert-row s nil))
          (insert "\n"))))
    (goto-char (point-min))
    (forward-line 3)))

(defun dsh-emash-session-open-at-point ()
  "Open the session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'dsh-emash-session-id))
        (cwd (get-text-property (point) 'dsh-emash-session-cwd))
        (title (get-text-property (point) 'dsh-emash-session-title)))
    (if sid
        (dsh-emash-open-session sid cwd title)
      (user-error "No session on this line"))))

(defun dsh-emash-session-create-at-point ()
  "Create a new session in the directory at point or current default directory."
  (interactive)
  (let ((cwd (or (get-text-property (point) 'dsh-emash-session-cwd)
                 (get-text-property (point) 'dsh-emash-group-cwd)
                 dsh-emash-session--cwd
                 default-directory)))
    (dsh-emash-new-session cwd)))

(defun dsh-emash-session-rename-at-point ()
  "Rename the session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'dsh-emash-session-id))
        (cur (get-text-property (point) 'dsh-emash-session-title)))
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
  "Archive the session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'dsh-emash-session-id))
        (title (get-text-property (point) 'dsh-emash-session-title)))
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
  "Fetch the latest session list from dsh and repaint `*dsh-emash-sessions*'."
  (interactive)
  (let ((buf (get-buffer-create dsh-emash-session-buffer-name))
        (cwd (or dsh-emash-session--cwd default-directory)))
    (with-current-buffer buf
      (unless (derived-mode-p 'dsh-emash-session-list-mode)
        (dsh-emash-session-list-mode))
      (setq dsh-emash-session--cwd cwd)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Loading sessions from dsh…\n"
                            'face 'dsh-emash-meta-face))))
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
                          'face 'dsh-emash-tool-error-face)))))
         (dsh-emash-dsh-session-list
          (lambda (list-ok res)
            (when (buffer-live-p buf)
              (with-current-buffer buf
                (if list-ok
                    (dsh-emash-session-render
                     (dsh-emash-dsh--hash-get res "items"))
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (insert (propertize
                             (format "session/list failed: %s\n"
                                     (dsh-emash-dsh-error-message res))
                             'face 'dsh-emash-tool-error-face)))))))))))
    (pop-to-buffer buf)))

(provide 'dsh-emash-session)
;;; dsh-emash-session.el ends here
