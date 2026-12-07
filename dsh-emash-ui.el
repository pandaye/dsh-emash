;;; dsh-emash-ui.el --- TUI-first faces, fragments, folding, and navigation -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, terminal-safe UI primitives carried over from `agy-emash':
;; - Faces tuned for both graphical and `emacs -nw' frames without SVG/PUA icons
;; - Atomic fragment upsert preserving user fold state and window scroll anchor
;; - Collapsible headers (`RET' / `TAB') and `M-,' xref return navigation
;; - Optional zero-dependency Hyperbole integration

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'xref)

;;; Faces (light/dark, terminal-safe)

(defface dsh-emash-prompt-face
  '((((background light)) :foreground "#0f766e" :weight bold)
    (((background dark))  :foreground "#2dd4bf" :weight bold))
  "Face for the editable `❯ ' composer prompt."
  :group 'dsh-emash)

(defface dsh-emash-user-rail-face
  '((((background light)) :foreground "#1967d2" :background "#e6eef2" :weight bold)
    (t                    :foreground "#669df6" :background "#3c3836" :weight bold))
  "Face for the user message heavy left rail (`┃ ')."
  :group 'dsh-emash)

(defface dsh-emash-user-body-face
  '((((background light)) :foreground "#1a73e8" :background "#e6eef2" :extend t)
    (t                    :foreground "#8ab4f8" :background "#3c3836" :extend t))
  "Face for user message blocks (accent blue text, full-width background)."
  :group 'dsh-emash)

(defface dsh-emash-meta-face
  '((t :inherit shadow))
  "Face for timestamps, footers, and muted metadata."
  :group 'dsh-emash)

(defface dsh-emash-thinking-face
  '((((background light)) :foreground "#b45309")
    (((background dark))  :foreground "#f59e0b"))
  "Face for thinking disclosure indicator."
  :group 'dsh-emash)

(defface dsh-emash-tool-running-face
  '((((background light)) :foreground "#7c3aed" :weight bold)
    (((background dark))  :foreground "#a78bfa" :weight bold))
  "Face for running tool indicator."
  :group 'dsh-emash)

(defface dsh-emash-tool-pending-face
  '((((background light)) :foreground "#b45309" :weight bold)
    (((background dark))  :foreground "#fbbf24" :weight bold))
  "Face for permission/question-pending indicator."
  :group 'dsh-emash)

(defface dsh-emash-tool-success-face
  '((((background light)) :foreground "#15803d")
    (((background dark))  :foreground "#4ade80"))
  "Face for completed tool indicator."
  :group 'dsh-emash)

(defface dsh-emash-tool-error-face
  '((((background light)) :foreground "#b91c1c" :weight bold)
    (((background dark))  :foreground "#f87171" :weight bold))
  "Face for failed/cancelled tool indicator."
  :group 'dsh-emash)

(defface dsh-emash-tool-title-face
  '((((background light)) :foreground "#57534e")
    (t                    :foreground "#a89984"))
  "Muted face for tool and thinking headers so process rows recede behind prose."
  :group 'dsh-emash)

(defface dsh-emash-process-rail-face
  '((t :inherit shadow))
  "Face for the faint left rail (`┆ ') marking thinking and tool process rows."
  :group 'dsh-emash)

(defface dsh-emash-tool-prompt-face
  '((((background light)) :foreground "#7c3aed")
    (((background dark))  :foreground "#a78bfa"))
  "Face for the `$ ' command prompt inside bash tool cards."
  :group 'dsh-emash)

(defface dsh-emash-divider-face
  '((t :inherit shadow))
  "Face for subtle horizontal dividers."
  :group 'dsh-emash)

(defface dsh-emash-link-face
  '((t :inherit link))
  "Face for clickable file and web links."
  :group 'dsh-emash)

(defface dsh-emash-button-face
  '((t :inherit shadow :underline t))
  "Face for subtle text buttons (e.g. Copy)."
  :group 'dsh-emash)

(defface dsh-emash-diff-path-face
  '((t :weight bold))
  "Face for file path headers inside diff tool cards."
  :group 'dsh-emash)

(defface dsh-emash-diff-add-face
  '((((background light)) :foreground "#15803d")
    (t                    :foreground "#b8bb26"))
  "Face for added (`+ ') lines inside diff tool cards."
  :group 'dsh-emash)

(defface dsh-emash-diff-del-face
  '((((background light)) :foreground "#b91c1c")
    (t                    :foreground "#fb4934"))
  "Face for removed (`- ') lines inside diff tool cards."
  :group 'dsh-emash)

(defface dsh-emash-diff-context-face
  '((t :inherit shadow))
  "Face for unchanged context lines inside diff tool cards."
  :group 'dsh-emash)

;;; Buffer-local transcript boundary

(defvar-local dsh-emash-ui--composer-start nil
  "Marker (insertion-type t) at the boundary between transcript and composer.")

(defvar-local dsh-emash-ui--fragment-index nil
  "Hash-table mapping fragment block-id to its start marker for O(1) lookup.")

(defun dsh-emash-ui-reset-index ()
  "Clear and release all cached fragment start markers in this buffer."
  (when (hash-table-p dsh-emash-ui--fragment-index)
    (maphash (lambda (_k m)
               (when (markerp m) (set-marker m nil)))
             dsh-emash-ui--fragment-index)
    (clrhash dsh-emash-ui--fragment-index))
  (setq dsh-emash-ui--fragment-index (make-hash-table :test 'equal)))

(defun dsh-emash-ui--index-put (block-id pos)
  "Record POS as the start position of BLOCK-ID in the fragment index."
  (unless (hash-table-p dsh-emash-ui--fragment-index)
    (setq dsh-emash-ui--fragment-index (make-hash-table :test 'equal)))
  (let ((m (gethash block-id dsh-emash-ui--fragment-index)))
    (if (markerp m)
        (set-marker m pos (current-buffer))
      (puthash block-id (copy-marker pos nil) dsh-emash-ui--fragment-index))))

(defun dsh-emash-ui-insert-point ()
  "Return the buffer position where new transcript content should be inserted."
  (if (and (markerp dsh-emash-ui--composer-start)
           (marker-buffer dsh-emash-ui--composer-start))
      (marker-position dsh-emash-ui--composer-start)
    (point-max)))

;;; Viewport following (never yank a user reading older history)

(defun dsh-emash-ui--following-windows ()
  "Return live windows showing the current buffer that are following bottom."
  (let ((wins nil)
        (limit (dsh-emash-ui-insert-point)))
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (when (or (>= (window-point win) limit)
                (>= (window-end win t) (point-max)))
        (push win wins)))
    wins))

(defun dsh-emash-ui--recenter-following (windows)
  "Keep each window in WINDOWS scrolled so the bottom stays visible."
  (dolist (win windows)
    (when (window-live-p win)
      (with-selected-window win
        (when (not (pos-visible-in-window-p (point-max) win))
          (save-excursion
            (goto-char (point-max))
            (recenter -1)))))))

(defmacro dsh-emash-ui-with-transcript-write (&rest body)
  "Execute BODY writing to the read-only transcript without polluting undo.
Preserves viewport position for windows scrolled up reading history and keeps
the chat buffer unmodified."
  (declare (indent 0) (debug t))
  `(let ((inhibit-read-only t)
         (buffer-undo-list t)
         (dsh-emash-ui--follow (dsh-emash-ui--following-windows)))
     (prog1 (progn ,@body)
       (set-buffer-modified-p nil)
       (dsh-emash-ui--recenter-following dsh-emash-ui--follow))))

;;; Xref navigation (`M-,' returns to transcript)

(defun dsh-emash-ui-open-file (path &optional line other-window)
  "Open PATH (optionally jumping to LINE) and push return marker for `M-,'.
When OTHER-WINDOW is non-nil, open in another window."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((expanded (expand-file-name path)))
      (if (not (file-exists-p expanded))
          (message "File not found: %s" expanded)
        (xref-push-marker-stack (point-marker))
        (if other-window
            (find-file-other-window expanded)
          (find-file expanded))
        (when (and (integerp line) (> line 0))
          (goto-char (point-min))
          (forward-line (1- line)))))))

(defun dsh-emash-ui-open-link (url &optional other-window)
  "Open URL: `file://' opens in Emacs with `M-,' return; others browse."
  (cond
   ((string-prefix-p "file://" url)
    (let* ((raw (substring url (length "file://")))
           (parts (split-string raw "#L"))
           (path (url-unhex-string (car parts)))
           (line (and (cadr parts) (string-to-number (cadr parts)))))
      (dsh-emash-ui-open-file path (and line (> line 0) line) other-window)))
   (t
    (browse-url url))))

;;; Optional Hyperbole integration (zero hard dependency)

(defun dsh-emash-ui--resolve-existing-file (raw)
  "Resolve RAW path string to an existing file or directory, or nil."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((direct (expand-file-name raw default-directory)))
      (cond
       ((file-exists-p direct) direct)
       ((and (not (file-name-absolute-p raw))
             (string-match-p "\\.[[:alnum:]]+\\'" raw))
        (when-let* ((proj (ignore-errors (project-current nil default-directory)))
                    (files (ignore-errors (project-files proj)))
                    (suffix (concat "/" raw)))
          (cl-find-if (lambda (f)
                        (or (equal (file-name-nondirectory f) raw)
                            (string-suffix-p suffix f)))
                      files)))
       (t nil)))))

(defun dsh-emash-ui--file-token-at-point ()
  "Extract an existing file path and optional line near point, or nil.
Handles CJK text adjacency, surrounding punctuation, `:LINE', `:LINE:COL',
and `#L<line>' suffixes."
  (save-excursion
    (let* ((bol (line-beginning-position))
           (eol (line-end-position))
           (path-chars "a-zA-Z0-9_./:~#+@%=-")
           (beg (progn (skip-chars-backward path-chars bol) (point)))
           (end (progn (skip-chars-forward path-chars eol) (point)))
           (raw (buffer-substring-no-properties beg end)))
      (setq raw (replace-regexp-in-string "[.:]+\\'" "" raw))
      (when (and (not (string-empty-p raw))
                 (or (string-match-p "[/.~]" raw)
                     (string-match-p ":\\(?:[0-9]+\\)" raw)))
        (let ((path raw)
              (line nil))
          (cond
           ((string-match "\\`\\(.+?\\)#L\\([0-9]+\\)\\(?:-[0-9L]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw))))
           ((string-match "\\`\\(.+?\\):\\([0-9]+\\)\\(?::[0-9]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw)))))
          (when-let* ((resolved (dsh-emash-ui--resolve-existing-file path)))
            (list :kind 'file :path resolved :line line)))))))

(defun dsh-emash-ui--hyperbole-at-point ()
  "Return Hyperbole action target at point in `dsh-emash-mode', or nil."
  (or
   (when-let* ((url (get-text-property (point) 'dsh-emash-link-url)))
     (list :kind 'link :url url))
   (dsh-emash-ui--file-token-at-point)
   (when (get-text-property (point) 'dsh-emash-fragment-header)
     (when-let* ((state (get-text-property (point) 'dsh-emash-fragment-state))
                 (loc (plist-get state :location))
                 (resolved (or (dsh-emash-ui--resolve-existing-file loc) loc)))
       (list :kind 'file :path resolved :line nil)))))

(defun dsh-emash-ui--hyperbole-act (target &optional other-window)
  "Open Hyperbole TARGET (file or link) resolved in `dsh-emash-mode'."
  (pcase (plist-get target :kind)
    ('link (dsh-emash-ui-open-link (plist-get target :url) other-window))
    ('file (dsh-emash-ui-open-file
            (plist-get target :path) (plist-get target :line) other-window))))

(defun dsh-emash-ui--hyperbole-assist (target)
  "Open Hyperbole TARGET in another window (Assist Key)."
  (dsh-emash-ui--hyperbole-act target t))

(with-eval-after-load 'hyperbole
  (let ((entry '((and (derived-mode-p 'dsh-emash-mode)
                      (setq hkey-value (dsh-emash-ui--hyperbole-at-point)))
                 . ((dsh-emash-ui--hyperbole-act hkey-value)
                    . (dsh-emash-ui--hyperbole-assist hkey-value)))))
    (when (boundp 'hkey-alist)
      (unless (member entry hkey-alist)
        (push entry hkey-alist)))
    (when (boundp 'hmouse-alist)
      (unless (member entry hmouse-alist)
        (push entry hmouse-alist)))))

;;; Collapsible fragments

(defvar dsh-emash-ui-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'dsh-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "TAB") #'dsh-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "<mouse-1>") #'dsh-emash-ui-toggle-fold-at-point)
    (define-key map (kbd "o") #'dsh-emash-ui-open-location-at-point)
    map)
  "Keymap active on collapsible fragment header lines.")

(defun dsh-emash-ui-find-fragment (block-id)
  "Return (START . END) of fragment BLOCK-ID in the current buffer, or nil."
  (let* ((cached (and (hash-table-p dsh-emash-ui--fragment-index)
                      (gethash block-id dsh-emash-ui--fragment-index)))
         (cpos (and (markerp cached)
                    (eq (marker-buffer cached) (current-buffer))
                    (marker-position cached))))
    (if (and cpos
             (< cpos (point-max))
             (equal (get-text-property cpos 'dsh-emash-block-id) block-id))
        (cons cpos (or (next-single-property-change cpos 'dsh-emash-block-id)
                       (point-max)))
      (let ((pos (point-min))
            (found nil))
        (while (and (< pos (point-max)) (null found))
          (let ((val (get-text-property pos 'dsh-emash-block-id))
                (next (or (next-single-property-change pos 'dsh-emash-block-id)
                          (point-max))))
            (if (equal val block-id)
                (setq found (cons pos next))
              (setq pos next))))
        (when found
          (dsh-emash-ui--index-put block-id (car found)))
        found))))

(defun dsh-emash-ui--mirror-font-lock-face (str)
  "Mirror `face' properties onto `font-lock-face' across STR."
  (let ((pos 0)
        (len (length str)))
    (while (< pos len)
      (let ((next (or (next-single-property-change pos 'face str) len))
            (val (get-text-property pos 'face str)))
        (when val
          (put-text-property pos next 'font-lock-face val str))
        (setq pos next))))
  str)

(defun dsh-emash-ui--render-fragment-text (state)
  "Build propertized fragment string from snapshot plist STATE."
  (let* ((block-id (plist-get state :id))
         (header (or (plist-get state :header) ""))
         (body (plist-get state :body))
         (folded (plist-get state :folded))
         (location (plist-get state :location))
         (has-body (and (stringp body) (not (string-empty-p body))))
         (rail (propertize "┆ "
                           'face 'dsh-emash-process-rail-face
                           'font-lock-face 'dsh-emash-process-rail-face))
         (chevron (cond
                   ((not has-body) "  ")
                   (folded "▸ ")
                   (t "▾ ")))
         (header-line
          (propertize (concat (propertize chevron 'face 'dsh-emash-meta-face)
                              header "\n")
                      'keymap dsh-emash-ui-header-map
                      'mouse-face 'highlight
                      'help-echo (if location
                                     (format "RET/TAB: toggle | o: open %s" location)
                                   "RET/TAB: toggle details")
                      'dsh-emash-fragment-header t))
         (body-text
          (if (and has-body (not folded))
              (concat body (if (string-suffix-p "\n" body) "" "\n"))
            ""))
         (full (dsh-emash-ui--mirror-font-lock-face
                (concat header-line body-text))))
    (add-text-properties
     0 (length full)
     (list 'dsh-emash-block-id block-id
           'dsh-emash-fragment-state state
           'line-prefix rail
           'wrap-prefix rail
           'read-only t
           'front-sticky '(read-only)
           'rear-nonsticky '(read-only keymap mouse-face line-prefix wrap-prefix
                             font-lock-face dsh-emash-fragment-header
                             dsh-emash-block-id dsh-emash-fragment-state))
     full)
    full))

(cl-defun dsh-emash-ui-upsert-fragment (block-id &key header body (folded t) location)
  "Insert or atomically update collapsible fragment BLOCK-ID.
Preserves the user's manual fold toggle when updating an existing block."
  (let* ((bounds (dsh-emash-ui-find-fragment block-id))
         (existing (and bounds
                        (get-text-property (car bounds)
                                           'dsh-emash-fragment-state)))
         (effective-folded (if existing
                               (plist-get existing :folded)
                             folded))
         (state (list :id block-id
                      :header header
                      :body body
                      :folded effective-folded
                      :location location))
         (rendered (dsh-emash-ui--render-fragment-text state)))
    (dsh-emash-ui-with-transcript-write
      (save-excursion
        (atomic-change-group
          (if bounds
              (let ((start (car bounds)))
                (delete-region start (cdr bounds))
                (goto-char start)
                (insert rendered)
                (dsh-emash-ui--index-put block-id start)
                (cons start (point)))
            (goto-char (dsh-emash-ui-insert-point))
            (let ((start (point)))
              (insert rendered)
              (dsh-emash-ui--index-put block-id start)
              (cons start (point)))))))))

(defun dsh-emash-ui-toggle-fold-at-point (&optional event)
  "Toggle fold state of the fragment at point (or mouse EVENT)."
  (interactive (list last-input-event))
  (when (and event (listp event) (posnp (event-end event)))
    (goto-char (posn-point (event-end event))))
  (let* ((state (get-text-property (point) 'dsh-emash-fragment-state))
         (block-id (and state (plist-get state :id))))
    (when block-id
      (let* ((bounds (dsh-emash-ui-find-fragment block-id))
             (new-state (copy-sequence state))
             (pos-offset (- (point) (car bounds))))
        (plist-put new-state :folded (not (plist-get state :folded)))
        (dsh-emash-ui-with-transcript-write
          (atomic-change-group
            (let ((start (car bounds)))
              (delete-region start (cdr bounds))
              (goto-char start)
              (insert (dsh-emash-ui--render-fragment-text new-state))
              (dsh-emash-ui--index-put block-id start)
              (goto-char (min (+ start pos-offset) (point-max))))))))))

(defun dsh-emash-ui-open-location-at-point ()
  "Open the file location attached to the fragment at point, if any."
  (interactive)
  (let* ((state (get-text-property (point) 'dsh-emash-fragment-state))
         (loc (and state (plist-get state :location))))
    (if loc
        (dsh-emash-ui-open-file loc)
      (message "No file location on this card"))))

(provide 'dsh-emash-ui)
;;; dsh-emash-ui.el ends here
