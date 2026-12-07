;;; dsh-emash-markdown.el --- Terminal-safe Markdown formatting for dsh-emash -*- lexical-binding: t; -*-

;; Author: dsh-emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Lightweight, zero-dependency, TUI-safe Markdown highlighter for assistant
;; replies.  Handles fenced code blocks, aligned Unicode tables (with CJK
;; width calculation, column wrapping, alignment, inline markup, and `<br>'
;; breaks), headings, blockquotes, multi-level lists, inline code, bold,
;; strikethrough, and clickable `file://' or `http(s)://' links.

;;; Code:

(require 'cl-lib)
(require 'org-faces)
(require 'subr-x)
(require 'dsh-emash-ui)

(defcustom dsh-emash-markdown-table-use-unicode-borders t
  "When non-nil, draw Markdown tables with Unicode box-drawing borders."
  :type 'boolean
  :group 'dsh-emash)

(defcustom dsh-emash-markdown-table-max-width-fraction 0.95
  "Maximum fraction of window width used before wrapping table columns."
  :type 'number
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-1-face
  '((t :inherit org-level-1 :weight bold :underline nil))
  "Face for level-1 Markdown headings (matches `org-level-1')."
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-2-face
  '((t :inherit org-level-2 :weight bold :underline nil))
  "Face for level-2 Markdown headings (matches `org-level-2')."
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-3-face
  '((t :inherit org-level-3 :weight bold :underline nil))
  "Face for level-3 Markdown headings (matches `org-level-3')."
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-4-face
  '((t :inherit org-level-4 :weight bold :underline nil))
  "Face for level-4 Markdown headings (matches `org-level-4')."
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-5-face
  '((t :inherit org-level-5 :weight bold :underline nil))
  "Face for level-5 Markdown headings (matches `org-level-5')."
  :group 'dsh-emash)

(defface dsh-emash-markdown-heading-6-face
  '((t :inherit org-level-6 :weight bold :underline nil))
  "Face for level-6 Markdown headings (matches `org-level-6')."
  :group 'dsh-emash)

(defun dsh-emash-markdown--heading-face (level)
  "Return the heading face symbol for Markdown heading LEVEL (1..6)."
  (pcase level
    (1 'dsh-emash-markdown-heading-1-face)
    (2 'dsh-emash-markdown-heading-2-face)
    (3 'dsh-emash-markdown-heading-3-face)
    (4 'dsh-emash-markdown-heading-4-face)
    (5 'dsh-emash-markdown-heading-5-face)
    (_ 'dsh-emash-markdown-heading-6-face)))

(defface dsh-emash-markdown-code-face
  '((((background light)) :foreground "#0f766e")
    (((background dark))  :foreground "#5eead4"))
  "Face for inline code and code block content."
  :group 'dsh-emash)

(defface dsh-emash-markdown-code-lang-face
  '((t :inherit shadow :slant italic))
  "Face for fenced code block language labels."
  :group 'dsh-emash)

(defface dsh-emash-markdown-quote-face
  '((((background light)) :foreground "#475569" :slant italic)
    (t                    :foreground "#c0c0c0" :slant italic))
  "Face for Markdown blockquote text."
  :group 'dsh-emash)

(defface dsh-emash-markdown-quote-bar-face
  '((((background light)) :foreground "#64748b" :weight bold)
    (t                    :foreground "#83a598" :weight bold))
  "Face for the vertical bar prefix of Markdown blockquotes."
  :group 'dsh-emash)

(defface dsh-emash-markdown-list-1-face
  '((t :inherit org-level-1 :weight bold))
  "Face for level-1 Markdown list markers."
  :group 'dsh-emash)

(defface dsh-emash-markdown-list-2-face
  '((t :inherit org-level-2 :weight bold))
  "Face for level-2 Markdown list markers."
  :group 'dsh-emash)

(defface dsh-emash-markdown-list-3-face
  '((t :inherit org-level-3 :weight bold))
  "Face for level-3 Markdown list markers."
  :group 'dsh-emash)

(defface dsh-emash-markdown-list-4-face
  '((t :inherit org-level-4 :weight bold))
  "Face for level-4+ Markdown list markers."
  :group 'dsh-emash)

(defun dsh-emash-markdown--list-face (level)
  "Return the marker face for 0-based list nesting LEVEL."
  (pcase (mod level 4)
    (0 'dsh-emash-markdown-list-1-face)
    (1 'dsh-emash-markdown-list-2-face)
    (2 'dsh-emash-markdown-list-3-face)
    (_ 'dsh-emash-markdown-list-4-face)))

(defun dsh-emash-markdown--list-bullet (level)
  "Return the visual bullet glyph for 0-based list nesting LEVEL."
  (pcase level
    (0 "•")
    (1 "◦")
    (2 "▪")
    (_ "▫")))

(defun dsh-emash-markdown--list-level (indent stack)
  "Compute (LEVEL . NEW-STACK) for leading INDENT width given indent STACK."
  (let ((s stack))
    (while (and s (> (car s) indent))
      (setq s (cdr s)))
    (when (or (null s) (< (car s) indent))
      (push indent s))
    (cons (1- (length s)) s)))

(defface dsh-emash-markdown-table-header-face
  '((t :inherit bold))
  "Face for Markdown table header row content."
  :group 'dsh-emash)

(defface dsh-emash-markdown-table-border-face
  '((t :inherit shadow))
  "Face for Markdown table borders."
  :group 'dsh-emash)

(defface dsh-emash-markdown-table-zebra-face
  '((t :inherit default))
  "Face for alternating data rows in Markdown tables."
  :group 'dsh-emash)

(defun dsh-emash-markdown--open-link (url)
  "Open URL: `file://' URLs open in Emacs with `M-,' return; others browse."
  (dsh-emash-ui-open-link url))

(defun dsh-emash-markdown--make-link-map (url)
  "Return a keymap opening URL on RET or mouse-1."
  (let ((map (make-sparse-keymap))
        (fn (lambda () (interactive) (dsh-emash-markdown--open-link url))))
    (define-key map (kbd "RET") fn)
    (define-key map (kbd "<mouse-1>") fn)
    map))

(defun dsh-emash-markdown--fontify-inline (start end)
  "Apply inline Markdown styling inside START..END (destructive replacement)."
  (let ((end-marker (copy-marker end t)))
    (unwind-protect
        (progn
          (goto-char start)
          (while (re-search-forward "\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))" end-marker t)
            (let* ((label (match-string 1))
                   (url (match-string 2))
                   (rep (propertize label
                                    'face 'dsh-emash-link-face
                                    'mouse-face 'highlight
                                    'help-echo url
                                    'dsh-emash-link-url url
                                    'keymap (dsh-emash-markdown--make-link-map url))))
              (replace-match rep t t)))
          (goto-char start)
          (while (re-search-forward "`\\([^`\n]+\\)`" end-marker t)
            (let ((code (propertize (match-string 1)
                                    'face 'dsh-emash-markdown-code-face)))
              (replace-match code t t)))
          (goto-char start)
          (while (re-search-forward "\\*\\*\\([^*\n]+\\)\\*\\*" end-marker t)
            (let ((bold (propertize (match-string 1) 'face 'bold)))
              (replace-match bold t t)))
          (goto-char start)
          (while (re-search-forward "~~\\([^~\n]+\\)~~" end-marker t)
            (let ((strike (propertize (match-string 1)
                                      'face '(:strike-through t))))
              (replace-match strike t t))))
      (set-marker end-marker nil))))

;;; Markdown tables (CJK-accurate terminal alignment)

(defun dsh-emash-markdown--table-line-p (line)
  "Return non-nil if LINE looks like a Markdown table row."
  (and (stringp line)
       (not (string-empty-p (string-trim line)))
       (not (string-match-p "^[ \t]*```" line))
       (string-match-p "|" line)))

(defun dsh-emash-markdown--split-table-cells (line)
  "Split GFM table LINE into trimmed cell strings, honoring `\\|' escapes."
  (let* ((s (string-trim line))
         (len (length s))
         (start (if (and (> len 0) (eq (aref s 0) ?|)) 1 0))
         (end (if (and (> len start)
                       (eq (aref s (1- len)) ?|)
                       (not (and (> (1- len) start)
                                 (eq (aref s (- len 2)) ?\\))))
                  (1- len)
                len))
         (cells nil)
         (cur "")
         (i start))
    (while (< i end)
      (let ((ch (aref s i)))
        (cond
         ((and (eq ch ?\\) (< (1+ i) end) (eq (aref s (1+ i)) ?|))
          (setq cur (concat cur "|")
                i (+ i 2)))
         ((eq ch ?|)
          (push (string-trim cur) cells)
          (setq cur ""
                i (1+ i)))
         (t
          (setq cur (concat cur (char-to-string ch))
                i (1+ i))))))
    (push (string-trim cur) cells)
    (nreverse cells)))

(defun dsh-emash-markdown--separator-row-p (cells)
  "Return non-nil when CELLS form a valid GFM table delimiter row."
  (and cells
       (cl-every (lambda (cell)
                   (string-match-p "\\`:?-+:?\\'" cell))
                 cells)))

(defun dsh-emash-markdown--parse-alignments (sep-cells)
  "Parse column alignment symbols (`left', `center', `right') from SEP-CELLS."
  (mapcar (lambda (cell)
            (let ((left (string-prefix-p ":" cell))
                  (right (string-suffix-p ":" cell)))
              (cond
               ((and left right) 'center)
               (right 'right)
               (t 'left))))
          sep-cells))

(defun dsh-emash-markdown--format-cell (raw)
  "Render inline Markdown and `<br>' line breaks in table cell RAW."
  (let ((normalized (replace-regexp-in-string
                     "<[bB][rR][ \t]*/?>" "\n" (or raw ""))))
    (with-temp-buffer
      (insert normalized)
      (goto-char (point-min))
      (while (not (eobp))
        (dsh-emash-markdown--fontify-inline
         (line-beginning-position) (line-end-position))
        (forward-line 1))
      (buffer-string))))

(defun dsh-emash-markdown--table-target-width (&optional window)
  "Return target total display column width for a table in WINDOW."
  (let* ((wins (if (window-live-p window)
                   (list window)
                 (get-buffer-window-list (current-buffer) nil t)))
         (win-width (if wins
                        (apply #'min (mapcar #'window-body-width wins))
                      80)))
    (max 36 (floor (* win-width dsh-emash-markdown-table-max-width-fraction)))))

(defun dsh-emash-markdown--allocate-col-widths (natural-widths target-width)
  "Shrink NATURAL-WIDTHS proportionally if total table width exceeds TARGET-WIDTH."
  (let* ((ncols (length natural-widths))
         (overhead (+ (* 3 ncols) 1))
         (total (+ overhead (apply #'+ natural-widths))))
    (if (<= total target-width)
        natural-widths
      (let* ((budget (max ncols (- target-width overhead)))
             (min-widths (mapcar (lambda (w) (min w 4)) natural-widths))
             (min-sum (apply #'+ min-widths)))
        (if (<= budget min-sum)
            (let ((each (max 1 (/ budget ncols))))
              (make-list ncols each))
          (let* ((spare (- budget min-sum))
                 (excess (cl-mapcar #'- natural-widths min-widths))
                 (excess-sum (max 1 (apply #'+ excess)))
                 (widths (cl-mapcar
                          (lambda (mw ex)
                            (+ mw (floor (* spare (/ (float ex) excess-sum)))))
                          min-widths excess))
                 (rem (- budget (apply #'+ widths)))
                 (idx 0))
            (while (and (> rem 0) (< idx ncols))
              (when (< (nth idx widths) (nth idx natural-widths))
                (setf (nth idx widths) (1+ (nth idx widths)))
                (setq rem (1- rem)))
              (setq idx (1+ idx)))
            widths))))))

(defun dsh-emash-markdown--wrap-single-line (str max-width)
  "Wrap single-line propertized STR to display width MAX-WIDTH, keeping faces."
  (if (or (<= (string-width str) max-width) (<= max-width 0))
      (list str)
    (let ((len (length str))
          (start 0)
          (lines nil))
      (while (< start len)
        (let ((i start)
              (w 0)
              (last-space nil))
          (while (and (< i len)
                      (let ((cw (max 1 (char-width (aref str i)))))
                        (<= (+ w cw) max-width)))
            (let ((ch (aref str i)))
              (when (eq ch ?\s)
                (setq last-space i))
              (setq w (+ w (max 1 (char-width ch)))
                    i (1+ i))))
          (cond
           ((= i len)
            (push (substring str start len) lines)
            (setq start len))
           ((and last-space (> last-space start))
            (push (substring str start last-space) lines)
            (setq start (1+ last-space))
            (while (and (< start len) (eq (aref str start) ?\s))
              (setq start (1+ start))))
           (t
            (let ((cut (if (= i start) (1+ start) i)))
              (push (substring str start cut) lines)
              (setq start cut))))))
      (nreverse lines))))

(defun dsh-emash-markdown--wrap-cell (cell width)
  "Split propertized CELL on hard newlines and wrap each segment to WIDTH."
  (let ((out nil))
    (dolist (seg (split-string cell "\n"))
      (setq out (nconc out (dsh-emash-markdown--wrap-single-line seg width))))
    (or out (list ""))))

(defun dsh-emash-markdown--pad-cell (str width align)
  "Pad propertized STR to display WIDTH according to ALIGN."
  (let* ((cur (string-width str))
         (pad (max 0 (- width cur))))
    (pcase align
      ('right  (concat (make-string pad ?\s) str))
      ('center (let ((left (/ pad 2)))
                 (concat (make-string left ?\s)
                         str
                         (make-string (- pad left) ?\s))))
      (_       (concat str (make-string pad ?\s))))))

(defun dsh-emash-markdown--render-table-rows (raw-rows &optional window)
  "Render GFM table RAW-ROWS (list of raw lines) to a propertized string."
  (let* ((parsed (mapcar #'dsh-emash-markdown--split-table-cells raw-rows))
         (sep-cells (nth 1 parsed))
         (alignments (dsh-emash-markdown--parse-alignments sep-cells))
         (ncols (apply #'max 1 (mapcar #'length parsed)))
         (header-raw (car parsed))
         (body-raw (nthcdr 2 parsed))
         (pad-row (lambda (cells)
                    (let ((diff (- ncols (length cells))))
                      (if (> diff 0)
                          (append cells (make-list diff ""))
                        (cl-subseq cells 0 ncols)))))
         (aligns (let ((diff (- ncols (length alignments))))
                   (if (> diff 0)
                       (append alignments (make-list diff 'left))
                     (cl-subseq alignments 0 ncols))))
         (header-cells (mapcar #'dsh-emash-markdown--format-cell
                               (funcall pad-row header-raw)))
         (body-rows (mapcar (lambda (r)
                              (mapcar #'dsh-emash-markdown--format-cell
                                      (funcall pad-row r)))
                            body-raw))
         (all-data-rows (cons header-cells body-rows))
         (natural-widths
          (let ((widths (make-list ncols 1)))
            (dolist (row all-data-rows)
              (let ((c 0))
                (dolist (cell row)
                  (dolist (seg (split-string cell "\n"))
                    (setf (nth c widths)
                          (max (nth c widths) (string-width seg))))
                  (setq c (1+ c)))))
            widths))
         (target-width (dsh-emash-markdown--table-target-width window))
         (col-widths (dsh-emash-markdown--allocate-col-widths
                      natural-widths target-width))
         (unicode dsh-emash-markdown-table-use-unicode-borders)
         (pipe (propertize (if unicode "│" "|")
                           'face 'dsh-emash-markdown-table-border-face))
         (sep-line
          (propertize
           (concat (if unicode "├" "|")
                   (mapconcat (lambda (w)
                                (make-string (+ w 2) (if unicode ?─ ?-)))
                              col-widths
                              (if unicode "┼" "|"))
                   (if unicode "┤" "|"))
           'face 'dsh-emash-markdown-table-border-face))
         (render-row
          (lambda (cells row-face)
            (let* ((wrapped (cl-mapcar #'dsh-emash-markdown--wrap-cell
                                       cells col-widths))
                   (height (apply #'max 1 (mapcar #'length wrapped)))
                   (phys-lines nil))
              (dotimes (li height)
                (let ((pieces (list pipe)))
                  (dotimes (ci ncols)
                    (let* ((raw-line (or (nth li (nth ci wrapped)) ""))
                           (padded (concat " "
                                           (dsh-emash-markdown--pad-cell
                                            raw-line (nth ci col-widths)
                                            (nth ci aligns))
                                           " ")))
                      (when row-face
                        (add-face-text-property 0 (length padded)
                                                row-face t padded))
                      (push padded pieces)
                      (push pipe pieces)))
                  (push (apply #'concat (nreverse pieces)) phys-lines)))
              (string-join (nreverse phys-lines) "\n"))))
         (out-lines nil)
         (row-idx 0))
    (push (funcall render-row header-cells 'dsh-emash-markdown-table-header-face)
          out-lines)
    (push sep-line out-lines)
    (dolist (row body-rows)
      (let ((rface (when (= (mod row-idx 2) 1)
                     'dsh-emash-markdown-table-zebra-face)))
        (push (funcall render-row row rface) out-lines)
        (setq row-idx (1+ row-idx))))
    (string-join (nreverse out-lines) "\n")))

(defun dsh-emash-markdown--collect-table-at-point (end-marker)
  "If a valid GFM table begins at point before END-MARKER, return (END . LINES)."
  (save-excursion
    (let* ((bol1 (line-beginning-position))
           (eol1 (min (line-end-position) end-marker))
           (line1 (buffer-substring-no-properties bol1 eol1)))
      (when (dsh-emash-markdown--table-line-p line1)
        (goto-char eol1)
        (when (and (< (point) end-marker) (eq (char-after) ?\n))
          (forward-char 1)
          (let* ((bol2 (line-beginning-position))
                 (eol2 (min (line-end-position) end-marker))
                 (line2 (buffer-substring-no-properties bol2 eol2)))
            (when (and (dsh-emash-markdown--table-line-p line2)
                       (dsh-emash-markdown--separator-row-p
                        (dsh-emash-markdown--split-table-cells line2)))
              (let ((lines (list line2 line1))
                    (table-end eol2)
                    (keep t))
                (goto-char eol2)
                (while (and keep (< (point) end-marker) (eq (char-after) ?\n))
                  (forward-char 1)
                  (let* ((b (line-beginning-position))
                         (e (min (line-end-position) end-marker))
                         (ln (buffer-substring-no-properties b e)))
                    (if (dsh-emash-markdown--table-line-p ln)
                        (progn
                          (push ln lines)
                          (setq table-end e)
                          (goto-char e))
                      (setq keep nil))))
                (cons table-end (nreverse lines))))))))))

(defun dsh-emash-markdown-render-region (start end &optional window)
  "Render Markdown in region START..END in place, terminal-safely.
WINDOW, when given, determines target column width for wrapped tables."
  (let ((inhibit-read-only t)
        (buffer-undo-list t)
        (end-marker (copy-marker end t)))
    (unwind-protect
        (save-excursion
          (goto-char start)
          (let ((in-code nil)
                (list-stack nil))
            (while (< (point) end-marker)
              (let ((bol (line-beginning-position))
                    (eol (line-end-position)))
                (cond
                 ((looking-at "^[ \t]*```\\([^ \t\n]*\\)[ \t]*$")
                  (setq list-stack nil)
                  (let ((lang (match-string 1)))
                    (if (not in-code)
                        (progn
                          (setq in-code t)
                          (delete-region bol eol)
                          (insert (propertize
                                   (if (string-empty-p lang)
                                       "─── code ───"
                                     (format "─── %s ───" lang))
                                   'face 'dsh-emash-markdown-code-lang-face)))
                      (setq in-code nil)
                      (delete-region bol eol)
                      (insert (propertize "────────────"
                                          'face 'dsh-emash-divider-face)))))
                 (in-code
                  (add-face-text-property bol eol 'dsh-emash-markdown-code-face))
                 ((when-let* ((tbl (dsh-emash-markdown--collect-table-at-point
                                    end-marker)))
                    (setq list-stack nil)
                    (let ((rendered (dsh-emash-markdown--render-table-rows
                                     (cdr tbl) window)))
                      (delete-region bol (car tbl))
                      (insert rendered)
                      t)))
                 ((looking-at "^\\(#\\{1,6\\}\\)[ \t]+\\(.*\\)$")
                  (setq list-stack nil)
                  (let* ((level (length (match-string 1)))
                         (text (match-string 2))
                         (hface (dsh-emash-markdown--heading-face level)))
                    (delete-region bol eol)
                    (insert text)
                    (dsh-emash-markdown--fontify-inline bol (line-end-position))
                    (add-face-text-property bol (line-end-position) hface t)))
                 ((looking-at "^[ \t]*\\(?:---+\\|\\*\\*\\*+\\)[ \t]*$")
                  (setq list-stack nil)
                  (delete-region bol eol)
                  (insert (propertize "────────────────────────────"
                                      'face 'dsh-emash-divider-face)))
                 ((looking-at "^>[ \t]?\\(.*\\)$")
                  (setq list-stack nil)
                  (let* ((text (match-string 1))
                         (bar (propertize "│ "
                                          'face 'dsh-emash-markdown-quote-bar-face
                                          'font-lock-face 'dsh-emash-markdown-quote-bar-face)))
                    (delete-region bol eol)
                    (insert bar text)
                    (dsh-emash-markdown--fontify-inline (+ bol 2) (line-end-position))
                    (add-face-text-property (+ bol 2) (line-end-position)
                                            'dsh-emash-markdown-quote-face t)
                    (put-text-property bol (line-end-position) 'wrap-prefix bar)))
                 ((looking-at "^\\([ \t]*\\)\\([0-9]+[.)]\\|[-*+]\\)\\([ \t]+\\)\\(.*\\)$")
                  (let* ((raw-indent (match-string 1))
                         (marker (match-string 2))
                         (gap (match-string 3))
                         (indent-w (string-width raw-indent))
                         (lvl-pair (dsh-emash-markdown--list-level
                                    indent-w list-stack))
                         (level (car lvl-pair))
                         (_ (setq list-stack (cdr lvl-pair)))
                         (mface (dsh-emash-markdown--list-face level))
                         (unordered-p (string-match-p "\\`[-*+]\\'" marker))
                         (m-beg (+ bol (length raw-indent)))
                         (m-end (+ m-beg (length marker)))
                         (content-beg (+ m-end (length gap)))
                         (wrap-w (+ indent-w
                                    (if unordered-p 1 (string-width marker))
                                    (string-width gap))))
                    (put-text-property m-beg m-end 'face mface)
                    (when unordered-p
                      (put-text-property m-beg m-end 'display
                                         (dsh-emash-markdown--list-bullet level)))
                    (dsh-emash-markdown--fontify-inline content-beg (line-end-position))
                    (put-text-property bol (line-end-position)
                                       'wrap-prefix (make-string wrap-w ?\s))))
                 ((looking-at "^[ \t]*$")
                  nil)
                 (t
                  (setq list-stack nil)
                  (dsh-emash-markdown--fontify-inline bol eol))))
              (forward-line 1)))
          (let ((pos start))
            (while (< pos end-marker)
              (let ((next (or (next-single-property-change pos 'face nil end-marker)
                              end-marker))
                    (val (get-text-property pos 'face)))
                (when val
                  (put-text-property pos next 'font-lock-face val))
                (setq pos next))))
          (add-text-properties start end-marker
                               '(read-only t front-sticky (read-only)
                                 rear-nonsticky (read-only dsh-emash-link-url
                                                 keymap mouse-face wrap-prefix
                                                 display))))
      (set-marker end-marker nil))))

(provide 'dsh-emash-markdown)
;;; dsh-emash-markdown.el ends here
