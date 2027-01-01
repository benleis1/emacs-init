;;; typst-config.el --- Typst editing support -*- lexical-binding: t -*-

;; Author: Benjamin Leis

;;; Commentary:

;; Grammar install, markup hiding and overlays, footnote window, wrapping commands, links,
;; context menu, live preview helpers and refill fixes.  The `use-package' declarations that
;; hook these up stay in init.el.

;;; Code:

(eval-when-compile (require 'cl-lib))

(defvar treesit-language-source-alist)
(defvar treesit-font-lock-settings)
(defvar typst-preview-browser)
(defvar typst-preview--local-master)
(defvar typst-preview--active-masters)
(declare-function font-info "font")
(declare-function treesit-buffer-root-node "treesit")
(declare-function treesit-node-children "treesit")
(declare-function treesit-node-at "treesit")
(declare-function treesit-node-text "treesit")
(declare-function treesit-parent-until "treesit")
(declare-function treesit-font-lock-rules "treesit")
(declare-function treesit-font-lock-recompute-features "treesit")
(declare-function typst-preview-mode "typst-preview")
(declare-function typst-preview-connected-p "typst-preview")
(declare-function typst-preview--connect-browser "typst-preview")
(declare-function typst-preview--master-static-host "typst-preview")
(declare-function typst-preview--master-process "typst-preview")
(declare-function typst-preview--send-buffer-on-type "typst-preview")
(declare-function typst-ts-editing-heading--at-point-p "typst-ts-editing")
(declare-function typst-ts-editing-item--at-point-p "typst-ts-editing")
(declare-function typst-ts-editing-grid--at-point-p "typst-ts-editing")
(declare-function typst-ts-editing-grid-cell--at-point-p "typst-ts-editing")

;; Run once interactively via M-x treesit-install-language-grammar RET typst RET
;; or automate if missing.  Note: My research shows uben0 is the maintainer but there
;; is a fork also.
(with-eval-after-load 'treesit
  (when (and (treesit-available-p)
	     (not (treesit-language-available-p 'typst)))
    (add-to-list 'treesit-language-source-alist
		 '(typst "https://github.com/uben0/tree-sitter-typst"))
    (treesit-install-language-grammar 'typst)))

;; typst-ts-mode's own imenu is flat and keeps the markup.
(add-hook 'typst-ts-mode-hook
          (lambda ()
            (setq-local imenu-create-index-function 'ilist-plus-typst-ts-index)))

;; Hide heading "=" markers except on the current line.
(defvar-local my-typst-reveal-overlay nil)
(defvar-local my-typst-hide-markup t
  "Non-nil means hide markup and show overlays away from point.")
(defvar-local my-typst-inline-images t
  "Non-nil means show images inline away from point.")
(defvar-local my-typst-keep-tables nil
  "Non-nil means tables stay drawn even with point on them.")
(defvar-local my-typst-footnote-window t
  "Non-nil means list the visible footnotes in a window below.")

(defun my-typst-hide-marker (node &rest _)
  "Make the heading marker NODE and its trailing space invisible."
  (put-text-property (treesit-node-start node)
                     (save-excursion
                       (goto-char (treesit-node-end node))
                       (skip-chars-forward " \t")
                       (point))
                     'invisible 'my-typst-marker))

;; Unlike the heading marker, keep the whitespace after a delimiter.
(defun my-typst-hide-delimiter (node &rest _)
  "Make the bold or italic delimiter NODE invisible."
  (put-text-property (treesit-node-start node) (treesit-node-end node)
                     'invisible 'my-typst-marker))

;; Overlays for heading numbers and list markers.
(defvar-local my-typst-overlays nil)
(defvar-local my-typst-overlay-tick nil)
(defvar-local my-typst-rebuild-timer nil)

(defun my-typst-add-overlay (beg end property value &optional toggle)
  "Overlay BEG to END, showing VALUE as PROPERTY away from point.
TOGGLE is the variable enabling it, default `my-typst-hide-markup'."
  (let ((overlay (make-overlay beg end)))
    (overlay-put overlay 'my-typst-toggle (or toggle 'my-typst-hide-markup))
    (overlay-put overlay 'my-typst-property property)
    (overlay-put overlay 'my-typst-value value)
    (push overlay my-typst-overlays)
    overlay))

;; Heading numbers, following "#set heading(numbering: ...)".

(defun my-typst-roman (n)
  "Return N as a lowercase roman numeral."
  (let ((out ""))
    (pcase-dolist (`(,value . ,digits)
                   '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd")
                     (100 . "c") (90 . "xc") (50 . "l") (40 . "xl")
                     (10 . "x") (9 . "ix") (5 . "v") (4 . "iv") (1 . "i")))
      (while (>= n value)
        (setq out (concat out digits)
              n (- n value))))
    out))

(defun my-typst-letters (n)
  "Return N as letters: a, b, ..., z, aa, ab."
  (if (<= n 0)
      ""
    (concat (my-typst-letters (/ (1- n) 26))
            (string (+ ?a (% (1- n) 26))))))

(defun my-typst-format-count (style n)
  "Format the number N in counting STYLE, a character."
  (pcase style
    (?1 (number-to-string n))
    (?a (my-typst-letters n))
    (?A (upcase (my-typst-letters n)))
    (?i (my-typst-roman n))
    (?I (upcase (my-typst-roman n)))))

(defun my-typst-format-number (pattern numbers)
  "Apply the Typst numbering PATTERN to the list NUMBERS."
  (let ((start 0) (i 0) (out "") pieces suffix)
    (while (string-match "[1aAiI]" pattern start)
      (push (cons (substring pattern start (match-beginning 0))
                  (aref pattern (match-beginning 0)))
            pieces)
      (setq start (match-end 0)))
    (setq suffix (substring pattern start)
          pieces (nreverse pieces))
    (when pieces
      (dolist (n numbers)
        (let* ((piece (nth i pieces))
               (last (car (last pieces)))
               (prefix (cond (piece (car piece))
                             ((string-empty-p (car last)) suffix)
                             (t (car last)))))
          (setq out (concat out prefix
                            (my-typst-format-count (cdr (or piece last)) n))
                i (1+ i))))
      (concat out suffix))))

(defun my-typst-directives (regexp)
  "Return (POSITION . VALUE) for each match of REGEXP outside raw text.
VALUE is the text of the first group."
  (let (found)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward regexp nil t)
        (let ((pos (match-beginning 0))
              (value (match-string-no-properties 1)))
          (unless (save-match-data
                    (treesit-parent-until
                     (treesit-node-at pos 'typst)
                     (lambda (node)
                       (string-match-p "raw\\|comment" (treesit-node-type node)))
                     t))
            (push (cons pos value) found)))))
    (nreverse found)))

(defun my-typst-numbering-directives ()
  "Return (POSITION . PATTERN) for each heading numbering directive."
  (mapcar (pcase-lambda (`(,pos . ,value))
            (cons pos (and (string-prefix-p "\"" value)
                           (substring value 1 -1))))
          (my-typst-directives
           "#set[ \t]+heading([^()]*?numbering:[ \t\n]*\\(\"[^\"]*\"\\|none\\)")))

(defun my-typst-number-headings ()
  "Add the heading number overlays."
  (save-excursion
    (let ((directives (my-typst-numbering-directives))
          pattern counts)
      (pcase-dolist (`(,_ . ,node)
                     (treesit-query-capture
                      'typst '((heading ["=" "==" "===" "====" "=====" "======"]
                                        @marker))))
        (let ((level (length (treesit-node-text node t))))
          (while (and directives
                      (< (caar directives) (treesit-node-start node)))
            (setq pattern (cdr (pop directives))))
          ;; As in Typst, only numbered headings advance the counter.
          (when pattern
            (setq counts (append (seq-take counts level)
                                 (make-list (max 0 (- level (length counts))) 0)))
            (cl-incf (nth (1- level) counts))
            (when-let* ((number (my-typst-format-number pattern counts)))
              (goto-char (treesit-node-end node))
              (skip-chars-forward " \t")
              ;; No face: the string takes the heading text's face, and
              ;; adding it again would compound the relative height.
              (my-typst-add-overlay (point) (point)
                                    'before-string (concat number " ")))))))))

(defun my-typst-mark-lists ()
  "Add overlays showing bullets and list numbers."
  (let ((numbers (make-hash-table)))
    (pcase-dolist (`(,_ . ,item)
                   (treesit-query-capture 'typst '((item) @item)))
      (let* ((marker (treesit-node-child item 0))
             (text (treesit-node-text marker t))
             (prev (treesit-node-prev-sibling item t))
             shown)
        ;; Blank lines and comments don't end a list.
        (while (member (treesit-node-type prev) '("parbreak" "comment"))
          (setq prev (treesit-node-prev-sibling prev t)))
        (if (equal text "-")
            (setq shown "•")
          (let ((n (if (equal text "+")
                       (1+ (gethash (and prev (treesit-node-start prev))
                                    numbers 0))
                     (string-to-number text))))
            (puthash (treesit-node-start item) n numbers)
            (setq shown (format "%d." n))))
        (my-typst-add-overlay (treesit-node-start marker)
                              (treesit-node-end marker)
                              'display shown)))))

(defun my-typst-show-images ()
  "Add overlays showing the files of image calls inline."
  (pcase-dolist (`(,_ . ,node)
                 (treesit-query-capture
                  'typst '((call item: (ident) @name
                                 (:equal @name "image"))
                           @call)))
    (when-let* (((equal (treesit-node-type node) "call"))
                (group (treesit-node-child node 0 t))
                (group (treesit-node-next-sibling group t))
                (string (treesit-node-child group 0 t))
                ((equal (treesit-node-type string) "string"))
                (file (expand-file-name
                       (string-trim (treesit-node-text string t) "\"" "\"")))
                ((file-readable-p file))
                ((image-supported-file-p file)))
      ;; Cover the leading "#" too when the call stands alone.
      (let* ((parent (treesit-node-parent node))
             (whole (if (equal (treesit-node-type parent) "code") parent node)))
        (my-typst-add-overlay
         (treesit-node-start whole) (treesit-node-end whole) 'display
         (create-image file nil nil
                       :max-width (window-body-width nil t)
                       :max-height (/ (window-body-height nil t) 2))
         'my-typst-inline-images)))))

(defun my-typst-call-name (node)
  "Return the function name of the call NODE, or nil."
  (when (equal (treesit-node-type node) "call")
    (let ((name (treesit-node-child node 0 t)))
      ;; With arguments before a [body] the name is itself a call.
      (if (equal (treesit-node-type name) "call")
          (my-typst-call-name name)
        (treesit-node-text name t)))))

(defun my-typst-hide-code-fences ()
  "Add overlays hiding code fences and their #sourcecode wrapper."
  (pcase-dolist (`(,_ . ,raw)
                 (treesit-query-capture 'typst '((raw_blck) @raw)))
    (let* ((content (treesit-node-parent raw))
           (call (and (equal (treesit-node-type content) "content")
                      (treesit-node-parent content)))
           (wrapped (equal (my-typst-call-name call) "sourcecode"))
           (parent (and wrapped (treesit-node-parent call)))
           (section (cond ((not wrapped) raw)
                          ((equal (treesit-node-type parent) "code") parent)
                          (t call)))
           (lang (treesit-node-child raw 1))
           ;; On one line the first word reads as code, so keep it.
           (open (if (and (equal (treesit-node-type lang) "ident")
                          (string-search "\n" (treesit-node-text raw t)))
                     lang
                   (treesit-node-child raw 0)))
           (close (treesit-node-child raw -1))
           (spans (list (cons (treesit-node-start raw)
                              (treesit-node-end open)))))
      (when (equal (treesit-node-type close) "```")
        (push (cons (treesit-node-start close) (treesit-node-end close))
              spans))
      (when wrapped
        (push (cons (treesit-node-start section)
                    (1+ (treesit-node-start content)))
              spans)
        (when (eq (char-before (treesit-node-end content)) ?\])
          (push (cons (1- (treesit-node-end content))
                      (treesit-node-end content))
                spans)))
      (pcase-dolist (`(,beg . ,end) spans)
        (overlay-put (my-typst-add-overlay beg end 'invisible t)
                     'my-typst-region
                     (cons (treesit-node-start section)
                           (treesit-node-end section)))))))

;; Draw #table calls as striped pipe tables, like markdown-mode.
(defun my-typst-cell-text (node)
  "Return the one-line text shown for the table cell NODE."
  (let ((text (treesit-node-text node t)))
    (when (member (treesit-node-type node) '("content" "string"))
      (setq text (substring text 1 -1)))
    (string-trim (replace-regexp-in-string "[ \t]*\n[ \t]*" " " text))))

(defun my-typst-call-args (node)
  "Return the argument nodes of the call NODE, including trailing [bodies]."
  (let ((name (treesit-node-child node 0 t))
        (args (treesit-node-child node 1 t)))
    ;; Each extra [body] wraps the call in another call.
    (append (and (equal (treesit-node-type name) "call")
                 (my-typst-call-args name))
            (if (equal (treesit-node-type args) "group")
                (treesit-node-children args t)
              (list args)))))

(defun my-typst-table-cells (group)
  "Return (COLUMNS HEADER-CELLS . CELLS) for the argument GROUP.
Return nil when the table cannot be drawn faithfully."
  (let ((columns 1) header cells)
    (catch 'unsupported
      (named-let walk ((nodes (treesit-node-children group t)) (in-header nil))
        (dolist (node nodes)
          (let ((text (treesit-node-text node t))
                (name (my-typst-call-name node))
                (span 1))
            (cond
             ((equal (treesit-node-type node) "comment"))
             ((string-prefix-p ".." text)
              (throw 'unsupported nil))
             ((equal (treesit-node-type node) "tagged")
              (when (string-match "\\`columns:[ \t\n]*" text)
                (let ((value (treesit-node-child node -1)))
                  (setq columns
                        (pcase (treesit-node-type value)
                          ("number" (string-to-number
                                     (treesit-node-text value t)))
                          ("group" (length
                                    (seq-remove
                                     (lambda (n)
                                       (equal (treesit-node-type n) "comment"))
                                     (treesit-node-children value t))))
                          (_ (throw 'unsupported nil)))))))
             ((member name '("table.hline" "table.vline")))
             ((member name '("table.header" "table.footer"))
              (walk (my-typst-call-args node) (equal name "table.header")))
             (t
              (when (equal name "table.cell")
                (let (body)
                  (dolist (arg (my-typst-call-args node))
                    (pcase (treesit-node-type arg)
                      ("comment")
                      ("tagged"
                       (let ((tag (treesit-node-text arg t)))
                         (cond ((string-match-p "\\`rowspan[ \t\n]*:" tag)
                                (throw 'unsupported nil))
                               ((string-match
                                 "\\`colspan:[ \t\n]*\\([0-9]+\\)" tag)
                                (setq span (string-to-number
                                            (match-string 1 tag)))))))
                      (_ (setq body arg))))
                  (setq node body)))
              (dotimes (i span)
                (let ((cell (if (and node (= i 0)) (my-typst-cell-text node) "")))
                  (if in-header (push cell header) (push cell cells)))))))))
      (when (and (> columns 0) (or header cells))
        (cons columns (cons (nreverse header) (nreverse cells)))))))

(defun my-typst-format-table (columns header cells)
  "Return HEADER and CELLS as a striped pipe table of COLUMNS columns."
  (let* ((head (seq-partition header columns))
         (rows (append head (seq-partition cells columns)))
         (widths (cl-loop for i below columns
                          collect (cl-loop for row in rows
                                           maximize (string-width
                                                     (or (nth i row) "")))))
         (lines (cl-loop
                 for row in rows
                 collect (concat
                          "|"
                          (cl-loop for width in widths
                                   for i from 0
                                   for cell = (or (nth i row) "")
                                   concat (format " %s%s |" cell
                                                  (make-string
                                                   (- width (string-width cell))
                                                   ?\s)))))))
    (when head
      (push (concat "|" (mapconcat (lambda (width)
                                     (make-string (+ width 2) ?-))
                                   widths "+")
                    "|")
            (nthcdr (length head) lines)))
    (cl-loop for line in lines
             for n from 1
             collect (propertize line 'face
                                 (if (cl-evenp n)
                                     '(stripe-highlight markdown-table-face)
                                   'markdown-table-face))
             into result
             finally return (string-join result "\n"))))

(defun my-typst-tablem-cells (content)
  "Return (COLUMNS HEADER-CELLS . CELLS) for the tablem body CONTENT.
Return nil unless every line of the body is a pipe table row."
  (let (header rows)
    (catch 'unsupported
      (dolist (line (split-string
                     (substring (treesit-node-text content t) 1 -1)
                     "\n" t "[ \t\r]+"))
        (unless (string-match "\\`|\\(.*\\)|\\'" line)
          (throw 'unsupported nil))
        (if (string-match-p "\\`[-|: \t]*-[-|: \t]*\\'" line)
            (setq header (append header (nreverse rows))
                  rows nil)
          (let ((body (match-string 1 line))
                (start 0)
                (cell "")
                cells)
            ;; Pipes that are escaped, in math or in raw text do not split.
            (while (string-match
                    "\\$[^$]*\\$\\|`[^`]*`\\|\\\\.\\||\\|[^$`\\\\|]+\\|."
                    body start)
              (let ((token (match-string 0 body)))
                (setq start (match-end 0))
                (if (equal token "|")
                    (progn (push (string-trim cell) cells)
                           (setq cell ""))
                  (setq cell (concat cell token)))))
            (push (string-trim cell) cells)
            (push (nreverse cells) rows))))
      (setq rows (nreverse rows))
      (when (or header rows)
        (let ((columns (apply #'max (mapcar #'length (append header rows)))))
          (cl-flet ((pad (row)
                      (append row (make-list (- columns (length row)) ""))))
            (cons columns (cons (mapcan #'pad header)
                                (mapcan #'pad rows)))))))))

(defun my-typst-add-table-overlay (node table)
  "Overlay the call NODE with the drawing of TABLE."
  (let* ((parent (treesit-node-parent node))
         (whole (if (equal (treesit-node-type parent) "code") parent node))
         (beg (treesit-node-start whole))
         (end (treesit-node-end whole))
         (text (my-typst-format-table
                (car table) (cadr table) (cddr table))))
    ;; A table nested in another call starts on its own line.
    (unless (save-excursion (goto-char beg)
                            (skip-chars-backward " \t")
                            (bolp))
      (setq text (concat "\n" text)))
    (overlay-put (my-typst-add-overlay beg end 'display text)
                 'my-typst-table t)))

(defun my-typst-show-tables ()
  "Add overlays drawing table and tablem calls as pipe tables."
  (require 'stripe-buffer)
  (pcase-dolist (`(,_ . ,node)
                 (treesit-query-capture
                  'typst '((call item: (ident) @name
                                 (:match "\\`table\\(?:m\\)?\\'" @name))
                           @call)))
    (when (equal (treesit-node-type node) "call")
      (if (equal (treesit-node-text (treesit-node-child node 0 t) t) "table")
          (when-let* ((table (my-typst-table-cells
                              (treesit-node-child node -1 t))))
            (my-typst-add-table-overlay node table))
        ;; In tablem(...)[body] the captured call is only the name part.
        (let ((parent (treesit-node-parent node)))
          (when (equal (treesit-node-type parent) "call")
            (setq node parent)))
        (when-let* ((content (treesit-node-child node -1 t))
                    ((equal (treesit-node-type content) "content"))
                    (table (my-typst-tablem-cells content)))
          (my-typst-add-table-overlay node table))))))

;; Footnotes, listed in a small window below the one showing their marks.
(defvar-local my-typst-notes nil
  "Footnotes of the buffer, as a list of (POSITION . TEXT).")
(defvar-local my-typst-footer-buffer nil
  "Non-nil in a buffer listing footnotes.")
(defvar my-typst-footer-timer nil)

(defun my-typst-superscript (n)
  "Return the number N in superscript digits."
  (mapconcat (lambda (c) (string (aref "⁰¹²³⁴⁵⁶⁷⁸⁹" (- c ?0))))
             (number-to-string n) ""))

(defun my-typst-calls (name)
  "Return (CALL . WHOLE) nodes for each call of the function NAME.
CALL includes any [body], WHOLE also the leading \"#\"."
  (cl-loop for (_ . node) in (treesit-query-capture
                              'typst `((call item: (ident) @name
                                             (:equal @name ,name))
                                       @call))
           when (equal (treesit-node-type node) "call")
           collect (let* ((parent (treesit-node-parent node))
                          (call (if (equal (treesit-node-type parent) "call")
                                    parent
                                  node))
                          (code (treesit-node-parent call)))
                     (cons call (if (equal (treesit-node-type code) "code")
                                    code
                                  call)))))

(defun my-typst-visible-notes (window footer)
  "Return the text of each footnote visible in WINDOW.
Count the lines covered by FOOTER as visible, so it does not flicker."
  (with-current-buffer (window-buffer window)
    (when (and my-typst-hide-markup my-typst-footnote-window my-typst-notes)
      (let ((start (window-start window))
            (end (save-excursion
                   (goto-char (window-end window t))
                   (when footer
                     (vertical-motion (window-total-height footer) window))
                   (point))))
        (cl-loop for (position . text) in my-typst-notes
                 when (and (<= start position) (< position end))
                 collect text)))))

(defun my-typst-make-footer (window)
  "Split a footnote window off the bottom of WINDOW, if there is room."
  (when-let* ((footer (let ((window-min-height 1)
                            (window-combination-resize nil))
                        (ignore-errors (split-window window -2 'below)))))
    (let ((buffer (generate-new-buffer " *typst-footnotes*")))
      (with-current-buffer buffer
        (setq my-typst-footer-buffer t
              mode-line-format nil
              cursor-type nil)
        (visual-line-mode))
      (set-window-buffer footer buffer))
    (set-window-dedicated-p footer t)
    (set-window-parameter footer 'no-other-window t)
    (set-window-parameter footer 'my-typst-source window)
    (set-window-parameter window 'my-typst-footer footer)
    footer))

(defun my-typst-delete-footer (footer)
  "Delete the window FOOTER and its buffer."
  (let ((buffer (window-buffer footer)))
    (if (eq (window-deletable-p footer) t)
        (delete-window footer)
      ;; The last window of a frame: hand it back rather than lose the frame.
      (set-window-dedicated-p footer nil)
      (set-window-parameter footer 'no-other-window nil)
      (set-window-parameter footer 'my-typst-source nil))
    (kill-buffer buffer)))

(defun my-typst-update-footer (window)
  "Create, fill or delete the footnote window below WINDOW."
  (let* ((footer (window-parameter window 'my-typst-footer))
         (footer (and (window-live-p footer)
                      (eq (window-parameter footer 'my-typst-source) window)
                      footer))
         (notes (my-typst-visible-notes window footer)))
    (cond
     ((not notes)
      (when footer (my-typst-delete-footer footer)))
     ((setq footer (or footer (my-typst-make-footer window)))
      (let ((remaps (buffer-local-value 'face-remapping-alist
                                        (window-buffer window)))
            (text (concat (propertize "────────" 'face 'shadow) "\n"
                          (string-join notes "\n"))))
        (with-current-buffer (window-buffer footer)
          (setq-local face-remapping-alist remaps)
          (unless (equal-including-properties text (buffer-string))
            (erase-buffer)
            (insert text)
            (goto-char (point-min)))))
      (let ((window-min-height 1))
        (fit-window-to-buffer footer (/ (window-total-height window) 2) 1))))))

(defun my-typst-update-footers ()
  "Bring the footnote windows of all frames up to date."
  (setq my-typst-footer-timer nil)
  ;; First drop the footers whose window is gone or shows something else.
  (dolist (window (window-list-1 nil 'nomini t))
    (when (buffer-local-value 'my-typst-footer-buffer (window-buffer window))
      (let ((source (window-parameter window 'my-typst-source)))
        (unless (and (window-live-p source)
                     (buffer-local-value 'my-typst-notes (window-buffer source)))
          (my-typst-delete-footer window)))))
  ;; Commands like `delete-other-windows' leave the footer buffer behind.
  (dolist (buffer (buffer-list))
    (when (and (buffer-local-value 'my-typst-footer-buffer buffer)
               (not (get-buffer-window buffer t)))
      (kill-buffer buffer)))
  (dolist (window (window-list-1 nil 'nomini t))
    (when (and (window-live-p window)
               (buffer-local-value 'my-typst-notes (window-buffer window)))
      (my-typst-update-footer window))))

(defun my-typst-queue-footers (&rest _)
  "Update the footnote windows once redisplay is done."
  (unless my-typst-footer-timer
    (setq my-typst-footer-timer
          (run-with-timer 0 nil #'my-typst-update-footers))))

(add-hook 'window-buffer-change-functions #'my-typst-queue-footers)

(defun my-typst-show-footnotes ()
  "Number the footnotes and record them for the footnote windows."
  (let ((n 0))
    (setq my-typst-notes nil)
    (pcase-dolist (`(,call . ,whole) (my-typst-calls "footnote"))
      (when-let* ((body (car (last (my-typst-call-args call))))
                  ((member (treesit-node-type body) '("content" "string"))))
        (let ((mark (my-typst-superscript (cl-incf n))))
          (push (cons (treesit-node-start whole)
                      (concat mark " " (my-typst-cell-text body)))
                my-typst-notes)
          (my-typst-add-overlay (treesit-node-start whole)
                                (treesit-node-end whole)
                                'display mark))))
    (setq my-typst-notes (nreverse my-typst-notes))))

;; Paragraph indents, following "#set par(first-line-indent: ...)".
(defun my-typst-indent-space (value)
  "Return a space as wide as the first-line-indent VALUE, or nil."
  (when (string-match "\\([0-9.]+\\)\\(em\\|pt\\)" value)
    (let* ((number (string-to-number (match-string 1 value)))
           ;; Typst's default text size is 11pt.
           (em (if (equal (match-string 2 value) "pt") (/ number 11) number)))
      (when (> em 0)
        (propertize
         " " 'display
         `(space :width ,(if (display-graphic-p)
                             (list (round (* em (aref (font-info
                                                       (face-font 'variable-pitch))
                                                      2))))
                           (* 2 em))))))))

(defun my-typst-block-type (node)
  "Classify NODE as `inline', `break', `ignore' or `block'."
  (pcase (treesit-node-type node)
    ((or "text" "strong" "emph" "raw_span" "url" "math" "ref"
         "quote" "shorthand" "linebreak")
     'inline)
    ("parbreak" 'break)
    ((or "comment" "label") 'ignore)
    ("raw_blck" (if (string-search "\n" (treesit-node-text node t))
                    'block
                  'inline))
    ("code"
     (let ((child (treesit-node-child node 0 t)))
       (cond ((member (treesit-node-type child) '("set" "let" "import" "show"))
              'ignore)
             ((member (my-typst-call-name child)
                      '("link" "emph" "strong" "text" "footnote" "underline"
                        "strike" "sub" "super" "smallcaps" "highlight" "ref"
                        "cite" "lorem"))
              'inline)
             (t 'block))))
    (_ 'block)))

(defun my-typst-indent-paragraphs ()
  "Add overlays indenting the first line of each paragraph."
  (when-let* ((directives (my-typst-directives
                           (concat "#set[ \t]+par([^()]*?first-line-indent:[ \t\n]*"
                                   "\\(([^()]*)\\|[0-9.]+\\(?:em\\|pt\\)\\)"))))
    (let ((start t)
          previous value)
      (named-let walk ((parent (treesit-buffer-root-node 'typst)))
        (dolist (node (treesit-node-children parent t))
          (if (member (treesit-node-type node) '("section" "content"))
              (walk node)
            (pcase (my-typst-block-type node)
              ('break (setq start t))
              ('block (setq start t previous nil))
              ('inline
		(when start
                  (while (and directives
                              (< (caar directives) (treesit-node-start node)))
                    (setq value (cdr (pop directives))))
                  ;; Without "all: true" only consecutive paragraphs indent.
                  (when-let* (((and value
                                    (or previous
					(string-match-p "all:[ \t\n]*true" value))))
                              (space (my-typst-indent-space value)))
                    (my-typst-add-overlay (treesit-node-start node)
                                          (treesit-node-start node)
                                          'before-string space)))
		(setq start nil previous t)))))))))

(defun my-typst-rebuild-overlays ()
  "Recreate all heading, list and image overlays."
  (mapc #'delete-overlay my-typst-overlays)
  (setq my-typst-overlays nil)
  (save-restriction
    (widen)
    (my-typst-number-headings)
    (my-typst-mark-lists)
    (my-typst-show-images)
    (my-typst-show-tables)
    (my-typst-show-footnotes)
    (my-typst-hide-code-fences)
    (my-typst-indent-paragraphs)))

(defun my-typst-stale-p ()
  "Return non-nil if overlays are wanted and the text changed since built."
  (and (or my-typst-hide-markup my-typst-inline-images)
       (not (eql my-typst-overlay-tick (buffer-chars-modified-tick)))))

(defun my-typst-refresh ()
  "Rebuild stale overlays now, then reveal the current line."
  (when (my-typst-stale-p)
    (setq my-typst-overlay-tick (buffer-chars-modified-tick))
    (my-typst-rebuild-overlays))
  (my-typst-apply-reveal))

(defun my-typst-refresh-when-idle (buffer)
  "Refresh the overlays of BUFFER, if it is still a Typst buffer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq my-typst-rebuild-timer nil)
      (when (derived-mode-p 'typst-ts-mode)
        (my-typst-refresh)))))

(defun my-typst-reveal-line ()
  "Show raw markup on the current line and overlays elsewhere.
Overlays made stale by editing are rebuilt once Emacs is idle."
  (when (and (my-typst-stale-p) (not my-typst-rebuild-timer))
    (setq my-typst-rebuild-timer
          (run-with-idle-timer 0.2 nil #'my-typst-refresh-when-idle
                               (current-buffer))))
  (my-typst-apply-reveal))

(defun my-typst-apply-reveal ()
  "Hide the overlays touching the current line and show the others."
  (let ((beg (line-beginning-position))
        (end (line-end-position)))
    (move-overlay my-typst-reveal-overlay beg (line-beginning-position 2))
    (dolist (overlay my-typst-overlays)
      (pcase-let ((`(,from . ,to)
                   (or (overlay-get overlay 'my-typst-region)
                       (cons (overlay-start overlay) (overlay-end overlay)))))
        (overlay-put overlay (overlay-get overlay 'my-typst-property)
                     (and (symbol-value (overlay-get overlay 'my-typst-toggle))
                          ;; Not touching the current line or a kept table.
                          (or (and my-typst-keep-tables
                                   (overlay-get overlay 'my-typst-table))
                              (< end from) (> beg to))
                          (overlay-get overlay 'my-typst-value))))))
  (my-typst-queue-footers))

(defun my-typst-toggle-markup-hiding ()
  "Toggle hiding of Typst markup and its overlays."
  (interactive)
  (setq my-typst-hide-markup (not my-typst-hide-markup))
  (if my-typst-hide-markup
      (add-to-invisibility-spec 'my-typst-marker)
    (remove-from-invisibility-spec 'my-typst-marker))
  (my-typst-refresh))

(defun my-typst-toggle-inline-images ()
  "Toggle inline display of Typst images."
  (interactive)
  (setq my-typst-inline-images (not my-typst-inline-images))
  (my-typst-refresh))

(defun my-typst-toggle-footnote-window ()
  "Toggle the window listing the visible Typst footnotes."
  (interactive)
  (setq my-typst-footnote-window (not my-typst-footnote-window))
  (my-typst-queue-footers))

;; Clickable links.
(defun my-typst-toggle-keep-tables ()
  "Toggle keeping tables drawn when point is on them."
  (interactive)
  (setq my-typst-keep-tables (not my-typst-keep-tables))
  (my-typst-refresh))

(defun my-typst-trim-bounds (beg end)
  "Return (BEG . END) without the surrounding whitespace."
  (save-excursion
    (goto-char beg)
    (skip-chars-forward " \t\n" end)
    (setq beg (point))
    (goto-char end)
    (skip-chars-backward " \t\n" beg)
    (when (= beg (point))
      (user-error "Nothing to wrap"))
    (cons beg (point))))

(defun my-typst-wrap-bounds ()
  "Return the trimmed (BEG . END) of the region or paragraph at point."
  (pcase-let ((`(,beg . ,end)
               (if (use-region-p)
                   (cons (region-beginning) (region-end))
                 (or (bounds-of-thing-at-point 'paragraph)
                     (user-error "No paragraph at point")))))
    (my-typst-trim-bounds beg end)))

(defun my-typst-wrap (open close &optional bounds)
  "Put BOUNDS, the region or paragraph between OPEN and CLOSE lines."
  (barf-if-buffer-read-only)
  (pcase-let ((`(,beg . ,end) (or bounds (my-typst-wrap-bounds))))
    (save-excursion
      (goto-char end)
      (insert "\n" close)
      (goto-char beg)
      (insert open "\n"))))

(defun my-typst-bracketed-p (node)
  "Return non-nil if NODE is a [content] block."
  ;; Section bodies are content nodes too, but have no brackets.
  (and (equal (treesit-node-type node) "content")
       (eq (char-after (treesit-node-start node)) ?\[)))

(defun my-typst-justify-blocks ()
  "Return (BEG . END) markers for each justify block."
  (let (blocks)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "#\\(\\[\\)\n[ \t]*#set par(justify: true)[ \t]*\n" nil t)
        (when-let* ((beg (match-beginning 0))
                    (node (treesit-node-parent
                           (treesit-node-at (match-beginning 1) 'typst)))
                    ((equal (treesit-node-type node) "content"))
                    ((eq (char-before (treesit-node-end node)) ?\])))
          (push (cons (copy-marker beg) (copy-marker (treesit-node-end node)))
                blocks))))
    blocks))

(defun my-typst-remove-justify-block (block)
  "Delete the opening and closing lines of justify BLOCK."
  (save-excursion
    (goto-char (cdr block))
    (delete-char -1)
    (beginning-of-line)
    (when (looking-at-p "[ \t]*$")
      (delete-region (1- (point)) (line-end-position)))
    (goto-char (car block))
    (delete-region (point) (line-beginning-position 3))))

(defun my-typst-justify ()
  "Justify the region or paragraph, replacing any justify blocks it touches."
  (interactive)
  (barf-if-buffer-read-only)
  (pcase-let* ((`(,beg . ,end) (my-typst-wrap-bounds))
               (blocks (seq-filter (lambda (block)
                                     (and (< beg (cdr block))
                                          (> end (car block))))
                                   (my-typst-justify-blocks))))
    ;; Cover the old blocks entirely so no text loses its justification.
    (setq beg (copy-marker (apply #'min beg (mapcar #'car blocks)))
          end (copy-marker (apply #'max end (mapcar #'cdr blocks))))
    (mapc #'my-typst-remove-justify-block blocks)
    (deactivate-mark)
    (my-typst-wrap "#[\n#set par(justify: true)" "]"
                   (my-typst-trim-bounds beg end))))

(defun my-typst-center ()
  "Center the region or paragraph at point."
  (interactive)
  (my-typst-wrap "#align(center)[" "]"))

(defun my-typst-justify-document ()
  "Justify the whole document."
  (interactive)
  (barf-if-buffer-read-only)
  (save-excursion
    (save-restriction
      (widen)
      (if (seq-some (pcase-lambda (`(,pos . ,_))
                      (not (treesit-parent-until
                            (treesit-node-at pos 'typst)
                            #'my-typst-bracketed-p t)))
                    (my-typst-directives "^#set par(\\(justify: true\\))"))
          (message "Document is already justified")
        (goto-char (point-min))
        (insert "#set par(justify: true)\n\n")))))

(defun my-typst-follow-link (event)
  "Open the link clicked by EVENT in a browser."
  (interactive "e")
  (let ((end (event-end event)))
    (with-current-buffer (window-buffer (posn-window end))
      (when-let* ((url (get-text-property (posn-point end) 'my-typst-url)))
        (browse-url url)))))

(defun my-typst-follow-link-at-point ()
  "Open the link at point in a browser."
  (interactive)
  (if-let* ((url (get-text-property (point) 'my-typst-url)))
      (browse-url url)
    (user-error "No link at point")))

(defvar-keymap my-typst-link-map
  "<mouse-2>" #'my-typst-follow-link
  "<follow-link>" 'mouse-face)

(defun my-typst-linkify (beg end url)
  "Make the text from BEG to END open URL when clicked."
  (when (string-match-p "\\`\\(https?\\|mailto\\):" url)
    (add-text-properties beg end (list 'my-typst-url url
                                       'keymap my-typst-link-map
                                       'mouse-face 'highlight
                                       'help-echo url))))

(defun my-typst-linkify-url (node &rest _)
  "Make the bare URL NODE clickable."
  ;; Like Typst, leave trailing punctuation out of the link.
  (let ((url (string-trim-right (treesit-node-text node t) "[.,:;!?']+")))
    (my-typst-linkify (treesit-node-start node)
                      (+ (treesit-node-start node) (length url))
                      url)))

(defun my-typst-linkify-call (string &rest _)
  "Make the whole link call holding the STRING node clickable."
  (let* ((node (treesit-node-parent (treesit-node-parent string)))
         (url (string-trim (treesit-node-text string t) "\"" "\"")))
    ;; Take in a trailing [body] and the leading "#".
    (dolist (type '("call" "code"))
      (when (equal (treesit-node-type (treesit-node-parent node)) type)
        (setq node (treesit-node-parent node))))
    (my-typst-linkify (treesit-node-start node) (treesit-node-end node) url)))

;; Right-click entries for the Typst element under the mouse.
(defun my-typst-elements-at (pos)
  "Return (TITLE (LABEL . COMMAND)...) lists for the elements at POS."
  ;; Check the region before moving point, which would change it.
  (let ((region (use-region-p)))
    (save-excursion
      (goto-char pos)
      (delq
       nil
       (list
	(and (typst-ts-editing-heading--at-point-p)
             '("Heading"
               ("Move Heading Up" . typst-ts-editing-meta-up)
               ("Move Heading Down" . typst-ts-editing-meta-down)
               ("Lower Heading Level" . typst-ts-editing-meta-left)
               ("Increase Heading Level" . typst-ts-editing-meta-right)))
	(and (typst-ts-editing-item--at-point-p)
             '("List"
               ("Toggle Indent" . typst-ts-editing-cycle)
               ("Insert Item" . typst-ts-editing-meta-return)
               ("Change List Type" . typst-ts-editing-item-list-change-type)
               ("Renumber List" . typst-ts-editing-item-list-renumber)
               ("Move Item Up" . typst-ts-editing-meta-up)
               ("Move Item Down" . typst-ts-editing-meta-down)))
	(and (typst-ts-editing-grid--at-point-p)
             (typst-ts-editing-grid-cell--at-point-p)
             '("Table/Grid"
               ("Move Cell Up" . typst-ts-editing-meta-up)
               ("Move Cell Down" . typst-ts-editing-meta-down)
               ("Move Cell Left" . typst-ts-editing-meta-left)
               ("Move Cell Right" . typst-ts-editing-meta-right)
               ("Move Row Up" . typst-ts-editing-grid-row-up)
               ("Move Row Down" . typst-ts-editing-grid-row-down)))
	(and (treesit-parent-until
              (treesit-node-at pos 'typst)
              (lambda (node) (equal (treesit-node-type node) "raw_blck"))
              t)
             '("Code Block" ("Edit Code Block" . typst-ts-edit-indirect)))
	(and (get-text-property pos 'my-typst-url)
             '("Link" ("Follow Link" . my-typst-follow-link-at-point)))
	(and region
             (not buffer-read-only)
             '("Justify"
               ("Justify" . my-typst-justify)
               ("Center" . my-typst-center))))))))

(defun my-typst-context-menu (menu click)
  "Add submenus to MENU for the Typst elements at CLICK."
  (when-let* (((derived-mode-p 'typst-ts-mode))
              (pos (posn-point (event-start click)))
              (elements (my-typst-elements-at pos)))
    (let ((prev (car (assq 'middle-separator (cdr menu)))))
      (pcase-dolist (`(,title . ,entries) elements)
        (let ((submenu (make-sparse-keymap title))
              (key (intern (concat "my-typst-" title))))
          (pcase-dolist (`(,label . ,command) entries)
            (define-key-after submenu (vector command)
              `(menu-item ,label ,(lambda ()
                                    (interactive)
                                    ;; Moving point would change the region to wrap.
                                    (unless (and (use-region-p)
                                                 (memq command '(my-typst-justify
                                                                 my-typst-center)))
                                      (mouse-set-point click))
                                    (call-interactively command)))))
          (define-key-after menu (vector key) `(menu-item ,title ,submenu) prev)
          (setq prev key)))
      (define-key-after menu [my-typst-separator] '(menu-item "---") prev)))
  menu)

(add-hook 'context-menu-functions #'my-typst-context-menu 60)

(defun my-typst-hide-markers-setup ()
  "Hide Typst heading markers away from point."
  (setq-local treesit-font-lock-settings
              (append treesit-font-lock-settings
                      (treesit-font-lock-rules
                       :language 'typst
                       :feature 'markup-basic
                       '((heading ["=" "==" "===" "====" "=====" "======"]
                                  @my-typst-hide-marker)
                         (strong "*" @my-typst-hide-delimiter)
                         (emph "_" @my-typst-hide-delimiter)
                         (url) @my-typst-linkify-url
                         ((call item: (ident) @_name
                                (group :anchor (string) @my-typst-linkify-call))
                          (:equal @_name "link"))))))
  (treesit-font-lock-recompute-features)
  (setq-local font-lock-extra-managed-props
              (append '(invisible my-typst-url keymap mouse-face help-echo)
                      font-lock-extra-managed-props))
  (add-to-invisibility-spec 'my-typst-marker)
  ;; An overlay value outside the spec overrides the hidden text property.
  (setq my-typst-reveal-overlay (make-overlay 1 1))
  (overlay-put my-typst-reveal-overlay 'invisible 'my-typst-shown)
  (add-hook 'post-command-hook #'my-typst-reveal-line nil t)
  (add-hook 'window-scroll-functions #'my-typst-queue-footers nil t)
  (add-hook 'window-size-change-functions #'my-typst-queue-footers nil t)
  (my-typst-refresh))

(defun my-typst-live-preview (pdf-file)
  "Show the live preview of the Typst source of PDF-FILE."
  (require 'typst-preview)
  (with-current-buffer (find-file-noselect
                        (concat (file-name-sans-extension pdf-file) ".typ"))
    (if (typst-preview-connected-p)
        (typst-preview--connect-browser
         typst-preview-browser
         (typst-preview--master-static-host typst-preview--local-master))
      (typst-preview-mode 1))))

(defun my-typst-preview-beside-source (fn browser &rest args)
  "Call FN with BROWSER and ARGS, keeping point in the source.
An xwidget preview reuses a web window, else splits the source window."
  (if (not (equal browser "xwidget"))
      (apply fn browser args)
    (save-selected-window
      (select-window
       (or (seq-find (lambda (window)
                       (eq (buffer-local-value 'major-mode (window-buffer window))
                           'xwidget-webkit-mode))
                     (window-list nil 'nomini))
           (progn
             (when-let* ((source (get-buffer-window)))
               (select-window source))
             (split-window-right))))
      (apply fn browser args))))

(defun my-typst-preview-forget-dead (&rest _)
  "Drop preview masters whose tinymist process has exited."
  ;; typst-preview would otherwise reuse them and their dead address.
  (let ((deadp (lambda (master)
                 (not (process-live-p
                       (typst-preview--master-process master))))))
    (setq typst-preview--active-masters
          (seq-remove deadp typst-preview--active-masters))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (bound-and-true-p typst-preview--local-master)
                   (funcall deadp typst-preview--local-master))
          (remove-hook 'after-change-functions
                       #'typst-preview--send-buffer-on-type t)
          (kill-local-variable 'typst-preview--local-master))))))

;; typst-ts-mode gives newline comment-end syntax, so refill's backward skip
;; over whitespace stops short and the fill deletes a just-typed space.
(defun my-typst-refill-keep-space (fn &rest args)
  "Call FN with ARGS, treating newline as whitespace in Typst buffers."
  (if (derived-mode-p 'typst-ts-mode)
      (let ((table (copy-syntax-table (syntax-table))))
        (modify-syntax-entry ?\n " " table)
        (with-syntax-table table (apply fn args)))
    (apply fn args)))

;; Refill only paragraph text: elsewhere it joins lines that must stay apart.
(defun my-typst-prose-line-p ()
  "Return non-nil if the current line is ordinary Typst paragraph text."
  (save-excursion
    (back-to-indentation)
    (unless (eolp)
      (let* ((bol (line-beginning-position))
             (eol (line-end-position))
             (stop (treesit-parent-until
                    (treesit-node-at (point) 'typst)
                    (lambda (node)
                      (or
                       ;; Inside a [block] with both brackets on other lines.
                       (and (my-typst-bracketed-p node)
                            (< (treesit-node-start node) bol)
                            (> (treesit-node-end node) (1+ eol)))
                       (pcase (treesit-node-type node)
                         ;; ERROR covers half-typed tables and calls.
                         ((or "heading" "item" "term" "comment" "ERROR") t)
                         ((or "code" "raw_blck")
                          (not (eq (my-typst-block-type node) 'inline)))
                         ("math" (string-search
                                  "\n" (treesit-node-text node t))))))
                    t)))
        (or (not stop) (my-typst-bracketed-p stop))))))

(defun my-typst-refill-prose-only (fn pos &rest args)
  "Call FN at POS, in Typst buffers only on the prose lines around POS.
ARGS is just passed on."
  (if (not (derived-mode-p 'typst-ts-mode))
      (apply fn pos args)
    (let (beg end)
      (save-excursion
        (goto-char pos)
        (when (my-typst-prose-line-p)
          (setq end (line-end-position))
          (while (progn (setq beg (line-beginning-position))
                        (and (zerop (forward-line -1))
                             (my-typst-prose-line-p))))
          (goto-char end)
          (while (and (zerop (forward-line 1))
                      (not (eobp))
                      (my-typst-prose-line-p))
            (setq end (line-end-position)))))
      (when beg
        (save-restriction
          (narrow-to-region beg end)
          (apply fn pos args))))))

(with-eval-after-load 'refill
  (advice-add 'refill-fill-paragraph-at :around #'my-typst-refill-keep-space)
  (advice-add 'refill-fill-paragraph-at :around #'my-typst-refill-prose-only))

(provide 'typst-config)
;;; typst-config.el ends here
