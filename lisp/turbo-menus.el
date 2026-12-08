;;; turbo-menus.el --- Terminal-style drop-down menu bar in child frames -*- lexical-binding: t -*-

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Prototype of a Turbo Pascal or word perfect style text-mode drop-down menu bar for GUI Emacs.
;; `turbo-menus-open' draws a menu strip and drop-down menus as child frames, built from the live
;; menu-bar keymap, and runs a modal loop.
;;
;; Look: the mode-line background, boxed single-line drop-downs, a theme-highlight selection bar and
;; bold hotkey letters.
;;
;; Keys:
;; * M-<letter> opens the top-level menu whose bold underlined letter matches.
;; * Up/down move the selection.
;; * Right opens a submenu, or moves to the next menu.
;; * Left closes a submenu, or moves to the previous menu.
;; * RET/SPC activates the selected item.
;; * ESC/C-g backs out one level.
;; * A letter jumps to the next item starting with it.
;; * \ reads a menu entry from the minibuffer with completion and moves to it.
;;
;; Mouse:
;; * Hover highlights an item and opens its submenu.
;; * Releasing over an item activates it; releasing anywhere else dismisses the menus.
;; * The wheel scrolls long menus.
;; * Hover is polled from `mouse-absolute-pixel-position' rather than relying on motion events
;;   reaching child frames.

;; ![](../images/turbo-menus.png)

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defface turbo-menus-face '((t :inherit default :box nil :overline nil :underline nil))
  "Face for menu text and borders.
Colors are synced from the Modus mode-line colors each time the menu opens."
  :group 'menu)

(defface turbo-menus-highlight '((t :inherit highlight))
  "Face for the selected menu item.
It inherits the theme's highlight, so Modus colors apply."
  :group 'menu)

(defface turbo-menus-selection '((t :inherit turbo-menus-highlight))
  "Face for the selected item of a borderless drop-down.
The Modus `fg-main' and `bg-main' colors are swapped, so the bar stands
out from the mode-line colored background."
  :group 'menu)

(defface turbo-menus-keys '((t :inherit shadow :box nil :overline nil :underline nil))
  "Face for the key binding column of a drop-down item.
The foreground is synced from the Modus `fg-dim' color."
  :group 'menu)

(defface turbo-menus-hotkey '((t :weight ultra-bold :underline t :box nil :overline nil))
  "Face for the hotkey letter of a drop-down item."
  :group 'menu)

(defface turbo-menus-shadow '((t :inherit shadow :inverse-video t :box nil :overline nil))
  "Face for the drop-down shadow column right of the right border."
  :group 'menu)

(defface turbo-menus-separator '((t :inherit shadow :box nil :overline nil :underline nil))
  "Face for group separators when `turbo-menus-border' is nil.
The foreground is synced from the Modus `fg-dim' color."
  :group 'menu)

(defface turbo-menus-disabled '((t :inherit shadow :box nil :overline nil :underline nil))
  "Face for disabled drop-down items."
  :group 'menu)

(defvar turbo-menus-spare-columns 1
  "Columns of shadow after each drop-down's right border.
The display clips the last column of a child frame, so 0 hides the right
border.")

(defcustom turbo-menus-border nil
  "Whether drop-down menus are drawn with a box border.
When nil there is no outer border: the edges are blank padding and only
the separators between groups are drawn, as full-width rules."
  :type 'boolean
  :group 'menu)

(defun turbo-menus--edge-columns ()
  "Columns a drop-down's edge occupies on each side, shadow included."
  (+ (if turbo-menus-border 1 0) turbo-menus-spare-columns))

(defconst turbo-menus--bar-padding 1
  "Spaces on each side of a menu bar label.")

(defconst turbo-menus--poll 0.03
  "Seconds between mouse position polls while a menu is open.")

(cl-defstruct (turbo-menus--level (:constructor turbo-menus--level-create))
  kind frame buffer items index left top overlay spans
  body vis (offset 0) top-border bottom-border hotkeys source)

(defvar orderless-smart-case)
(defvar turbo-menus--parent nil "Top-level frame the menus are children of.")
(defvar turbo-menus--bar nil "The menu strip level.")
(defvar turbo-menus--stack nil "Open drop-down levels, outermost first.")
(defvar turbo-menus--keys-cache nil
  "Hash table of command -> key description for this session.")

;;; Theme

(defun turbo-menus--sync-faces ()
  "Copy the active mode-line colors onto `turbo-menus-face'.
The `mode-line-active' face is preferred, then the Modus palette entries."
  (let ((face (if (facep 'mode-line-active) 'mode-line-active 'mode-line)))
    (cl-flet ((color (attr palette)
                (let ((c (face-attribute face attr nil t)))
                  (if (and (stringp c) (not (string-prefix-p "unspecified" c)))
                      c
                    (and (fboundp 'modus-themes-get-color-value)
                         (ignore-errors (modus-themes-get-color-value palette t)))))))
      (set-face-attribute 'turbo-menus-face nil
                          :background (color :background 'bg-mode-line-active)
                          :foreground (color :foreground 'fg-mode-line-active))
      (cl-flet ((modus (name)
                  (and (fboundp 'modus-themes-get-color-value)
                       (ignore-errors (modus-themes-get-color-value name t)))))
        (cl-loop for (face attr name) in '((turbo-menus-hotkey :foreground fg-menu-hotkey)
                                           (turbo-menus-separator :foreground fg-alt)
                                           (turbo-menus-keys :foreground fg-dim)
                                           (turbo-menus-selection :background fg-main)
                                           (turbo-menus-selection :foreground bg-main))
                 for value = (modus name)
                 when value do (set-face-attribute face nil attr value))))))

;;; Keymap -> items

(defun turbo-menus--eval (form)
  "Wrapped eval for FORM that prints an error if something fails."
  (condition-case nil (eval form t) (error nil)))

(defun turbo-menus--explicit-keys (keys)
  "Resolve a menu item's :keys property to a string.
KEYS may be a string, a function or a form."
  (let ((k (cond ((stringp keys) keys)
                 ((functionp keys) (condition-case nil (funcall keys) (error nil)))
                 ((consp keys) (turbo-menus--eval keys)))))
    (and (stringp k) (substitute-command-keys k))))

(defun turbo-menus--ascii-sequence-p (seq)
  "Return non-nil if SEQ has only ASCII keys, optionally with Meta."
  (seq-every-p (lambda (e) (and (integerp e) (< (logand e (lognot #x8000000)) 128))) seq))

(defun turbo-menus--where-is (command)
  (when (and (symbolp command) command)
    (let* ((cache turbo-menus--keys-cache)
           (hit (if cache (gethash command cache 'miss) 'miss)))
      (if (not (eq hit 'miss))
          hit
        (let* ((seqs (seq-filter
                      (lambda (s)
                        (and (> (length s) 0)
                             (not (memq (aref s 0) '(menu-bar tool-bar remap)))
                             (not (and (symbolp (aref s 0))
                                       (string-match-p "mouse" (symbol-name (aref s 0)))))))
                      (where-is-internal command)))
               (seq (or (seq-find #'turbo-menus--ascii-sequence-p seqs) (car seqs)))
               (desc (and seq (key-description seq))))
          (when cache (puthash command desc cache))
          desc)))))

(defun turbo-menus--parse (event def)
  "Return an item plist for the keymap entry EVENT . DEF, or nil to skip it."
  (condition-case nil
      (let (label binding plist)
        (cond
         ((eq (car-safe def) 'menu-item)
          (setq label (turbo-menus--eval (nth 1 def)) binding (nth 2 def) plist (nthcdr 3 def))
          (when (consp (car-safe plist)) (setq plist (cdr plist))))
         ((stringp (car-safe def))
          (setq label (car def) binding (cdr def))
          (when (stringp (car-safe binding)) (setq binding (cdr binding))))
         ((keymapp def)
          (setq label (keymap-prompt def) binding def)))
        (when (stringp label)
          (when-let* ((filter (plist-get plist :filter)))
            (setq binding (funcall filter binding)))
          (when (or (not (plist-member plist :visible))
                    (turbo-menus--eval (plist-get plist :visible)))
            (let* ((label (replace-regexp-in-string "[\n\t]+" " " (substring-no-properties label)))
                   (sep (string-prefix-p "--" label))
                   (km (and (not sep) (keymapp binding)
                            (if (symbolp binding) (indirect-function binding) binding)))
                   (enabled (and (not sep) binding
                                 (if (plist-member plist :enable)
                                     (turbo-menus--eval (plist-get plist :enable))
                                   t)
                                 (or (not (and (symbolp binding) (get binding 'menu-enable)))
                                     (turbo-menus--eval (get binding 'menu-enable)))))
                   (button (let ((b (plist-get plist :button)))
                             (and (consp b)
                                  (list :type (car b) :form (cdr b)
                                        :on (and (turbo-menus--eval (cdr b)) t))))))
              (list :event event :label label :separator sep :submenu km
                    :command (and (not km) binding) :enabled (and enabled t) :button button
                    :keys (and (not sep) (not km)
                               (or (turbo-menus--explicit-keys (plist-get plist :keys))
                                   (turbo-menus--where-is binding))))))))
    (error nil)))

(defun turbo-menus--items-of (keymap)
  (let (items seen)
    (map-keymap (lambda (event def)
                  (unless (member event seen)
                    (push event seen)
                    (when-let* ((item (turbo-menus--parse event def)))
                      (push item items))))
                keymap)
    (nreverse items)))

(defun turbo-menus--selectable-p (item)
  (and item (plist-get item :enabled) (not (plist-get item :separator))))

;;; Rendering

(defun turbo-menus--format-items (items)
  "Return boxed drop-down lines for ITEMS.
That is a top border, one line per item, and a bottom border."
  (let* ((real (seq-remove (lambda (it) (plist-get it :separator)) items))
         (lw (apply #'max 1 (mapcar (lambda (it) (string-width (plist-get it :label))) real)))
         (kw (apply #'max 0 (mapcar (lambda (it) (string-width (or (plist-get it :keys) ""))) real)))
         (marks (seq-some (lambda (it) (plist-get it :button)) real))
         (pad (make-string (if turbo-menus-border 1 2) ?\s))
         (lines
          (mapcar
           (lambda (it)
             (unless (plist-get it :separator)
               (let* ((label (plist-get it :label))
                      (keys (or (plist-get it :keys) ""))
                      (button (plist-get it :button))
                      (enabled (plist-get it :enabled))
                      (mark (cond ((not marks) "")
                                  ((not (plist-get button :on)) "  ")
                                  ((eq (plist-get button :type) :radio) "● ")
                                  (t "✓ ")))
                      (shown (if (and enabled (> (length label) 0))
                                 (concat (propertize (substring label 0 1) 'face 'turbo-menus-hotkey)
                                         (substring label 1))
                               label))
                      (line (concat pad mark shown
                                    (make-string (- lw (string-width label)) ?\s)
                                    (if (> kw 0)
                                        (concat "  " (propertize keys 'face 'turbo-menus-keys)
                                                (make-string (- kw (string-width keys)) ?\s))
                                      "")
                                    " " (if (plist-get it :submenu) "▸" " ") pad)))
                 (if enabled line (propertize (substring-no-properties line) 'face 'turbo-menus-disabled)))))
           items))
         (w (apply #'max 1 (mapcar #'string-width (delq nil (copy-sequence lines))))))
    (let* ((shadow (propertize (make-string turbo-menus-spare-columns ?\s) 'face 'turbo-menus-shadow))
           (box turbo-menus-border)
           (edge (lambda (l h r) (if box (concat l (make-string w h) r) (make-string (+ w 2) ?\s)))))
      (append
       (list (concat (funcall edge "┌" ?─ "┐") (make-string turbo-menus-spare-columns ?\s)))
       (mapcar (lambda (line)
                 (concat (if line
                             (concat (if box "│" " ") line (make-string (- w (string-width line)) ?\s)
                                     (if box "│" " "))
                           (if box (concat "├" (make-string w ?─) "┤") (concat " " (propertize (make-string w ?─) 'face 'turbo-menus-separator) " ")))
                         shadow))
               lines)
       (list (concat (funcall edge "└" ?─ "┘") shadow))))))

(declare-function color-lighten-name "color")
(declare-function color-darken-name "color")

(defun turbo-menus--border-color ()
  "Menu background nudged darker on light themes, lighter on dark ones."
  (let* ((bg (face-background 'turbo-menus-face nil t))
         (rgb (color-name-to-rgb bg)))
    (when rgb
      (if (< (+ (* 0.299 (nth 0 rgb)) (* 0.587 (nth 1 rgb)) (* 0.114 (nth 2 rgb))) 0.5)
          (color-lighten-name bg 15)
        (color-darken-name bg 15)))))

(defun turbo-menus--alpha-params (parent)
  "Transparency parameters of PARENT.
Menus then blend like the parent's mode line does."
  (cl-loop for param in '(alpha-background ns-background-blur ns-alpha-elements)
           for value = (frame-parameter parent param)
           when value collect (cons param value)))

(defun turbo-menus--pixel-width (lines)
  "Pixel width needed for LINES, rounded up to whole columns.
Symbols drawn by wider fallback fonts can make a line wider than its
column count."
  (let ((cw (frame-char-width turbo-menus--parent)))
    (with-temp-buffer
      (* cw (ceiling (max (* cw (apply #'max 1 (mapcar #'string-width lines)))
                          (apply #'max (mapcar #'string-pixel-width lines)))
                     cw)))))

(defun turbo-menus--make-level (kind lines items left top &optional spans width-px)
  (let* ((parent turbo-menus--parent)
         (buf (generate-new-buffer " *tui-menu*"))
         (flat (and (eq kind 'menu) (not turbo-menus-border)))
         (wpx (or width-px (turbo-menus--pixel-width lines))))
    (with-current-buffer buf
      (insert (string-join lines "\n"))
      (goto-char (point-min))
      (setq-local mode-line-format nil header-line-format nil tab-line-format nil
                  cursor-type nil truncate-lines t show-trailing-whitespace nil
                  auto-hscroll-mode nil left-margin-width 0 right-margin-width 0
                  left-fringe-width 0 right-fringe-width 0 buffer-read-only t)
      (let ((dt (make-display-table))
            (blank (make-glyph-code ?\s 'turbo-menus-face)))
        (set-display-table-slot dt 'truncation blank)
        (set-display-table-slot dt 'wrap blank)
        (setq buffer-display-table dt))
      (face-remap-add-relative 'default 'turbo-menus-face))
    (let* ((frame (let ((window-min-height 1) (window-min-width 1) (frame-resize-pixelwise t))
                    (make-frame
                     `((parent-frame . ,parent) (minibuffer . nil) (undecorated . t)
                       (no-accept-focus . t) (no-focus-on-map . t) (skip-taskbar . t)
                       (no-other-frame . t) (unsplittable . t)
                       (internal-border-width . 0)
                       (child-frame-border-width . ,(if (eq kind 'menu) 2 0))
                       (background-color . ,(face-background 'turbo-menus-face nil t))
                       (foreground-color . ,(face-foreground 'turbo-menus-face nil t))
                       (left-fringe . 0) (right-fringe . 0)
                       (right-divider-width . 0) (bottom-divider-width . 0)
                       ,@(turbo-menus--alpha-params parent)
                       (vertical-scroll-bars) (horizontal-scroll-bars)
                       (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0)
                       (line-spacing . 0) (cursor-type . nil)
                       (left . ,left) (top . ,top) (width . ,(if width-px `(text-pixels . ,wpx) (/ wpx (frame-char-width parent)))) (height . ,(length lines))
                       (visibility . nil)))))
           (win (frame-root-window frame))
           (ov (with-current-buffer buf
                 (let ((o (make-overlay 1 1)))
                   (overlay-put o 'face (if flat 'turbo-menus-selection 'turbo-menus-highlight))
                   (delete-overlay o)
                   o))))
      (when-let* (((eq kind 'menu))
                  (color (turbo-menus--border-color)))
        (set-face-background 'child-frame-border color frame))
      (set-window-buffer win buf)
      (set-window-dedicated-p win t)
      (set-window-hscroll win 0)
      (set-window-point win 1)
      (set-window-scroll-bars win 0 nil 0 nil)
      (set-window-fringes win 0 0)
      (set-window-margins win 0 0)
      (set-window-parameter win 'mode-line-format 'none)
      (let* ((window-min-height 1) (window-min-width 1) (frame-resize-pixelwise t)
             (hpx (* (frame-char-height frame) (length lines)))
             (dw (max 0 (- wpx (window-body-width win t))))
             (dh (max 0 (- hpx (window-body-height win t)))))
        (set-frame-size frame (+ (frame-text-width frame) dw) (+ hpx dh) t))
      (make-frame-visible frame)
      (select-frame parent 'norecord)
      (turbo-menus--level-create :kind kind :frame frame :buffer buf :items items
				 :left left :top top :overlay ov :spans spans))))

(defun turbo-menus--delete-level (level)
  (when (frame-live-p (turbo-menus--level-frame level))
    (delete-frame (turbo-menus--level-frame level) t))
  (when (buffer-live-p (turbo-menus--level-buffer level))
    (kill-buffer (turbo-menus--level-buffer level))))

(defun turbo-menus--place-overlay (level)
  (with-current-buffer (turbo-menus--level-buffer level)
    (let ((ov (turbo-menus--level-overlay level))
          (idx (turbo-menus--level-index level)))
      (cond
       ((null idx) (delete-overlay ov))
       ((eq (turbo-menus--level-kind level) 'bar)
        (let ((span (nth idx (turbo-menus--level-spans level))))
          (move-overlay ov (car span) (cdr span) (current-buffer))))
       (t (let ((row (- idx (turbo-menus--level-offset level))))
            (if (or (< row 0) (>= row (turbo-menus--level-vis level)))
                (delete-overlay ov)
              (goto-char (point-min))
              (forward-line (1+ row))
              (move-overlay ov (+ (line-beginning-position) (if turbo-menus-border 1 0))
                            (- (line-end-position) (turbo-menus--edge-columns))
                            (current-buffer)))))))))

(defun turbo-menus--mark-border (border char)
  "Replace the middle of BORDER's horizontal rule with CHAR."
  (let ((pos (1+ (/ (- (length border) 2 turbo-menus-spare-columns 1) 2))))
    (concat (substring border 0 pos) char (substring border (1+ pos)))))

(defun turbo-menus--render-text (level)
  "Redraw the visible slice of a drop-down LEVEL.
Arrows are drawn on the borders when it can scroll."
  (let* ((off (turbo-menus--level-offset level))
         (vis (turbo-menus--level-vis level))
         (body (turbo-menus--level-body level))
         (top (turbo-menus--level-top-border level))
         (bottom (turbo-menus--level-bottom-border level)))
    (with-current-buffer (turbo-menus--level-buffer level)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (string-join
                 (append (list (if (> off 0) (turbo-menus--mark-border top "▲") top))
                         (seq-subseq body off (+ off vis))
                         (list (if (< (+ off vis) (length body))
                                   (turbo-menus--mark-border bottom "▼")
                                 bottom)))
                 "\n"))
        (goto-char (point-min))))
    (turbo-menus--place-overlay level)))

(defun turbo-menus--scroll (level dir)
  "Scroll drop-down LEVEL by DIR items without changing the selection."
  (when (and (turbo-menus--level-vis level)
             (> (length (turbo-menus--level-body level)) (turbo-menus--level-vis level)))
    (let ((new (max 0 (min (- (length (turbo-menus--level-body level)) (turbo-menus--level-vis level))
                           (+ (turbo-menus--level-offset level) dir)))))
      (unless (= new (turbo-menus--level-offset level))
        (setf (turbo-menus--level-offset level) new)
        (turbo-menus--render-text level)))))

(defun turbo-menus--set-index (level idx)
  (setf (turbo-menus--level-index level) idx)
  (if (and idx (eq (turbo-menus--level-kind level) 'menu))
      (let ((off (turbo-menus--level-offset level))
            (vis (turbo-menus--level-vis level)))
        (cond ((< idx off) (turbo-menus--scroll level (- idx off)))
              ((>= idx (+ off vis)) (turbo-menus--scroll level (- idx off vis -1))))
        (turbo-menus--place-overlay level))
    (turbo-menus--place-overlay level)))

;;; Opening and closing levels

(defun turbo-menus--open-menu (items left top &optional flip-anchor select-first)
  "Open a drop-down for ITEMS at pixel LEFT, TOP in the parent frame.
Past the right edge it flips to end at FLIP-ANCHOR, or slides left if nil."
  (let* ((parent turbo-menus--parent)
         (lines (turbo-menus--format-items items))
         (ch (frame-char-height parent))
         (cw (frame-char-width parent))
         (wpx (turbo-menus--pixel-width lines))
         (pw (frame-native-width parent))
         (ph (frame-native-height parent))
         (body (butlast (cdr lines)))
         (vis (max 1 (min (length body)
                          (- (floor (if flip-anchor ph (- ph top)) ch) 2))))
         (shown (append (list (car lines)) (seq-take body vis) (last lines)))
         (hpx (* ch (length shown)))
         (left (max 0 (if (> (+ left wpx) pw)
                          (if flip-anchor (+ (- flip-anchor wpx) (* (turbo-menus--edge-columns) cw)) (- pw wpx))
                        left)))
         (top (max 0 (min top (- ph hpx))))
         (level (turbo-menus--make-level 'menu shown items left top)))
    (setf (turbo-menus--level-body level) body
          (turbo-menus--level-vis level) vis
          (turbo-menus--level-top-border level) (car lines)
          (turbo-menus--level-bottom-border level) (car (last lines)))
    (turbo-menus--render-text level)
    (setq turbo-menus--stack (append turbo-menus--stack (list level)))
    (when select-first (turbo-menus--move level 1))
    level))

(defun turbo-menus--submenu-items (item)
  (or (turbo-menus--items-of (plist-get item :submenu))
      (list (list :label "(empty)" :enabled nil))))

(defun turbo-menus--open-submenu (level idx &optional select-first)
  (let* ((item (nth idx (turbo-menus--level-items level)))
         (frame (turbo-menus--level-frame level))
         (win-top (nth 1 (window-pixel-edges (frame-root-window frame))))
         (new (turbo-menus--open-menu
               (turbo-menus--submenu-items item)
               (+ (turbo-menus--level-left level) (frame-pixel-width frame)
                  (- (* (turbo-menus--edge-columns) (frame-char-width frame))))
               (+ (turbo-menus--level-top level) win-top
                  (* (- idx (turbo-menus--level-offset level)) (frame-char-height frame)))
               (turbo-menus--level-left level)
               select-first)))
    (setf (turbo-menus--level-source new) (plist-get item :submenu))
    new))

(defun turbo-menus--open-bar-menu (idx &optional select-first)
  (let* ((bar turbo-menus--bar)
         (item (nth idx (turbo-menus--level-items bar)))
         (span (nth idx (turbo-menus--level-spans bar))))
    (when (plist-get item :submenu)
      (let ((new (turbo-menus--open-menu
                  (turbo-menus--submenu-items item)
                  (* (1- (car span)) (frame-char-width turbo-menus--parent))
                  (frame-char-height turbo-menus--parent)
                  nil select-first)))
        (setf (turbo-menus--level-source new) (plist-get item :submenu))
        new))))

(defun turbo-menus--close-below (level)
  (when-let* ((tail (memq level turbo-menus--stack)))
    (mapc #'turbo-menus--delete-level (cdr tail))
    (setcdr tail nil)))

(defun turbo-menus--pop ()
  (when turbo-menus--stack
    (turbo-menus--delete-level (car (last turbo-menus--stack)))
    (setq turbo-menus--stack (butlast turbo-menus--stack))))

(defun turbo-menus--bar-select (idx &optional select-first)
  (let ((old turbo-menus--stack))
    (setq turbo-menus--stack nil)
    (turbo-menus--set-index turbo-menus--bar idx)
    (prog1 (turbo-menus--open-bar-menu idx select-first)
      (mapc #'turbo-menus--delete-level old))))

(defun turbo-menus--bar-step (dir)
  (let* ((n (length (turbo-menus--level-items turbo-menus--bar)))
         (idx (mod (+ (or (turbo-menus--level-index turbo-menus--bar) 0) dir) n)))
    (turbo-menus--bar-select idx t)))

(defun turbo-menus--move (level dir)
  (let* ((items (turbo-menus--level-items level))
         (n (length items))
         (i (or (turbo-menus--level-index level) (if (> dir 0) -1 n))))
    (when (> n 0)
      (turbo-menus--close-below level)
      (cl-loop repeat n do
               (setq i (mod (+ i dir) n))
               (when (turbo-menus--selectable-p (nth i items))
                 (turbo-menus--set-index level i)
                 (cl-return))))))

;;; Hit testing and hover

;; Positions come from `mouse-pixel-position', which names the frame under the pointer and gives
;; coordinates relative to it.  Converting to absolute coordinates is unreliable on NS, where
;; child frames sit below the parent's reported native edges by the toolbar height.

(defun turbo-menus--pointer-hit ()
  "Return (LEVEL INDEX) for the menu level under the pointer, or nil."
  (let* ((mp (mouse-pixel-position))
         (level (and (car mp) (numberp (cadr mp))
                     (cl-find (car mp) (cons turbo-menus--bar turbo-menus--stack)
                              :key #'turbo-menus--level-frame))))
    (when level
      (let* ((frame (turbo-menus--level-frame level))
             (we (window-pixel-edges (frame-root-window frame)))
             (rx (- (cadr mp) (nth 0 we)))
             (ry (- (cddr mp) (nth 1 we))))
        (list level
              (if (eq (turbo-menus--level-kind level) 'bar)
                  (and (>= rx 0)
                       (let ((col (1+ (floor rx (frame-char-width frame)))))
                         (cl-position-if (lambda (s) (and (>= col (car s)) (< col (cdr s))))
                                         (turbo-menus--level-spans level))))
                (let* ((row (floor ry (frame-char-height frame)))
                       (cw (frame-char-width frame))
                       (off (turbo-menus--level-offset level))
                       (vis (turbo-menus--level-vis level)))
                  (and (>= ry 0) (>= rx (if turbo-menus-border cw 0))
                       (< rx (- (frame-pixel-width frame) (* (turbo-menus--edge-columns) cw)))
                       (cond ((and (= row 0) (> off 0)) :up)
                             ((and (= row (1+ vis)) (< (+ off vis) (length (turbo-menus--level-items level))))
                              :down)
                             ((<= 1 row vis) (+ off row -1)))))))))))

(defun turbo-menus--hover ()
  (pcase (turbo-menus--pointer-hit)
    (`(,level ,idx)
     (when idx
       (cond
        ((eq idx :up) (turbo-menus--scroll level -1))
        ((eq idx :down) (turbo-menus--scroll level 1))
        ((eq level turbo-menus--bar)
         (unless (eql idx (turbo-menus--level-index level))
           (turbo-menus--bar-select idx)))
        (t
         (let ((item (nth idx (turbo-menus--level-items level))))
           (when (and (turbo-menus--selectable-p item)
                      (not (eql idx (turbo-menus--level-index level))))
             (turbo-menus--close-below level)
             (turbo-menus--set-index level idx)
             (when (plist-get item :submenu)
               (turbo-menus--open-submenu level idx))))))))))

;;; Input

(defun turbo-menus--activate (level idx)
  "Activate item IDX of LEVEL.
Open a submenu, or return (run EVENT . COMMAND)."
  (let ((item (nth idx (turbo-menus--level-items level))))
    (when (turbo-menus--selectable-p item)
      (cond ((plist-get item :submenu)
             (unless (eq level (car (last turbo-menus--stack)))
               (turbo-menus--close-below level))
             (when (eq level (car (last turbo-menus--stack)))
               (turbo-menus--open-submenu level idx t)))
            ((and (plist-get item :command) (plist-get item :button))
             (turbo-menus--toggle level idx)
             nil)
            ((plist-get item :command) (turbo-menus--run-result item))
            (t 'exit)))))

(defun turbo-menus--call (event command)
  "Run COMMAND as if EVENT had selected it from a menu."
  (when (symbolp event) (setq last-command-event event))
  (when (symbolp command)
    (setq this-command command
          real-this-command command))
  (if (commandp command)
      (call-interactively command)
    (funcall command)))

(defun turbo-menus--button-message (item)
  "Echo the state of button ITEM."
  (let ((button (plist-get item :button)))
    (message "%s: %s" (plist-get item :label)
             (cond ((eq (plist-get button :type) :radio)
                    (if (plist-get button :on) "selected" "unselected"))
                   ((plist-get button :on) "on")
                   (t "off")))))

(defun turbo-menus--refresh (level)
  "Re-read the items of drop-down LEVEL so button states are current."
  (when-let* ((km (turbo-menus--level-source level))
              (items (turbo-menus--items-of km))
              ((= (length items) (length (turbo-menus--level-items level)))))
    (let ((lines (turbo-menus--format-items items)))
      (setf (turbo-menus--level-items level) items
            (turbo-menus--level-body level) (butlast (cdr lines))
            (turbo-menus--level-top-border level) (car lines)
            (turbo-menus--level-bottom-border level) (car (last lines))))
    (turbo-menus--render-text level)))

(defun turbo-menus--toggle (level idx)
  "Run the button item IDX of LEVEL, keeping the menu open."
  (let ((item (nth idx (turbo-menus--level-items level))))
    (condition-case err
        (turbo-menus--call (plist-get item :event) (plist-get item :command))
      (error (message "%s" (error-message-string err))))
    (turbo-menus--refresh level)
    (turbo-menus--button-message (nth idx (turbo-menus--level-items level)))))

(defun turbo-menus--run-result (item)
  "Return (run EVENT COMMAND . ITEM) for ITEM."
  (cons 'run (cons (plist-get item :event) (cons (plist-get item :command) item))))

(defun turbo-menus--current () (car (last turbo-menus--stack)))

(defun turbo-menus--escape ()
  (if (cdr turbo-menus--stack) (progn (turbo-menus--pop) nil) 'exit))

(defun turbo-menus--jump (char)
  (when-let* ((level (turbo-menus--current)))
    (turbo-menus--jump-in level char)))

(defun turbo-menus--jump-in (level char)
  (let* ((items (turbo-menus--level-items level))
         (n (length items))
         (start (or (turbo-menus--level-index level) -1)))
    (cl-loop for k from 1 to n
             for i = (mod (+ start k) n)
             for item = (nth i items)
             when (and (turbo-menus--selectable-p item)
                       (> (length (plist-get item :label)) 0)
                       (eq (downcase (aref (plist-get item :label) 0)) (downcase char)))
             do (turbo-menus--close-below level)
             (turbo-menus--set-index level i)
             (cl-return))))

(defun turbo-menus--collect (items path trail depth)
  "Return (LABEL . PATH) for every selectable leaf under ITEMS.
LABEL is the TRAIL of parent labels joined with \" > \" and PATH is the
list of item indices leading to the leaf."
  (cl-loop for item in items
           for i from 0
           for label = (plist-get item :label)
           append (cond
                   ((not (turbo-menus--selectable-p item)) nil)
                   ((plist-get item :submenu)
                    (and (< depth 6)
                         (turbo-menus--collect (turbo-menus--submenu-items item)
                                               (append path (list i))
                                               (append trail (list label))
                                               (1+ depth))))
                   (t (list (cons (string-join (append trail (list label)) " > ")
                                  (append path (list i))))))))

(defun turbo-menus--goto-path (path)
  "Open the menus along PATH and select its last item."
  (turbo-menus--bar-select (car path))
  (cl-loop for (i . rest) on (cdr path)
           for level = (turbo-menus--current)
           do (turbo-menus--set-index level i)
           when rest do (turbo-menus--open-submenu level i)))

(defun turbo-menus--warp-to-selection ()
  "Move the mouse pointer onto the selected item of the innermost level."
  (let* ((level (or (turbo-menus--current) turbo-menus--bar))
         (idx (turbo-menus--level-index level))
         (frame (turbo-menus--level-frame level)))
    (when (and idx (frame-live-p frame) (frame-live-p turbo-menus--parent))
      (let* ((cw (frame-char-width frame))
             (ch (frame-char-height frame))
             (span (and (eq level turbo-menus--bar)
                        (nth idx (turbo-menus--level-spans level))))
             (x (if span
                    (round (* cw (+ (1- (car span)) (/ (- (cdr span) (car span)) 2.0))))
                  (* cw 2)))
             (row (if span 0 (- idx (turbo-menus--level-offset level) -1))))
        (set-mouse-pixel-position turbo-menus--parent
                                  (+ (turbo-menus--level-left level) x)
                                  (+ (turbo-menus--level-top level)
                                     (round (* ch (+ row 0.5)))))))))

(defun turbo-menus--search ()
  "Read a menu entry from the minibuffer and move the selection to it."
  (let* ((bar-idx (turbo-menus--level-index turbo-menus--bar))
         (cands (turbo-menus--collect (turbo-menus--level-items turbo-menus--bar) nil nil 0))
         (table (lambda (str pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action cands str pred))))
         (choice (progn
                   (mapc #'turbo-menus--delete-level turbo-menus--stack)
                   (setq turbo-menus--stack nil)
                   (condition-case nil
                       (let ((completion-ignore-case t)
                             (orderless-smart-case nil))
                         (completing-read "Menu: " table nil t))
                     (quit nil)))))
    (if-let* ((path (cdr (assoc-string choice cands t))))
        (progn (turbo-menus--goto-path path)
               (turbo-menus--warp-to-selection))
      (turbo-menus--bar-select bar-idx t))))

(defun turbo-menus--key (ev)
  (let* ((level (turbo-menus--current))
         (idx (and level (turbo-menus--level-index level)))
         (item (and idx (nth idx (turbo-menus--level-items level)))))
    (cond
     ((and (integerp ev) (/= 0 (logand ev #x8000000)) (characterp (logand ev #x3fffff)))
      (turbo-menus--bar-hotkey (logand ev #x3fffff)))
     ((or (memq ev '(escape)) (eq ev ?\e) (eq ev ?\C-g)) (turbo-menus--escape))
     ((or (eq ev 'down) (eq ev ?\C-n)) (when level (turbo-menus--move level 1)) nil)
     ((or (eq ev 'up) (eq ev ?\C-p)) (when level (turbo-menus--move level -1)) nil)
     ((or (eq ev 'right) (eq ev ?\C-f))
      (if (and item (turbo-menus--selectable-p item) (plist-get item :submenu))
          (turbo-menus--activate level idx)
        (turbo-menus--bar-step 1))
      nil)
     ((or (eq ev 'left) (eq ev ?\C-b))
      (if (cdr turbo-menus--stack) (turbo-menus--pop) (turbo-menus--bar-step -1))
      nil)
     ((or (memq ev '(return)) (eq ev ?\r) (eq ev ?\s))
      (and idx (turbo-menus--activate level idx)))
     ((or (eq ev 'tab) (eq ev ?\t)) (turbo-menus--bar-step 1) nil)
     ((memq ev '(backtab S-tab S-iso-lefttab iso-lefttab)) (turbo-menus--bar-step -1) nil)
     ((eq ev ?\\) (turbo-menus--search) nil)
     ((and (characterp ev) (> ev 32) (< ev 127)) (turbo-menus--jump ev) nil))))

(defun turbo-menus--release ()
  (pcase (turbo-menus--pointer-hit)
    (`(,level ,idx)
     (cond
      ((null idx) nil)
      ((keywordp idx) nil)
      ((eq level turbo-menus--bar)
       (let ((item (nth idx (turbo-menus--level-items level))))
         (when (and (turbo-menus--selectable-p item) (plist-get item :command))
           (turbo-menus--run-result item))))
      (t (turbo-menus--activate level idx))))
    (_ 'exit)))

(defun turbo-menus--event (ev)
  (cond
   ((and (consp ev) (memq (event-basic-type ev) '(mouse-1 mouse-2 mouse-3))
         (not (memq 'down (event-modifiers ev))))
    (turbo-menus--release))
   ((and (consp ev) (memq (event-basic-type ev) '(wheel-up wheel-down mouse-4 mouse-5)))
    (when-let* ((level (or (car (turbo-menus--pointer-hit)) (turbo-menus--current))))
      (turbo-menus--scroll level (if (memq (event-basic-type ev) '(wheel-down mouse-5)) 1 -1)))
    nil)
   ((consp ev) nil)
   (t (turbo-menus--key ev))))

(defun turbo-menus--loop ()
  (let (last-pos result)
    (while (not result)
      (unless (eq (selected-frame) turbo-menus--parent)
        (select-frame turbo-menus--parent 'norecord))
      (let ((ev (read-event nil nil turbo-menus--poll))
            (pos (mouse-absolute-pixel-position)))
        (when (and pos (not (equal pos last-pos)))
          (setq last-pos pos)
          (turbo-menus--hover))
        (when ev (setq result (turbo-menus--event ev)))))
    result))

;;; Entry point

(defun turbo-menus--bar-hotkeys (items)
  "Return the hotkey letter position in each label of ITEMS.
Each entry is the position of a unique letter, or nil if none."
  (let (used)
    (mapcar (lambda (it)
              (let ((pos (cl-position-if
                          (lambda (c) (and (< c 128) (string-match-p "[[:alnum:]]" (string c))
                                           (not (memq (downcase c) used))))
                          (plist-get it :label))))
                (when pos
                  (push (downcase (aref (plist-get it :label) pos)) used))
                pos))
            items)))

(defun turbo-menus--bar-level (items)
  (let* ((parent turbo-menus--parent)
         (offset 0)
         (hotkeys (turbo-menus--bar-hotkeys items))
         (spans (mapcar (lambda (it)
                          (let* ((len (+ (* 2 turbo-menus--bar-padding) (string-width (plist-get it :label))))
                                 (span (cons (1+ offset) (+ 1 offset len))))
                            (setq offset (+ offset len))
                            span))
                        items))
         (pad (make-string turbo-menus--bar-padding ?\s))
         (text (apply #'concat
                      (cl-mapcar (lambda (it pos)
                                   (let ((label (copy-sequence (plist-get it :label))))
                                     (when pos
                                       (add-text-properties pos (1+ pos) '(face turbo-menus-hotkey) label))
                                     (concat pad label pad)))
                                 items hotkeys)))
         (line (concat text (make-string (max 0 (- (frame-width parent) (string-width text))) ?\s)))
         (level (turbo-menus--make-level 'bar (list line) items 0 0 spans (frame-native-width parent))))
    (setf (turbo-menus--level-hotkeys level)
          (cl-mapcar (lambda (it pos) (and pos (downcase (aref (plist-get it :label) pos))))
                     items hotkeys))
    level))

(defun turbo-menus--bar-hotkey (char)
  "Open the top-level menu whose hotkey is CHAR; return nil."
  (when-let* ((idx (cl-position (downcase char) (turbo-menus--level-hotkeys turbo-menus--bar))))
    (when (turbo-menus--selectable-p (nth idx (turbo-menus--level-items turbo-menus--bar)))
      (turbo-menus--bar-select idx t)))
  nil)

(defun turbo-menus--top-items (keymap)
  (let* ((items (turbo-menus--items-of keymap))
         (final (and (boundp 'menu-bar-final-items) menu-bar-final-items)))
    (append (seq-remove (lambda (it) (memq (plist-get it :event) final)) items)
            (delq nil (mapcar (lambda (ev) (seq-find (lambda (it) (eq (plist-get it :event) ev)) items))
                              final)))))

;;;###autoload
(defun turbo-menus-open (&optional keymap)
  "Open a terminal-style drop-down menu bar built from KEYMAP in child frames.
KEYMAP defaults to the current menu bar. This only works for GUI mode."
  (interactive)
  (let ((use-file-dialog nil))
    (unless (display-graphic-p) (user-error "turbo-menus needs a graphical frame"))
    (run-hooks 'menu-bar-update-hook)
    (turbo-menus--sync-faces)
    (let ((result (turbo-menus--modal keymap)))
      (when (eq (car-safe result) 'run)
        (turbo-menus--call (nth 1 result) (nth 2 result))))))

(defun turbo-menus--modal (keymap)
  "Run the menu loop for KEYMAP and return its result.
All frames and the dynamic state are gone again when this returns."
  (let* ((turbo-menus--parent (let ((f (selected-frame)))
				(while (frame-parent f) (setq f (frame-parent f)))
				f))
         (turbo-menus--keys-cache (make-hash-table :test 'eq))
         (turbo-menus--bar nil)
         (turbo-menus--stack nil)
         (items (turbo-menus--top-items (or keymap (menu-bar-keymap)))))
    (when items
      (unwind-protect
          (progn
            (select-frame-set-input-focus turbo-menus--parent)
            (setq turbo-menus--bar (turbo-menus--bar-level items))
            (turbo-menus--bar-select 0 t)
            (track-mouse (turbo-menus--loop)))
        (mapc #'turbo-menus--delete-level turbo-menus--stack)
        (when turbo-menus--bar (turbo-menus--delete-level turbo-menus--bar))))))

(provide 'turbo-menus)

;;; turbo-menus.el ends here
