# modeline.el 

# Commentary:

A small mode-line built directly out of stock Emacs mode-line machinery (`format-mode-line',
`mode-line-modes', `vc-mode', nerd-icons). Each segment is a plain function re-evaluated on every
redisplay via `:eval'. Theme-conditional rendering (the squared icon badge under the nano-like
theme) just checks the live theme state each time it runs instead of being patched in and out
when a theme (de)activates.

The result, `my-modeline-format', is an ordinary mode-line-format spec.
It works verbatim as either `mode-line-format' or `header-line-format':

  (setq-default mode-line-format my-modeline-format)     ; the default
  (setq-default header-line-format my-modeline-format)   ; or here instead

Mouse clicks need this too: Emacs's own mode-line constructs are usually
already dual-bound but a few, like `vc-mode''s click-to-menu
binding, only bind `mode-line'.  `my-modeline--render-dual' mirrors
whatever it finds onto both prefixes, and custom segments in this file
build their keymaps dual-bound from the start.

# Design principles

These principles are still a work in progress, but I am aiming for consistency across all of
Emacs.

1. Minimalism. Include only segments that are useful and avoid redundancy. For
instance, I don't include the display size indication because I have the scroll bars on, which
already give a visual indication. Likewise I have consolidated all major mode indicators into one
segment on the far left. Where possible I prefer a glyph for conciseness. An example is the
modified-file glyph.

2. Main vs dedicated buffers. Regular buffers produce a full mode-line and support the regular
Emacs notion of switching to the next one when clicking on their name. Dedicated buffers, which
are used for all sidecars like imenu-ilist, help buffers, compile buffers and any kind of status
popup, should have a reduced mode-line and right-click to quit rather than switch. I use the pin
icon to distinguish them.

3. Details on hover. Additional information should pop up when hovering over a segment, for
example the full path for a buffer name or the branch for the git segment.

4. Contextual click and right-click actions. There is a natural action for almost every
segment. For example, clicking on the mode segment brings up the major mode menu while clicking
on the flymake icon toggles the flymake diagnostics window.

5. Indicate status in realtime. If a segment is asynchronous like eglot or flymake, indicate
through color or additional glyphs when it's working in the background.

6. Indicate global status only in the active modeline. If there is more than one modeline active
due to a window split only show global segments like cpu usage or appointment reminders in the
active one to minimize redundant and distracting information.

![sample](../images/sample-modeline.png) > basic UX



# Code:
<!-- markdown-toc start - Don't edit this section. Run M-x markdown-toc-refresh-toc -->
**Table of Contents**

- [modeline.el ](#modelineel)
- [Commentary:](#commentary)
- [Design principles](#design-principles)
- [Code:](#code)
- [Customization](#customization)
  - [my-modeline--icon](#my-modeline--icon)
  - [my-modeline-icon-safe](#my-modeline-icon-safe)
- [Powerline-style file-type badge](#powerline-style-file-type-badge)
  - [my-modeline--alpha-match](#my-modeline--alpha-match)
  - [my-modeline--sync-file-icon-face](#my-modeline--sync-file-icon-face)
  - [my-modeline--file-type-label](#my-modeline--file-type-label)
  - [my-modeline--file-type-icon](#my-modeline--file-type-icon)
  - [my-modeline--file-type-divider](#my-modeline--file-type-divider)
  - [my-modeline--buffer-icon](#my-modeline--buffer-icon)
- [Modified/read-only state icon](#modifiedread-only-state-icon)
  - [my-modeline--buffer-state-icon](#my-modeline--buffer-state-icon)
- [Mode-line / header-line dual-prefix mouse bindings](#mode-line--header-line-dual-prefix-mouse-bindings)
  - [my-modeline-mouse-map](#my-modeline-mouse-map)
  - [my-modeline--dualize-keymap](#my-modeline--dualize-keymap)
  - [my-modeline--dualize-local-maps](#my-modeline--dualize-local-maps)
  - [my-modeline--render-dual](#my-modeline--render-dual)
  - [my-modeline--first-property](#my-modeline--first-property)
- [Dedicated windows](#dedicated-windows)
  - [my-modeline--dedicated-window-entry](#my-modeline--dedicated-window-entry)
  - [my-modeline--dedicated-window-p](#my-modeline--dedicated-window-p)
  - [my-modeline-close-dedicated-window](#my-modeline-close-dedicated-window)
- [Segments](#segments)
  - [my-modeline--icon-badge](#my-modeline--icon-badge)
  - [my-modeline--buffer-name-spec](#my-modeline--buffer-name-spec)
  - [my-modeline--buffer-id](#my-modeline--buffer-id)
  - [my-modeline-segment-buffer-info](#my-modeline-segment-buffer-info)
  - [my-modeline-segment-remote-host](#my-modeline-segment-remote-host)
  - [my-modeline--scroll-percent](#my-modeline--scroll-percent)
  - [my-modeline--position-face](#my-modeline--position-face)
  - [my-modeline-segment-position](#my-modeline-segment-position)
  - [my-modeline-segment-misc-info](#my-modeline-segment-misc-info)
  - [my-modeline-segment-eglot](#my-modeline-segment-eglot)
- [Busy ghostel terminals](#busy-ghostel-terminals)
  - [my-modeline-keyboard-icon](#my-modeline-keyboard-icon)
  - [my-modeline-busy-icon](#my-modeline-busy-icon)
  - [my-modeline--busy-frame-icon](#my-modeline--busy-frame-icon)
  - [my-modeline--busy-advance](#my-modeline--busy-advance)
  - [my-modeline--ghostel-buffers-where](#my-modeline--ghostel-buffers-where)
  - [my-modeline--view-owning-buffer](#my-modeline--view-owning-buffer)
  - [my-modeline-switch-to-waiting-terminal](#my-modeline-switch-to-waiting-terminal)
  - [my-modeline-segment-ghostel-busy](#my-modeline-segment-ghostel-busy)
  - [my-modeline--refresh-tabs-and-modeline](#my-modeline--refresh-tabs-and-modeline)
  - [my-modeline--erc-channel-live-p](#my-modeline--erc-channel-live-p)
  - [my-modeline-segment-erc-live](#my-modeline-segment-erc-live)
  - [my-modeline-segment-modes](#my-modeline-segment-modes)
  - [my-modeline--vcs-state](#my-modeline--vcs-state)
- [VCS state faces](#vcs-state-faces)
  - [my-modeline--refresh-vcs-faces](#my-modeline--refresh-vcs-faces)
  - [my-modeline--vcs-face](#my-modeline--vcs-face)
  - [my-modeline--vcs-icon](#my-modeline--vcs-icon)
  - [my-modeline--vcs-branch-name](#my-modeline--vcs-branch-name)
  - [my-modeline-vcs-toggle-collapsed](#my-modeline-vcs-toggle-collapsed)
  - [my-modeline-segment-vcs](#my-modeline-segment-vcs)
- [System CPU usage](#system-cpu-usage)
  - [my-modeline--cpu-set](#my-modeline--cpu-set)
  - [my-modeline--cpu-iostat-filter](#my-modeline--cpu-iostat-filter)
  - [my-modeline--cpu-proc-stat-sample](#my-modeline--cpu-proc-stat-sample)
  - [my-modeline--start-cpu-sampling-timer](#my-modeline--start-cpu-sampling-timer)
  - [my-modeline--cpu-color](#my-modeline--cpu-color)
  - [my-modeline--cpu-background](#my-modeline--cpu-background)
  - [my-modeline-segment-cpu](#my-modeline-segment-cpu)
- [Right alignment](#right-alignment)
  - [my-modeline--right-align](#my-modeline--right-align)
- [Dedicated windows' reduced mode-line](#dedicated-windows-reduced-mode-line)
  - [my-modeline--pin-icon](#my-modeline--pin-icon)
  - [my-modeline--dedicated-label](#my-modeline--dedicated-label)
  - [my-modeline--dedicated-help](#my-modeline--dedicated-help)
  - [my-modeline--propertize-missing](#my-modeline--propertize-missing)
  - [my-modeline-dedicated-line](#my-modeline-dedicated-line)
  - [my-modeline--dedicated-render](#my-modeline--dedicated-render)
- [Assembly](#assembly)
  - [my-modeline--eval-segments](#my-modeline--eval-segments)
  - [my-modeline--sync-frame-box](#my-modeline--sync-frame-box)
  - [my-modeline--render](#my-modeline--render)
  - [tab-plus-mode-line-view-toggle-collapsed](#tab-plus-mode-line-view-toggle-collapsed)
  - [tab-plus-view-segment](#tab-plus-view-segment)
  - [my-flymake-toggle-buffer-diagnostics](#my-flymake-toggle-buffer-diagnostics)
  - [my-flymake--refresh-pill-faces](#my-flymake--refresh-pill-faces)
  - [my-flymake--pill-svg-source](#my-flymake--pill-svg-source)
  - [my-flymake--pill-svg](#my-flymake--pill-svg)
  - [my-flymake--pill](#my-flymake--pill)
  - [my-flymake--icon-chunk](#my-flymake--icon-chunk)
  - [my-flymake--pillify](#my-flymake--pillify)
  - [my-flymake--add-background](#my-flymake--add-background)
  - [my-flymake-segment](#my-flymake-segment)
- [Zoom slider](#zoom-slider)
  - [my-modeline-zoom-in](#my-modeline-zoom-in)
  - [my-modeline-zoom-out](#my-modeline-zoom-out)
  - [my-modeline-zoom-show-slider](#my-modeline-zoom-show-slider)
  - [my-modeline-zoom-show-icon](#my-modeline-zoom-show-icon)
  - [my-modeline--sync-zoom-faces](#my-modeline--sync-zoom-faces)
  - [my-modeline--zoom-frac](#my-modeline--zoom-frac)
  - [my-modeline--zoom-amount-at-x](#my-modeline--zoom-amount-at-x)
  - [my-modeline--zoom-absolute-x](#my-modeline--zoom-absolute-x)
  - [my-modeline-zoom-mouse](#my-modeline-zoom-mouse)
  - [my-modeline--zoom-bar](#my-modeline--zoom-bar)
  - [my-modeline--zoom-icon](#my-modeline--zoom-icon)
  - [my-modeline-segment-zoom](#my-modeline-segment-zoom)
  - [my-modeline-switch-to-header](#my-modeline-switch-to-header)
- [modeline.el ends here](#modelineel-ends-here)

<!-- markdown-toc end -->

```
(require 'nerd-icons nil t)
(require 'tab-line)
(require 'xml)
(require 'color)
```

Modeline loads before tab-plus but needs to reference a few functions.
```
(declare-function tab-plus-view-name "tab-plus")
(declare-function tab-plus-get-current-view "tab-plus")
(declare-function tab-plus-num-views "tab-plus")
(declare-function tab-plus-view-buffers "tab-plus")
(declare-function tab-plus-switch-view-by-name "tab-plus")
(defvar tab-plus-views)
```

eglot's own menu keymaps, reused as-is for the rocket-icon segment's
clicks (see `my-modeline-segment-eglot'); declared here only to quiet
the byte-compiler, since eglot is loaded lazily and these aren't defined
until it is -- by which point `bound-and-true-p eglot--managed-mode'
being non-nil already guarantees they exist.
```
(defvar eglot-menu)
(defvar eglot-server-menu)
```

Same story for the other lazily-loaded libraries referenced below.
```
(defvar flymake-mode-line-counters)
(declare-function flymake--diagnostics-buffer-name "flymake")
(declare-function flymake-show-buffer-diagnostics "flymake")
(declare-function flymake-running-backends "flymake")
(declare-function flymake-reporting-backends "flymake")
(defvar text-scale-mode-amount)
(declare-function eglot-current-server "eglot")
(declare-function eglot-project-nickname "eglot")
(declare-function jsonrpc-continuation-count "jsonrpc")
(declare-function jsonrpc-last-error "jsonrpc")
```

# Customization

```
(defgroup my-modeline nil
  "Native mode-line built from stock Emacs mode-line machinery."
  :group 'mode-line)

(defcustom my-modeline-icon t
  "Whether to show a file/major-mode icon in the buffer-info segment."
  :type 'boolean
  :group 'my-modeline)

(defcustom my-modeline-position-format "L%l:%c"
  "`format-mode-line' spec used for the buffer position segment."
  :type 'string
  :group 'my-modeline)

(defcustom my-modeline-flymake-pills nil
  "Whether to draw flymake error/warning/note counts as colored pills.
When nil, the counts are shown as plain text in flymake's own faces."
  :type 'boolean
  :group 'my-modeline)

(defvar my-modeline-icon-font-family
  (if (boundp 'my-default-fixed-pitch-font)
      my-default-fixed-pitch-font
    (and (boundp 'nerd-icons-font-family) nerd-icons-font-family))
  "Font family explicitly requested for every icon glyph this file draws.")
```

## my-modeline--icon
>Call FN, a nerd-icons icon function (e.g. `nerd-icons-octicon'), with ARGS.
This lets me set the `my-modeline-icon-font-family' around the call.

```
(defun my-modeline--icon (fn &rest args)
  "Call FN, a nerd-icons icon function (e.g. `nerd-icons-octicon'), with ARGS.
This lets me set the `my-modeline-icon-font-family' around the call."
  (let ((nerd-icons-font-family (or my-modeline-icon-font-family nerd-icons-font-family)))
    (apply fn args)))
```

## my-modeline-icon-safe
>Wrap `my-modeline--icon' for FN and ARGS and swallow errors.
Like `my-modeline--icon', but nil instead of an error when FN isn't a
bound function (e.g. its icon set's package isn't installed) or the
call itself errors (e.g. a renamed/missing glyph name) -- every
icon-drawing segment in this file guards its nerd-icons calls this
way, so a missing icon set can never break the mode-line.

```
(defun my-modeline-icon-safe (fn &rest args)
  "Wrap `my-modeline--icon' for FN and ARGS and swallow errors.
Like `my-modeline--icon', but nil instead of an error when FN isn't a
bound function (e.g. its icon set's package isn't installed) or the
call itself errors (e.g. a renamed/missing glyph name) -- every
icon-drawing segment in this file guards its nerd-icons calls this
way, so a missing icon set can never break the mode-line."
  (and (fboundp fn) (ignore-errors (apply #'my-modeline--icon fn args))))
```

# Powerline-style file-type badge

A flat-colored chip -- icon, then a short file-extension label, both on
`my-modeline-file-icon-face' -- capped by a solid divider glyph
(`nf-pl-left_hard_divider') that fades the chip's background back into
the plain mode-line, powerline-style. Text stays normal-sized throughout;
no enlarging, no line-height juggling.

```
(defface my-modeline-file-icon-face
  '((t :foreground "white" :background "gray60" :family "DejaVuSansM Nerd Font Propo" ))
  "Background face for the powerline-style file-type badge.
Its `:background' is kept in sync with the active modus theme's `cursor'
palette color by `my-modeline--sync-file-icon-face' whenever
`modus-themes' is available. The \"gray60\" here is only the fallback
otherwise.")

(defface my-modeline-file-icon-divider-face
  '((t :foreground "gray60"))
  "Foreground-only face for the divider glyph capping the file-type badge.
Kept in sync with `my-modeline-file-icon-face''s `:background' by
`my-modeline--sync-file-icon-face'.  (A raw color plist can't be passed
as nerd-icons' `:face' argument: nerd-icons puts it straight into an
`:inherit' slot, which only accepts a face symbol -- hence syncing real
named faces instead of computing an ad hoc one per call.)")
```

## my-modeline--alpha-match
>COLOR as it appears when drawn as a background under `alpha-background'.
Glyph foregrounds are always opaque on the NS port while face backgrounds
are blended, so a glyph meant to blend into a background chip of COLOR is
pre-blended with the default background to match.

```
(defun my-modeline--alpha-match (color)
  "COLOR as it appears when drawn as a background under `alpha-background'.
Glyph foregrounds are always opaque on the NS port while face backgrounds
are blended, so a glyph meant to blend into a background chip of COLOR is
pre-blended with the default background to match."
  (let* ((a (frame-parameter nil 'alpha-background))
         (a (cond ((not (numberp a)) 1.0) ((> a 1) (/ a 100.0)) (t a)))
         (bg (face-background 'default nil t))
         (c (color-name-to-rgb color))
         (d (and (stringp bg) (color-name-to-rgb bg))))
    (if (and (bound-and-true-p my-alpha-blend) c d (< a 1.0))
        (apply #'color-rgb-to-hex
               (append (seq-mapn (lambda (x y) (+ (* a x) (* (- 1 a) y))) c d) '(2)))
      color)))
```

## my-modeline--sync-file-icon-face
>Refresh `my-modeline-file-icon-face' and `my-modeline-file-icon-divider-face'.
Use the active modus theme's `cursor' palette color, when `modus-themes'
is available. A no-op otherwise, leaving each face's own static
`:background'/`:foreground'. Called fresh on every render -- like every
other segment in this file -- instead of hooked to theme-change events, so
it can't go stale.

```
(defun my-modeline--sync-file-icon-face ()
  "Refresh `my-modeline-file-icon-face' and `my-modeline-file-icon-divider-face'.
Use the active modus theme's `cursor' palette color, when `modus-themes'
is available. A no-op otherwise, leaving each face's own static
`:background'/`:foreground'. Called fresh on every render -- like every
other segment in this file -- instead of hooked to theme-change events, so
it can't go stale."
  (when (fboundp 'modus-themes-get-color-value)
    (let ((bg (modus-themes-get-color-value 'cursor))
	  (fg (modus-themes-get-color-value 'bg-main)))
      (when (stringp bg)
        (set-face-attribute 'my-modeline-file-icon-face nil :background bg :foreground fg)
        (set-face-attribute 'my-modeline-file-icon-divider-face nil
                            :foreground (my-modeline--alpha-match bg))))))

(defvar my-modeline-wellknown-buffers '((lisp-interaction-mode . "ELISP") (dired-mode . "DIRED"))
  "A map for translating well known buffers to a special name.")
```

## my-modeline--file-type-label
>A short, upcased label for the current buffer's file type.
Its file extension when visiting a file, or the first few letters of
`mode-name' otherwise.

```
(defun my-modeline--file-type-label ()
  "A short, upcased label for the current buffer's file type.
Its file extension when visiting a file, or the first few letters of
`mode-name' otherwise."
  (let* ((mode (or (cdr (assoc major-mode my-modeline-wellknown-buffers)) (format-mode-line mode-name)))
	 (shortmode (upcase (substring mode 0 (min 9 (length mode))))))

    (if buffer-file-name
	(let ((ext (file-name-extension buffer-file-name)))
          (or (and ext (upcase ext)) shortmode))
      shortmode)))
```

## my-modeline--file-type-icon
>Plain file/mode icon glyph, recolored to `my-modeline-file-icon-face'.

```
(defun my-modeline--file-type-icon ()
  "Plain file/mode icon glyph, recolored to `my-modeline-file-icon-face'."
  (if buffer-file-name
      (my-modeline-icon-safe #'nerd-icons-icon-for-file
                             (file-name-nondirectory buffer-file-name)
                             :face 'my-modeline-file-icon-face)
    (my-modeline-icon-safe #'nerd-icons-icon-for-mode major-mode
                           :face 'my-modeline-file-icon-face
			   )))
```

## my-modeline--file-type-divider
>Return a solid right-pointing divider glyph.
Uses `my-modeline-file-icon-divider-face' and caps off the
powerline-style file-type badge as it fades into the plain mode-line.

```
(defun my-modeline--file-type-divider ()
  "Return a solid right-pointing divider glyph.
Uses `my-modeline-file-icon-divider-face' and caps off the
powerline-style file-type badge as it fades into the plain mode-line."
  (my-modeline-icon-safe #'nerd-icons-powerline "nf-pl-left_hard_divider"
                         :face 'my-modeline-file-icon-divider-face))
```

## my-modeline--buffer-icon
>Powerline-style file-type badge: an icon and a short, up cased extension label.
This carries the same help text and keymap as the major mode name in
 `my-modeline-segment-modes', since the badge represents the mode too.

```
(defun my-modeline--buffer-icon ()
  "Powerline-style file-type badge: an icon and a short, up cased extension label.
This carries the same help text and keymap as the major mode name in
  `my-modeline-segment-modes', since the badge represents the mode too."
  (when my-modeline-icon
    (ignore-errors
      (my-modeline--sync-file-icon-face)
      (let* ((prefix (concat " " (or (my-modeline--file-type-icon) "") " "))
             (label (my-modeline--file-type-label))
             (chip (propertize (concat prefix label " ")
                               'face 'my-modeline-file-icon-face
                               'help-echo (format "%s\nmouse-1: Display major mode menu\nmouse-2: Show help for major mode\nmouse-3: Toggle minor modes"
                                                  (format-mode-line mode-name))
                               'local-map (my-modeline--dualize-keymap mode-line-major-mode-keymap))))
        (add-face-text-property (length prefix) (+ (length prefix) (length label))
                                '(:weight bold) nil chip)
        (concat chip (or (my-modeline--file-type-divider) ""))))))
```

# Modified/read-only state icon

```
(defface my-modeline-buffer-modified-face
  '((t :inherit (warning bold)))
  "Face for the modified-buffer icon in `my-modeline--buffer-state-icon'.
Based on warning bold.")
```

## my-modeline--buffer-state-icon
>Small icon noting whether the buffer is read-only or modified.

```
(defun my-modeline--buffer-state-icon ()
  "Small icon noting whether the buffer is read-only or modified."
  (when my-modeline-icon
    (cond (buffer-read-only
           (my-modeline-icon-safe #'nerd-icons-octicon "nf-oct-lock" :face 'nerd-icons-red))
          ((and buffer-file-name (buffer-modified-p))
           (my-modeline-icon-safe #'nerd-icons-mdicon "nf-md-content_save_edit"
                                  :face 'my-modeline-buffer-modified-face)))))
```

# Mode-line / header-line dual-prefix mouse bindings
This was done to allow experimenting with putting the modeline on the header.

## my-modeline-mouse-map
>Return a keymap for BINDINGS.
This is an alist of (MOUSE-EVENT . COMMAND), bound under both the
`mode-line' and `header-line' event prefixes, so it works regardless of
which one this modeline ends up displayed in.

```
(defun my-modeline-mouse-map (bindings)
  "Return a keymap for BINDINGS.
This is an alist of (MOUSE-EVENT . COMMAND), bound under both the
`mode-line' and `header-line' event prefixes, so it works regardless of
which one this modeline ends up displayed in."
  (let ((map (make-sparse-keymap)))
    (dolist (prefix '(mode-line header-line))
      (dolist (binding bindings)
        (define-key map (vector prefix (car binding)) (cdr binding))))
    map))
```

## my-modeline--dualize-keymap
>Return a fixe copy of the key MAP.
Mirrors the `mode-line'/`header-line' prefixed submap onto whichever of
the two prefixes it's missing.

```
(defun my-modeline--dualize-keymap (map)
  "Return a fixe copy of the key MAP.
Mirrors the `mode-line'/`header-line' prefixed submap onto whichever of
the two prefixes it's missing."
  (when (keymapp map)
    (let* ((new (copy-keymap map))
           (mode-sub (lookup-key map [mode-line]))
           (header-sub (lookup-key map [header-line])))
      (when (and (keymapp mode-sub) (not (keymapp (lookup-key new [header-line]))))
        (define-key new [header-line] mode-sub))
      (when (and (keymapp header-sub) (not (keymapp (lookup-key new [mode-line]))))
        (define-key new [mode-line] header-sub))
      new)))
```

## my-modeline--dualize-local-maps
>Copy STRING with every `local-map' text property dualized.

```
(defun my-modeline--dualize-local-maps (string)
  "Copy STRING with every `local-map' text property dualized."
  (let ((s (copy-sequence string))
        (pos 0)
        (len (length string)))
    (while (< pos len)
      (let* ((next (or (next-single-property-change pos 'local-map s) len))
             (map (get-text-property pos 'local-map s)))
        (when (keymapp map)
          (put-text-property pos next 'local-map (my-modeline--dualize-keymap map) s))
        (setq pos next)))
    s))
```

## my-modeline--render-dual
>Render CONSTRUCT, a `mode-line-format' construct.
Dualizes its mouse bindings (see `my-modeline--dualize-local-maps').

```
(defun my-modeline--render-dual (construct)
  "Render CONSTRUCT, a `mode-line-format' construct.
Dualizes its mouse bindings (see `my-modeline--dualize-local-maps')."
  (my-modeline--dualize-local-maps (format-mode-line construct)))
```

## my-modeline--first-property
>Find The first non-nil value of text property PROP anywhere in STRING.
Returns nil if it has none. Useful for lifting a click binding off of a stock
construct (e.g. `vc-mode') whose properties start a character or two in,
rather than at position 0.

```
(defun my-modeline--first-property (string prop)
  "Find The first non-nil value of text property PROP anywhere in STRING.
Returns nil if it has none. Useful for lifting a click binding off of a stock
construct (e.g. `vc-mode') whose properties start a character or two in,
rather than at position 0."
  (let ((pos (text-property-not-all 0 (length string) prop nil string)))
    (and pos (get-text-property pos prop string))))
```

# Dedicated windows

Buffers that only ever show up in their own disposable popup window (e.g.
flymake's diagnostics list) are better served by mouse-1 in the mode-line
closing that window than by the usual `mouse-select-window' -- there's
nothing else worth switching to it for. Add a major mode here (or a
derived-mode-p-style symbol) to opt it into that behavior.

```
(defcustom my-modeline-dedicated-window-modes
  '((flymake-diagnostics-buffer-mode . t) (messages-buffer-mode . nil)
    (emacs-lisp-compilation-mode . t) (help-mode . t) (occur-mode . t) (ilist-plus-major-mode . t))
  "Major modes whose buffers get a click-to-close mode-line/header-line.
Each entry is (MODE . KILL): KILL non-nil kills the buffer when the
window is closed, nil just closes the window.  KILL may also be a
function, called with the window to close instead of `quit-window'."
  :type '(alist :key-type symbol :value-type (choice boolean function))
  :group 'my-modeline)
```

## my-modeline--dedicated-window-entry
>The `my-modeline-dedicated-window-modes' entry matching the current buffer.

```
(defun my-modeline--dedicated-window-entry ()
  "The `my-modeline-dedicated-window-modes' entry matching the current buffer."
  (seq-find (lambda (entry) (derived-mode-p (car entry)))
            my-modeline-dedicated-window-modes))
```

## my-modeline--dedicated-window-p
>Predicate that determines if the current window is a dedicated window.

```
(defun my-modeline--dedicated-window-p ()
  "Predicate that determines if the current window is a dedicated window."
  (and (my-modeline--dedicated-window-entry) t))

(defvar quit-window-kill-buffer)        ; Emacs 31+; absent on 30
```

## my-modeline-close-dedicated-window
>Close the dedicated window after the click EVENT.
Kills its buffer too if the mode's entry in
`my-modeline-dedicated-window-modes' says so.

```
(defun my-modeline-close-dedicated-window (event)
  "Close the dedicated window after the click EVENT.
Kills its buffer too if the mode's entry in
`my-modeline-dedicated-window-modes' says so."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         ;; init.el sets this to t globally, which would kill every buffer.
         (quit-window-kill-buffer nil)
         (kill (with-current-buffer (window-buffer window)
                 (cdr (my-modeline--dedicated-window-entry)))))
    (if (functionp kill)
        (funcall kill window)
      (quit-window kill window))))

(defvar my-modeline-dedicated-window-map
  (my-modeline-mouse-map '((mouse-1 . my-modeline-close-dedicated-window))))
```

# Segments

## my-modeline--icon-badge
>Icon/state badge for the current buffer.
The powerline-style file-type badge from `my-modeline--buffer-icon' plus
a small modified/read-only indicator. Shared by the full mode-line's
buffer-info segment and the dedicated-window reduced one.

```
(defun my-modeline--icon-badge ()
  "Icon/state badge for the current buffer.
The powerline-style file-type badge from `my-modeline--buffer-icon' plus
a small modified/read-only indicator. Shared by the full mode-line's
buffer-info segment and the dedicated-window reduced one."
  (concat (my-modeline--buffer-icon) " " (my-modeline--buffer-state-icon) " "))
```

## my-modeline--buffer-name-spec
>Mode-line spec for the buffer name, minimum 12 columns wide.
Ghostel buffers drop their "*ghostel: " decoration (keeping any <N>
suffix), matching the tab names.

```
(defun my-modeline--buffer-name-spec ()
  "Mode-line spec for the buffer name, minimum 12 columns wide.
Ghostel buffers drop their \"*ghostel: \" decoration (keeping any <N>
suffix), matching the tab names."
  (if (and (derived-mode-p 'ghostel-mode)
           (string-match "\\`\\*ghostel: \\(.*\\)\\*\\(<[0-9]+>\\)?\\'" (buffer-name)))
      (let ((name (string-replace
                   "\u2003" " "
                   (concat (match-string 1 (buffer-name)) (match-string 2 (buffer-name))))))
        (string-pad (string-replace "%" "%%" name) 12))
    "%12b"))
```

## my-modeline--buffer-id
>Buffer name, styled like the stock `mode-line-buffer-identification'.
Rebuilt fresh on every call so the help text is accurate

```
(defun my-modeline--buffer-id ()
  "Buffer name, styled like the stock `mode-line-buffer-identification'.
Rebuilt fresh on every call so the help text is accurate"
  (if (my-modeline--dedicated-window-p)
      (propertize (my-modeline--buffer-name-spec)
                  'face 'mode-line-buffer-id
                  'help-echo "mouse-1: close the window"
                  'mouse-face 'my-modeline-dedicated-highlight
                  'local-map my-modeline-dedicated-window-map)
    (propertize (my-modeline--buffer-name-spec)
                'face 'mode-line-buffer-id
                'help-echo
                '(format "%s\nmouse-1: Previous buffer\nmouse-3: Next buffer"
                         (cond (buffer-file-name
                                (abbreviate-file-name buffer-file-name))
                               ((derived-mode-p 'ghostel-mode)
                                (abbreviate-file-name default-directory))
                               (t (buffer-name))))
                'mouse-face 'mode-line-highlight
                'local-map mode-line-buffer-identification-keymap)))
```

## my-modeline-segment-buffer-info
>Buffer icon/state badge, the ERC live circle if any, then the buffer name.
No extra pad on the left since the badge's own colored chip (see
`my-modeline--buffer-icon') already starts with a 1-space inset.

```
(defun my-modeline-segment-buffer-info ()
  "Buffer icon/state badge, the ERC live circle if any, then the buffer name.
No extra pad on the left since the badge's own colored chip (see
`my-modeline--buffer-icon') already starts with a 1-space inset."
  (concat (my-modeline--icon-badge)
          (when-let* ((live (my-modeline-segment-erc-live)))
            (concat live " "))
          (format-mode-line (my-modeline--buffer-id))))
```

## my-modeline-segment-remote-host
>The remote host name, when the buffer is visiting a TRAMP file.

```
(defun my-modeline-segment-remote-host ()
  "The remote host name, when the buffer is visiting a TRAMP file."
  (when-let* ((host (and default-directory (file-remote-p default-directory 'host))))
    (propertize (format " @%s " host) 'face 'mode-line-emphasis
                'help-echo "Remote host")))
```

## my-modeline--scroll-percent
>Return a scroll percentage string.
Window scroll percentage: "Top"/"All" at the ends of the buffer, or
a number with a trailing `%' in between. Computed directly from
`window-start'/`window-end'/`point-min'/`point-max' with enough
escaped % signs to work with multiple levels of evaluation.

```
(defun my-modeline--scroll-percent ()
  "Return a scroll percentage string.
Window scroll percentage: \"Top\"/\"All\" at the ends of the buffer, or
a number with a trailing `%' in between. Computed directly from
`window-start'/`window-end'/`point-min'/`point-max' with enough
escaped % signs to work with multiple levels of evaluation."

  (let ((top (point-min))
        (bot (point-max))
        (start (window-start))
        (end (window-end nil t)))
    (cond ((and (<= start top) (>= end bot)) "All")
          ((<= start top) "Top")
          (t (format "%d%%%%%%%%" (round (* 100.0 (/ (float (- start top))
                                                     (max 1 (- bot top))))))))))

(defvar my-modeline-show-percent nil "Set to t to add the scroll percentage segment or nil to not.")

(when (fboundp 'modus-themes-get-color-value)
  (defface my-modeline-position-face
    `((t :inherit mode-line
	 :weight semi-bold
	 :background ,(modus-themes-get-color-value 'bg-mode-line-emphasis t) ))

    "Face for `my-modeline-segment-position' in the selected window defined by the modus bg-mode-line-emphasis color. Only applied when the modeline is active."))
```

(set-face-attribute 'my-modeline-position-face nil :background "gray50")

```
(defface my-modeline-position-face-inactive
  '((t :inherit mode-line-inactive :weight semi-bold))
  "Face for `my-modeline-segment-position' in a non-selected window.
Unlike `my-modeline-position-face', `:background' is left unspecified so
the segment blends into the rest of the toned down modeline.")
```

## my-modeline--position-face
>Face to use for `my-modeline-segment-position'.
`my-modeline-position-face' when the window whose mode-line is being
 redisplayed is selected, or `my-modeline-position-face-inactive'
 otherwise.

```
(defun my-modeline--position-face ()
  "Face to use for `my-modeline-segment-position'.
`my-modeline-position-face' when the window whose mode-line is being
  redisplayed is selected, or `my-modeline-position-face-inactive'
  otherwise."
  (if (mode-line-window-selected-p)
      'my-modeline-position-face
    'my-modeline-position-face-inactive))
```

## my-modeline-segment-position
>Position segment definition.
Line/column position, per `my-modeline-position-format', followed by the
window scroll percentage and, when `size-indication-mode' is on, a
buffer size indication. This uses the same right-click menu (toggle
line/column/size display) stock `mode-line-position' has, see
`mode-line-column-line-number-mode-map'. The whole segment is boxed via
`my-modeline--position-face' to look slightly depressed. Nested
`:propertize' forms don't inherit an enclosing one's `face'.  Each
covers only the text it directly wraps. So `face ,face' is listed
explicitly in every one of them below, including the plain
leading/trailing spaces, rather than relying on a single outer wrapper.

```
(defun my-modeline-segment-position ()
  "Position segment definition.
Line/column position, per `my-modeline-position-format', followed by the
window scroll percentage and, when `size-indication-mode' is on, a
buffer size indication. This uses the same right-click menu (toggle
line/column/size display) stock `mode-line-position' has, see
`mode-line-column-line-number-mode-map'. The whole segment is boxed via
`my-modeline--position-face' to look slightly depressed. Nested
`:propertize' forms don't inherit an enclosing one's `face'.  Each
covers only the text it directly wraps. So `face ,face' is listed
explicitly in every one of them below, including the plain
leading/trailing spaces, rather than relying on a single outer wrapper."
  (let ((face (my-modeline--position-face)))
    (my-modeline--render-dual
     `((:propertize " " face ,face)
       (:propertize ,my-modeline-position-format
                    face ,face
                    local-map ,mode-line-column-line-number-mode-map
                    mouse-face mode-line-highlight
                    help-echo "Line number and Column number\nmouse-1: Display Line and Column Mode Menu")

       (my-modeline-show-percent
        ((:propertize " " face ,face)
         (:propertize (:eval (my-modeline--scroll-percent))
                      face ,face
                      local-map ,mode-line-column-line-number-mode-map
                      mouse-face mode-line-highlight
                      help-echo "Window Scroll Percentage\nmouse-1: Display Line and Column Mode Menu")))
       (size-indication-mode
        (:propertize " of %I"
                     face ,face
                     local-map ,mode-line-column-line-number-mode-map
                     mouse-face mode-line-highlight
                     help-echo "Size indication mode\nmouse-1: Display Line and Column Mode Menu"))
       (:propertize " " face ,face)))))

(defvar appt-mode-string)
```

## my-modeline-segment-misc-info
>Segment definition for miscellaneous info.
Whatever third-party packages (flycheck, etc.) publish via
`mode-line-misc-info', except eglot's own bracketed text indicator is
filtered out (non-destructively, via `remq'. since
`my-modeline-segment-eglot' replaces it with a colorized rocket icon
instead.
The appointment countdown (`appt-mode-string') is only shown in the
selected window.

```
(defun my-modeline-segment-misc-info ()
  "Segment definition for miscellaneous info.
Whatever third-party packages (flycheck, etc.) publish via
`mode-line-misc-info', except eglot's own bracketed text indicator is
filtered out (non-destructively, via `remq'. since
`my-modeline-segment-eglot' replaces it with a colorized rocket icon
instead.
The appointment countdown (`appt-mode-string') is only shown in the
selected window."
  (let ((appt-mode-string (and (mode-line-window-selected-p) appt-mode-string)))
    (my-modeline--render-dual
     (remq (assq 'eglot--managed-mode mode-line-misc-info) mode-line-misc-info))))
```

## my-modeline-segment-eglot
>Definition of the the eglot segment.
A rocket icon standing in for eglot's own bracketed text mode-line
 indicator, colored by connection health:
 `my-modeline-lsp-success' (green) once connected,
 `my-modeline-lsp-warning' while requests are pending or no project
 nickname is available yet, and `my-modeline-lsp-error' after a
 JSON-RPC error.

 Left click opens eglot's menu, right click its server-control submenu,
 exactly as they do on eglot's own indicator.

```
(defun my-modeline-segment-eglot ()
  "Definition of the the eglot segment.
A rocket icon standing in for eglot's own bracketed text mode-line
  indicator, colored by connection health:
  `my-modeline-lsp-success' (green) once connected,
  `my-modeline-lsp-warning' while requests are pending or no project
  nickname is available yet, and `my-modeline-lsp-error' after a
  JSON-RPC error.

  Left click opens eglot's menu, right click its server-control submenu,
  exactly as they do on eglot's own indicator."

  (when (bound-and-true-p eglot--managed-mode)
    (let* ((server (eglot-current-server))
           (nick (and server (eglot-project-nickname server)))
           (pending (and server (jsonrpc-continuation-count server)))
           (last-error (and server (jsonrpc-last-error server)))
           (face (cond (last-error 'my-modeline-lsp-error)
                       ((and pending (> pending 0)) 'my-modeline-lsp-warning)
                       (nick 'my-modeline-lsp-success)
                       (t 'my-modeline-lsp-warning)))
           (icon (my-modeline-icon-safe #'nerd-icons-octicon "nf-oct-rocket" :face face)))
      (when icon
        (propertize icon
                    'help-echo (format "Eglot connected [%s]\nmouse-1: Display minor mode menu\nmouse-3: LSP server control menu"
                                       (or nick ""))
                    'mouse-face 'mode-line-highlight
                    'local-map (my-modeline-mouse-map
                                (list (cons 'mouse-1 eglot-menu)
                                      (cons 'mouse-3 eglot-server-menu))))))))
```

# Busy ghostel terminals

```
(defvar ghostel--command-running)
(defvar ghostel-command-start-functions)
(defvar ghostel-command-finish-functions)
(defvar my-ghostel-input-needed)
```

## my-modeline-keyboard-icon
>Keyboard glyph for terminals waiting on input; plain ⌨ without nerd-icons.

```
(defun my-modeline-keyboard-icon ()
  "Keyboard glyph for terminals waiting on input; plain ⌨ without nerd-icons."
  (or (my-modeline-icon-safe #'nerd-icons-mdicon "nf-md-keyboard_outline" :height 1.2)
      "⌨"))
```

## my-modeline-busy-icon
>Spinner glyph for busy terminals; plain ⟳ without nerd-icons.

```
(defun my-modeline-busy-icon ()
  "Spinner glyph for busy terminals; plain ⟳ without nerd-icons."
  (or (my-modeline-icon-safe #'nerd-icons-faicon "nf-fa-spinner")
      "⟳"))

(defvar my-modeline--busy-frame 0
  "Index of the current busy-spinner animation frame.")

(defconst my-modeline--busy-frames
  '(("nf-md-circle_slice_1" . "◔") ("nf-md-circle_slice_2" . "◔")
    ("nf-md-circle_slice_3" . "◑") ("nf-md-circle_slice_4" . "◑")
    ("nf-md-circle_slice_5" . "◕") ("nf-md-circle_slice_6" . "◕")
    ("nf-md-circle_slice_7" . "●") ("nf-md-circle_slice_8" . "●"))
  "Spinner frames as (NERD-ICON-NAME . PLAIN-FALLBACK).")
```

## my-modeline--busy-frame-icon
>Current frame of the animated busy spinner.

```
(defun my-modeline--busy-frame-icon ()
  "Current frame of the animated busy spinner."
  (let ((frame (nth (mod my-modeline--busy-frame (length my-modeline--busy-frames))
                    my-modeline--busy-frames)))
    (or (my-modeline-icon-safe #'nerd-icons-mdicon (car frame))
        (cdr frame))))
```

## my-modeline--busy-advance
>Step the spinner one frame while any ghostel terminal is busy.
Driven by the CPU sampler so no extra timer is needed.

```
(defun my-modeline--busy-advance ()
  "Step the spinner one frame while any ghostel terminal is busy.
Driven by the CPU sampler so no extra timer is needed."
  (if (my-modeline--ghostel-buffers-where 'ghostel--command-running)
      (progn (setq my-modeline--busy-frame (1+ my-modeline--busy-frame))
             (force-mode-line-update t))
    (setq my-modeline--busy-frame 0)))
```

## my-modeline--ghostel-buffers-where
>Live ghostel buffers in which buffer-local VAR is non-nil.

```
(defun my-modeline--ghostel-buffers-where (var)
  "Live ghostel buffers in which buffer-local VAR is non-nil."
  (seq-filter (lambda (buf)
                (and (eq (buffer-local-value 'major-mode buf) 'ghostel-mode)
                     (buffer-local-value var buf)))
              (buffer-list)))
```

## my-modeline--view-owning-buffer
>Return the tab-plus view containing BUFFER, preferring the current view.

```
(defun my-modeline--view-owning-buffer (buffer)
  "Return the tab-plus view containing BUFFER, preferring the current view."
  (let ((current (tab-plus-get-current-view)))
    (if (memq buffer (tab-plus-view-buffers current))
        current
      (seq-find (lambda (view) (memq buffer (tab-plus-view-buffers view)))
                tab-plus-views))))
```

## my-modeline-switch-to-waiting-terminal
>Switch to a ghostel terminal on the EVENT's window.
Prefer terminals waiting for input, else busy ones.  Prompt for which if
there are more than one.  Switch to the tab-plus view the terminal
belongs to first.

```
(defun my-modeline-switch-to-waiting-terminal (event)
  "Switch to a ghostel terminal on the EVENT's window.
Prefer terminals waiting for input, else busy ones.  Prompt for which if
there are more than one.  Switch to the tab-plus view the terminal
belongs to first."
  (interactive "e")
  (let ((waiting (or (my-modeline--ghostel-buffers-where 'my-ghostel-input-needed)
                     (my-modeline--ghostel-buffers-where 'ghostel--command-running))))
    (when waiting
      (let ((window (posn-window (event-start event)))
            (buffer (if (cdr waiting)
                        (get-buffer (completing-read "Terminal: " (mapcar #'buffer-name waiting) nil t))
                      (car waiting))))
        (when (window-live-p window) (select-window window))
        (let* ((view (and (fboundp 'tab-plus-get-current-view)
                          (my-modeline--view-owning-buffer buffer)))
               (switched (and view (not (eq view (tab-plus-get-current-view))))))
          (when switched
            (tab-plus-switch-view-by-name (tab-plus-view-name view)))
          (if-let* ((win (and switched (get-buffer-window buffer))))
              (select-window win)
            (switch-to-buffer buffer)))))))

(defvar my-modeline-ghostel-waiting-map
  (my-modeline-mouse-map '((mouse-1 . my-modeline-switch-to-waiting-terminal))))
```

## my-modeline-segment-ghostel-busy
>Define the ghostel segment.
A keyboard while any ghostel terminal waits for input, else a
spinner while any is running a command (per its OSC 133 shell
integration). The tooltip lists the matching buffers.
Only shown in the selected window.

```
(defun my-modeline-segment-ghostel-busy ()
  "Define the ghostel segment.
A keyboard while any ghostel terminal waits for input, else a
spinner while any is running a command (per its OSC 133 shell
integration). The tooltip lists the matching buffers.
Only shown in the selected window."
  (let ((waiting (my-modeline--ghostel-buffers-where 'my-ghostel-input-needed))
        (busy (my-modeline--ghostel-buffers-where 'ghostel--command-running)))
    (when (and (mode-line-window-selected-p) (or waiting busy))
      (propertize (if waiting (my-modeline-keyboard-icon) (my-modeline--busy-frame-icon))
                  'local-map my-modeline-ghostel-waiting-map
                  'help-echo (mapconcat
                              #'identity
                              (delq nil
                                    (list (and waiting
                                               (concat "Terminals waiting for input (mouse-1: switch):\n"
                                                       (mapconcat #'buffer-name waiting "\n")))
                                          (and busy
                                               (concat "Busy terminals" (unless waiting " (mouse-1: switch)") ":\n"
                                                       (mapconcat #'buffer-name busy "\n")))))
                              "\n\n")
                  'mouse-face 'mode-line-highlight))))
```

## my-modeline--refresh-tabs-and-modeline
>A one time refresh for ghostel when it transitions state.

Redisplay doesn't happen when a terminal finishes in a hidden buffer, and the
finish hook runs before ghostel clears `ghostel--command-running', so refresh
the mode line and the tabs (which also show busy state) on a zero-delay timer.
```
(defun my-modeline--refresh-tabs-and-modeline (&rest _)
  "A one time refresh for ghostel when it transitions state."
  (run-at-time 0 nil (lambda ()
                       (force-mode-line-update t)
                       (tab-line-force-update t))))

(with-eval-after-load 'ghostel
  (add-hook 'ghostel-command-start-functions #'my-modeline--refresh-tabs-and-modeline)
  (add-hook 'ghostel-command-finish-functions #'my-modeline--refresh-tabs-and-modeline))

(defvar erc-server-connected)
(defvar erc-channel-users)
(declare-function erc-server-process-alive "erc-backend")
(declare-function erc-default-target "erc")
(declare-function erc-channel-p "erc")
```

## my-modeline--erc-channel-live-p
>Non-nil if the current ERC buffer is a connected, joined channel.

```
(defun my-modeline--erc-channel-live-p ()
  "Non-nil if the current ERC buffer is a connected, joined channel."
  (and (erc-server-process-alive)
       erc-server-connected
       (hash-table-p erc-channel-users)
       (> (hash-table-count erc-channel-users) 0)))
```

## my-modeline-segment-erc-live
>Circle glyph showing whether this ERC channel is live.
Green (`success') when connected and joined, red (`error') otherwise.
Only shown in ERC channel buffers.

```
(defun my-modeline-segment-erc-live ()
  "Circle glyph showing whether this ERC channel is live.
Green (`success') when connected and joined, red (`error') otherwise.
Only shown in ERC channel buffers."
  (when (and (derived-mode-p 'erc-mode)
             (erc-channel-p (erc-default-target)))
    (let ((live (my-modeline--erc-channel-live-p)))
      (propertize (or (my-modeline-icon-safe #'nerd-icons-mdicon "nf-md-circle") "●")
                  'face (if live 'success 'error)
                  'mouse-face 'mode-line-highlight
                  'help-echo (if live
                                 "ERC channel is live: connected and joined"
                               "ERC channel is not live: disconnected, parted or kicked")))))
```

## my-modeline-segment-modes
>Definition for the Emacs mode segment.
Major mode name and `mode-line-process', deliberately without the
`minor-mode-alist' text stock `mode-line-modes' also shows.

Right click on the major mode name already pops up the minor-mode
toggle menu (see `mode-line-major-mode-keymap'). So there's no need to
list them inline too.

```
(defun my-modeline-segment-modes ()
  "Definition for the Emacs mode segment.
Major mode name and `mode-line-process', deliberately without the
`minor-mode-alist' text stock `mode-line-modes' also shows.

 Right click on the major mode name already pops up the minor-mode
 toggle menu (see `mode-line-major-mode-keymap'). So there's no need to
 list them inline too."

  (my-modeline--render-dual
   `((:propertize ("" mode-name)
                  help-echo "Major mode\nmouse-1: Display major mode menu\nmouse-2: Show help for major mode\nmouse-3: Toggle minor modes"
                  mouse-face mode-line-highlight
                  local-map ,mode-line-major-mode-keymap)
     ("" mode-line-process))))
```

## my-modeline--vcs-state
>Return back the `vc-state' value for the current buffer.
nil will be returned if it isn't vc backed.

```
(defun my-modeline--vcs-state ()
  "Return back the `vc-state' value for the current buffer.
nil will be returned if it isn't vc backed."
  (and buffer-file-name
       (let ((backend (vc-backend buffer-file-name)))
         (and backend (vc-state buffer-file-name backend)))))
```

# VCS state faces

Faces for `success'/`warning'/`error'. Mostly separate to change the color. This config's
modus-derived themes (folio, nano-like, ...) don't color plain `success' at all, so
`my-modeline--refresh-vcs-faces' instead pulls a real green/the `warning'/`modeline-err' palette
slots into these faces, so a clean repository still reads as green under them.

```
(defface my-modeline-vcs-info
  '((t :inherit success :foreground "ForestGreen"))
  "Face for an up-to-date or otherwise neutral/in-progress VCS state.
E.g. edited, a merge in progress).")

(defface my-modeline-vcs-warning
  '((t :inherit warning))
  "Face for a VCS state that will need attention soon, e.g. an incoming pull.")

(defface my-modeline-vcs-urgent
  '((t :inherit error))
  "Face for a VCS state that needs attention now, e.g. a conflict.")

(defface my-modeline-vcs-default
  '((t :inherit (my-modeline-vcs-info bold)))
  "Default face for a VCS state not otherwise called out above.")
```

The eglot rocket-icon segment (`my-modeline-segment-eglot') below reuses
this same green/warning/urgent palette, just under its own face names:
`my-modeline-lsp-success' etc., So both segments read consistently and neither
needs its own palette-refresh logic.
```
(defface my-modeline-lsp-success
  '((t :inherit my-modeline-vcs-info))
  "Face for a healthy eglot/LSP connection.")

(defface my-modeline-lsp-warning
  '((t :inherit my-modeline-vcs-warning))
  "Face for an eglot/LSP connection with requests pending.
Also used when none is established yet.")

(defface my-modeline-lsp-error
  '((t :inherit my-modeline-vcs-urgent))
  "Face for an eglot/LSP connection that hit a JSON-RPC error.")
```

## my-modeline--refresh-vcs-faces
>Seup `my-modeline-vcs-info'/`-warning'/`-urgent''s colors.
Pulls from the active modus-themes palette's
`green'/`warning'/`modeline-err' slots. since this config's
modus-derived themes don't color plain `success' directly use green. A
no-op when modus-themes isn't loaded, or the current theme isn't one of
its derivatives.

```
(defun my-modeline--refresh-vcs-faces (&rest _)
  "Seup `my-modeline-vcs-info'/`-warning'/`-urgent''s colors.
Pulls from the active modus-themes palette's
`green'/`warning'/`modeline-err' slots. since this config's
modus-derived themes don't color plain `success' directly use green. A
no-op when modus-themes isn't loaded, or the current theme isn't one of
its derivatives."
  (when (fboundp 'modus-themes-get-color-value)
    (dolist (spec '((my-modeline-vcs-info . green)
                    (my-modeline-vcs-warning . warning)
                    (my-modeline-vcs-urgent . modeline-err)))
      (let ((color (modus-themes-get-color-value (cdr spec) t)))
        (unless (eq color 'unspecified)
          (set-face-attribute (car spec) nil :foreground color))))))

(add-hook 'enable-theme-functions #'my-modeline--refresh-vcs-faces)
(my-modeline--refresh-vcs-faces)
```

## my-modeline--vcs-face
>Return the face for the given vc STATE to use in the segment.
Using the faces above: `my-modeline-vcs-default' for a
neutral/in-progress state, bold `my-modeline-vcs-warning' for a pending
pull, and bold `my-modeline-vcs-urgent' for something that needs
attention (removed, conflict, unregistered).

```
(defun my-modeline--vcs-face (state)
  "Return the face for the given vc STATE to use in the segment.
Using the faces above: `my-modeline-vcs-default' for a
neutral/in-progress state, bold `my-modeline-vcs-warning' for a pending
pull, and bold `my-modeline-vcs-urgent' for something that needs
attention (removed, conflict, unregistered)."
  (cond ((eq state 'needs-update) '(my-modeline-vcs-warning bold))
        ((memq state '(removed conflict unregistered)) '(my-modeline-vcs-urgent bold))
        (t 'my-modeline-vcs-default)))
```

## my-modeline--vcs-icon
>Return standard git icons for STATE, colored with FACE.
A compare/merge/pull-request/branch glyph depending on STATE. An alert
triangle instead, for a state that needs attention.

```
(defun my-modeline--vcs-icon (state face)
  "Return standard git icons for STATE, colored with FACE.
A compare/merge/pull-request/branch glyph depending on STATE. An alert
triangle instead, for a state that needs attention."
  (if (memq state '(removed conflict unregistered))
      (my-modeline-icon-safe #'nerd-icons-octicon "nf-oct-alert" :face face)
    (my-modeline-icon-safe
     #'nerd-icons-devicon
     (cond ((eq state 'needs-update) "nf-dev-git_pull_request")
           ((eq state 'needs-merge) "nf-dev-git_merge")
           ((memq state '(edited added)) "nf-dev-git_compare")
           (t "nf-dev-git_branch"))
     :face face)))
```

## my-modeline--vcs-branch-name
>Return the branch/state part of `vc-mode' stripped of any prefixes.
e.g. "Git:main" -> "main").

```
(defun my-modeline--vcs-branch-name ()
  "Return the branch/state part of `vc-mode' stripped of any prefixes.
e.g. \"Git:main\" -> \"main\")."
  (and vc-mode (cadr (split-string (string-trim vc-mode) "^[A-Z]+[-:]+"))))

(defvar my-modeline-vcs-collapsed t
  "Track the vcs segment state.
When non-nil, `my-modeline-segment-vcs' shows only its icon, with the
branch name omitted from the text (it's still available in the
segment's help-echo tooltip). Toggled by right clicking on the
segment.")
```

## my-modeline-vcs-toggle-collapsed
>Toggle whether `my-modeline-segment-vcs' shows the branch name inline.

```
(defun my-modeline-vcs-toggle-collapsed ()
  "Toggle whether `my-modeline-segment-vcs' shows the branch name inline."
  (interactive)
  (setq my-modeline-vcs-collapsed (not my-modeline-vcs-collapsed))
  (force-mode-line-update t))

(defvar my-modeline-vcs-map
  (my-modeline-mouse-map '((mouse-3 . my-modeline-vcs-toggle-collapsed)))
  "Keymap composed on top of vc-mode's own click binding.
This binds right click as `my-modeline-vcs-toggle-collapsed' without
disturbing whatever `vc-mode' itself already bound (typically the left
click).")
```

## my-modeline-segment-vcs
>Version-control sgement, when the buffer is under version control.
A git compare/merge/pull-request/branch glyph depending on `vc-state',
 with the icon and branch name both colored by that same state and the
 whole segment clickable via `vc-mode''s own binding. Right click toggles
 `my-modeline-vcs-collapsed', collapsing the segment down to just the
 icon; the branch name stays in the help-echo tooltip either way, so
 it's still reachable by hovering while collapsed.

```
(defun my-modeline-segment-vcs ()
  "Version-control sgement, when the buffer is under version control.
A git compare/merge/pull-request/branch glyph depending on `vc-state',
  with the icon and branch name both colored by that same state and the
  whole segment clickable via `vc-mode''s own binding. Right click toggles
  `my-modeline-vcs-collapsed', collapsing the segment down to just the
  icon; the branch name stays in the help-echo tooltip either way, so
  it's still reachable by hovering while collapsed."
  (when vc-mode
    (let* ((state (my-modeline--vcs-state))
           (face (my-modeline--vcs-face state))
           (icon (my-modeline--vcs-icon state face))
           (name (my-modeline--vcs-branch-name))
           (vc-map (my-modeline--dualize-keymap
                    (my-modeline--first-property vc-mode 'local-map)))
           (map (if vc-map (make-composed-keymap my-modeline-vcs-map vc-map)
                  my-modeline-vcs-map))
           (help (format "Branch: %s\n%s\nmouse-1: Version Control menu\nmouse-3: toggle collapsed view"
                         name
                         (nth 0 (vc-mode-line-state state)))))
      (propertize (concat icon
                          (and (not my-modeline-vcs-collapsed) name (concat " " name)))
                  'face face
                  'mouse-face 'mode-line-highlight
                  'help-echo help
                  'local-map map))))
```

# System CPU usage

```
(defcustom my-modeline-cpu-interval 1
  "Seconds between samples for `my-modeline-segment-cpu'.
Also the busy-spinner frame rate, since it advances on each sample."
  :type 'number
  :group 'my-modeline)

(defvar my-modeline--cpu-percent nil
  "Whole-system CPU use over the last sample interval, in percent.")

(defvar my-modeline--cpu-process nil
  "Streaming `iostat' process feeding `my-modeline--cpu-percent' (macOS).")

(defvar my-modeline--cpu-timer nil
  "Timer sampling /proc/stat for `my-modeline--cpu-percent' (non-macOS).")

(defvar my-modeline--cpu-last-stat nil
  "Cons of (BUSY . TOTAL) jiffies from the previous /proc/stat sample.")
```

## my-modeline--cpu-set
>Set the cpu bar PERCENT in the cpu segment.

```
(defun my-modeline--cpu-set (percent)
  "Set the cpu bar PERCENT in the cpu segment."
  (my-modeline--busy-advance)
  (unless (eql percent my-modeline--cpu-percent)
    (setq my-modeline--cpu-percent percent)
    (force-mode-line-update t)))
```

## my-modeline--cpu-iostat-filter
>Parse `iostat -n 0 -w N' lines, "us sy id 1m 5m 15m", from PROC.
OUTPUT contains the lines. Note: the first data line is the average since
boot, so it is skipped.

```
(defun my-modeline--cpu-iostat-filter (proc output)
  "Parse `iostat -n 0 -w N' lines, \"us sy id 1m 5m 15m\", from PROC.
OUTPUT contains the lines. Note: the first data line is the average since
boot, so it is skipped."
  (let ((buf (concat (process-get proc 'partial) output)))
    (while (string-match "\n" buf)
      (let ((line (substring buf 0 (match-beginning 0))))
        (setq buf (substring buf (match-end 0)))
        (when (string-match "\\`\\s-*\\([0-9]+\\)\\s-+\\([0-9]+\\)\\s-+\\([0-9]+\\)\\s-" line)
          (if (process-get proc 'seen-first)
              (my-modeline--cpu-set (- 100 (string-to-number (match-string 3 line))))
            (process-put proc 'seen-first t)))))
    (process-put proc 'partial buf)))
```

## my-modeline--cpu-proc-stat-sample
>Update `my-modeline--cpu-percent' from the aggregate line of /proc/stat.

```
(defun my-modeline--cpu-proc-stat-sample ()
  "Update `my-modeline--cpu-percent' from the aggregate line of /proc/stat."
  (with-temp-buffer
    (insert-file-contents "/proc/stat" nil 0 512)
    (when (looking-at "cpu\\s-+\\(.*\\)")
      (let* ((f (mapcar #'string-to-number (split-string (match-string 1))))
             (total (apply #'+ (seq-take f 8)))
             (busy (- total (nth 3 f) (or (nth 4 f) 0)))
             (prev my-modeline--cpu-last-stat))
        (setq my-modeline--cpu-last-stat (cons busy total))
        (when (and prev (> total (cdr prev)))
          (my-modeline--cpu-set
           (round (* 100.0 (/ (float (- busy (car prev)))
                              (- total (cdr prev)))))))))))
```

## my-modeline--start-cpu-sampling-timer
>Setup the sample thread that takes cpu usage measurements.

```
(defun my-modeline--start-cpu-sampling-timer ()
  "Setup the sample thread that takes cpu usage measurements."
  (cond
   ((eq system-type 'darwin)
    (unless (process-live-p my-modeline--cpu-process)
      (setq my-modeline--cpu-process
            (make-process :name "modeline-cpu"
                          :command (list "iostat" "-n" "0" "-w"
                                         (number-to-string (max 1 (round my-modeline-cpu-interval))))
                          :buffer nil
                          :noquery t
                          :connection-type 'pipe
                          :filter #'my-modeline--cpu-iostat-filter))))
   ((file-readable-p "/proc/stat")
    (unless (timerp my-modeline--cpu-timer)
      (setq my-modeline--cpu-timer
            (run-with-timer 0 my-modeline-cpu-interval #'my-modeline--cpu-proc-stat-sample))))))
```

## my-modeline--cpu-color
>Mode-line foreground blended toward red as PERCENT approaches 100.

```
(defun my-modeline--cpu-color (percent)
  "Mode-line foreground blended toward red as PERCENT approaches 100."
  (let* ((base (or (color-name-to-rgb
                    (face-foreground 'mode-line-emphasis nil 'default))
                   '(0.0 0.0 0.0)))
         (red '(1.0 0.0 0.0))
         (f (/ (min 100 (max 0 percent)) 100.0)))
    (apply #'color-rgb-to-hex
           (append (cl-mapcar (lambda (b r) (+ b (* f (- r b)))) base red) '(2)))))
```

## my-modeline--cpu-background
>Mode-line background nudged lighter in dark themes, darker in light ones.

```
(defun my-modeline--cpu-background ()
  "Mode-line background nudged lighter in dark themes, darker in light ones."
  (let ((bg (face-background 'mode-line-emphasis nil 'default)))
    (when (and (stringp bg) (color-name-to-rgb bg))
      (if (eq (frame-parameter nil 'background-mode) 'dark)
          (color-lighten-name bg 8)
        (color-darken-name bg 8)))))
```

## my-modeline-segment-cpu
>Whole-system CPU use in percent.
Sampled every `my-modeline-cpu-interval' seconds.
Only shown in the selected window.

```
(defun my-modeline-segment-cpu ()
  "Whole-system CPU use in percent.
Sampled every `my-modeline-cpu-interval' seconds.
Only shown in the selected window."
  (my-modeline--start-cpu-sampling-timer)
  (when (and (mode-line-window-selected-p) my-modeline--cpu-percent)
    (let* ((blocks "▁▂▃▄▅▆▇█")
           (idx (min (1- (length blocks))
                     (max 0 (/ (* my-modeline--cpu-percent (length blocks)) 100)))))
      (propertize (string (aref blocks idx))
                  'face (list (append
                               (list :foreground (my-modeline--cpu-color my-modeline--cpu-percent))
                               (when-let* ((bg (my-modeline--cpu-background)))
                                 (list :background bg)))
                              'mode-line-emphasis)
                  'help-echo (format "System CPU use (user + system): %d%%"
                                     my-modeline--cpu-percent)))))
```

# Right alignment

Stock Emacs 30 already has `mode-line-format-right-align' for exactly
this, and its pixel math is subtle enough (frame vs. window, fringes,
scroll bars, dividers) that it isn't worth re-deriving from scratch --
get it wrong and content quietly falls short of, or overshoots, the
real edge. The only problem is that its docstring is explicit that it
only works when embedded directly in the variable `mode-line-format':
it locates itself there via `memq' on that one hardcoded variable name
to measure what follows it, which is silently wrong here, since this
file's whole point is a format that works the same way installed as
either `mode-line-format' or `header-line-format'.

`my-modeline--right-align' reuses the real implementation function,
`mode--line-format-right-align', instead of a rewrite: it dynamically
binds `mode-line-format' -- a `defvar'-declared, and therefore always
dynamically (not lexically) scoped, special variable -- to a throwaway
list with TRAILING right after the marker, for just the duration of
that one call. The `memq' lookup inside then finds exactly what this
function handed it, however this format is actually installed.

## my-modeline--right-align
>Return a padding string that right-aligns TRAILING content.
Aligned against the edge of the window, via stock Emacs's own
 `mode--line-format-right-align'.

```
(defun my-modeline--right-align (trailing)
  "Return a padding string that right-aligns TRAILING content.
Aligned against the edge of the window, via stock Emacs's own
  `mode--line-format-right-align'."
  (let ((mode-line-format (list "" 'mode-line-format-right-align trailing)))
    (mode--line-format-right-align)))

(defvar my-modeline-right-margin "  "
  "Fixed padding for the right margin.
Kept between the rightmost content and the true edge of the window, in
both `my-modeline--render' and `my-modeline--dedicated-render'. Without
it, the last character renders flush against the very edge, which can
look clipped even when it technically isn't.")
```

# Dedicated windows' reduced mode-line

Modeled on `imenu-list-mode-line-format' in init.el, which does the same
thing by hand for its own popup buffers: a minimal mode-line with just a
pin icon -- marking the window as dedicated/disposable -- and the buffer
name. No file-type/read-only icon and no position/selection/VC/misc-info
clutter either; there's nothing else worth showing in a window this size.

Hovering must not change the box: `my-modeline--sync-frame-box' pads the whole mode-line with
one, so a hover face with `:box nil' (or the theme's own highlight box) changes the hovered
run's padding and shifts the pin. Leave `:box' unspecified here so the line's box shows through;
`my-modeline--sync-frame-box' copies the color attributes of `mode-line-highlight' in.
```
(defface my-modeline-dedicated-highlight
  '((t nil))
  "Hover face for the dedicated-window mode-line.")
```

`mode-line-emphasis' is italic in the modus themes, but a mode-line `mouse-face' replaces the
glyph's own face on hover, so an italic pin would snap upright (and shift left) when hovered.
```
(defface my-modeline-pin-face
  '((t :inherit mode-line-emphasis :slant normal))
  "Face for the pin icon in the dedicated-window mode-line.")
```

## my-modeline--pin-icon
>The pin icon I use to represent dedicated buffers.

```
(defun my-modeline--pin-icon ()
  "The pin icon I use to represent dedicated buffers."
  (my-modeline-icon-safe #'nerd-icons-mdicon "nf-md-pin" :face 'my-modeline-pin-face))

(defvar my-modeline-dedicated-label-functions nil
  "Alist of (MODE . FUNCTION) overriding the buffer name in dedicated windows.
FUNCTION is called in the buffer and returns the string to show in place of
its name, or nil to fall back to the name.")
```

## my-modeline--dedicated-label
>The label for the current dedicated buffer: its mode's override or its name.

```
(defun my-modeline--dedicated-label ()
  "The label for the current dedicated buffer: its mode's override or its name."
  (let ((entry (seq-find (lambda (e) (derived-mode-p (car e)))
                         my-modeline-dedicated-label-functions)))
    (or (and entry (funcall (cdr entry)))
        (format-mode-line (my-modeline--buffer-id)))))

(defvar my-modeline-dedicated-help-functions nil
  "Alist of (MODE . FUNCTION) adding to the help text in dedicated windows.
FUNCTION is called in the buffer and returns a string shown above the
standard close the window line, or nil for nothing extra.")
```

## my-modeline--dedicated-help
>The help text for the current dedicated buffer's mode-line.

```
(defun my-modeline--dedicated-help ()
  "The help text for the current dedicated buffer's mode-line."
  (let* ((entry (seq-find (lambda (e) (derived-mode-p (car e)))
                          my-modeline-dedicated-help-functions))
         (extra (and entry (funcall (cdr entry)))))
    (concat (and extra (concat extra "\n\n")) "mouse-1: close the window")))
```

## my-modeline--propertize-missing
>Add PROPS to the parts of STRING that have no `local-map' of their own.

```
(defun my-modeline--propertize-missing (string &rest props)
  "Add PROPS to the parts of STRING that have no `local-map' of their own."
  (let ((pos 0) (len (length string)))
    (while (< pos len)
      (let ((next (next-single-property-change pos 'local-map string len)))
        (unless (get-text-property pos 'local-map string)
          (add-text-properties pos next props string))
        (setq pos next))))
  string)
```

## my-modeline-dedicated-line
>Return a dedicated-window mode-line string: the pin icon, then LABEL.
HELP is the `help-echo' text; it defaults to the current buffer's
`my-modeline--dedicated-help'.  Clicking closes the window.  Parts of
LABEL that bring their own `local-map' keep it.

```
(defun my-modeline-dedicated-line (label &optional help)
  "Return a dedicated-window mode-line string: the pin icon, then LABEL.
HELP is the `help-echo' text; it defaults to the current buffer's
`my-modeline--dedicated-help'.  Clicking closes the window.  Parts of
LABEL that bring their own `local-map' keep it."
  (my-modeline--propertize-missing
   (concat (or (my-modeline--pin-icon) "") " " label)
   'help-echo (or help (my-modeline--dedicated-help))
   'mouse-face 'my-modeline-dedicated-highlight
   'local-map my-modeline-dedicated-window-map))
```

## my-modeline--dedicated-render
>Return the dedicated modeline string for the current buffer.

```
(defun my-modeline--dedicated-render ()
  "Return the dedicated modeline string for the current buffer."
  (my-modeline-dedicated-line (my-modeline--dedicated-label)))
```

# Assembly

```
(defvar my-modeline-left-segments
  '(my-modeline-segment-buffer-info
    my-modeline-segment-remote-host)
  "Segment rendered on the left side of `my-modeline-format'.")

(defvar my-modeline-right-segments
  '(my-modeline-segment-misc-info
    my-modeline-segment-eglot
    my-flymake-segment
    my-modeline-segment-position
    my-modeline-segment-ghostel-busy
    my-modeline-segment-cpu
    my-modeline-segment-vcs
    my-modeline-segment-zoom
    tab-plus-view-segment)
  "All the segment functions rendered on the RHS of the modeline.

  Each is separated by a space (see
				`my-modeline--eval-segments''s SEPARATOR argument) so e.g. the flymake
  counter never ends up glued directly to the VCS branch name.")
```

## my-modeline--eval-segments
>Evaluate the modeline SEGMENTS into a resolved string.
There is an optional SEPARATOR (default: none).

```
(defun my-modeline--eval-segments (segments &optional separator)
  "Evaluate the modeline SEGMENTS into a resolved string.
There is an optional SEPARATOR (default: none)."
  (let ((results (delq nil (mapcar #'funcall segments))))
    (if separator (mapconcat #'identity results separator) (apply #'concat results))))

(defcustom my-modeline-box-line-width 4
  "Line width used by to pad out the whole mode-line.
The box is always drawn in its own background color, so this only ever
adds height/seamless padding, never a visible border."
  :type 'integer
  :group 'my-modeline)
```

## my-modeline--sync-frame-box
>Create a box `my-modeline-box' around the modeline.
The box is invisible as a border and just adds padding/height,
seamlessly, to both the active and inactive mode-line. Recomputed on
every render, like every other theme-dependent bit in this file so a
theme switch can't leave it stale.

```
(defun my-modeline--sync-frame-box ()
  "Create a box `my-modeline-box' around the modeline.
The box is invisible as a border and just adds padding/height,
seamlessly, to both the active and inactive mode-line. Recomputed on
every render, like every other theme-dependent bit in this file so a
theme switch can't leave it stale."

  (dolist (face (if (facep 'mode-line-active)
                    '(mode-line mode-line-active mode-line-inactive)
                  '(mode-line mode-line-inactive)))
    (set-face-attribute face nil :box
                        (list :line-width my-modeline-box-line-width
                              :color (face-attribute face :background nil t))))
  (dolist (attr '(:foreground :background :weight :underline :inverse-video))
    (set-face-attribute 'my-modeline-dedicated-highlight nil attr
                        (face-attribute 'mode-line-highlight attr nil t))))
```

## my-modeline--render
>Render the modeline.

```
(defun my-modeline--render ()
  "Render the modeline."
  (my-modeline--sync-frame-box)
  (if (my-modeline--dedicated-window-p)
      (my-modeline--dedicated-render)
    (let* ((left (my-modeline--eval-segments my-modeline-left-segments))
           (right (my-modeline--eval-segments my-modeline-right-segments " ")))
      (concat left
              (my-modeline--right-align
               (concat right my-modeline-right-margin))
              right
              my-modeline-right-margin))))

(defvar my-modeline-format
  '("%e" (:eval (my-modeline--render)))
  "Full mode-line spec.
Assign this to `mode-line-format' (see `my-modeline-mode') or
  `header-line-format'.")

(defvar my-modeline--default-format (default-value 'mode-line-format)
  "The stock `mode-line-format' saved before `my-modeline-mode' overrides it.")

(define-minor-mode my-modeline-mode
  "Install `my-modeline-format' as the mode-line, in place of the default."
  :group 'my-modeline
  :global t
  (setq-default mode-line-format
                (if my-modeline-mode my-modeline-format my-modeline--default-format)))
```


The tab-plus view segment. See tab-plus.el
```
(defvar tab-plus-mode-line-view-collapsed nil
  "When non-nil, `tab-plus-view-segment' shows only its icon.
The view name stays in the help-echo tooltip. Toggled by right clicking on
  the segment.")
```

## tab-plus-mode-line-view-toggle-collapsed
>Toggle whether `tab-plus-view-segment' shows the view name inline.

```
(defun tab-plus-mode-line-view-toggle-collapsed ()
  "Toggle whether `tab-plus-view-segment' shows the view name inline."
  (interactive)
  (setq tab-plus-mode-line-view-collapsed (not tab-plus-mode-line-view-collapsed))
  (force-mode-line-update t))

(defconst tab-plus-mode-line-view-map
  (my-modeline-mouse-map '((mouse-1 . tab-plus-next-view)
                           (mouse-3 . tab-plus-mode-line-view-toggle-collapsed))))
```

## tab-plus-view-segment
>Show the current tab-plus view, marked with a desktop icon.
Right click toggles `tab-plus-mode-line-view-collapsed'.  Only shown in
the selected window.

```
(defun tab-plus-view-segment ()
  "Show the current tab-plus view, marked with a desktop icon.
Right click toggles `tab-plus-mode-line-view-collapsed'.  Only shown in
the selected window."
  (when (and (mode-line-window-selected-p) (> (tab-plus-num-views) 1))
    (let ((icon (my-modeline-icon-safe #'nerd-icons-mdicon "nf-md-desktop_classic"
				       :face 'mode-line-emphasis))
          (name (tab-plus-view-name (tab-plus-get-current-view))))
      (let ((text (propertize (concat (or icon "")
                                      (and (not tab-plus-mode-line-view-collapsed) (concat " " name)))
                              'help-echo (format "Tab view: %s\nmouse-1: next view\nmouse-3: toggle collapsed view"
                                                 name)
                              'mouse-face 'mode-line-highlight
                              'local-map tab-plus-mode-line-view-map)))
        (add-face-text-property 0 (length text) (my-modeline--position-face) t text)
        text))))
```

## my-flymake-toggle-buffer-diagnostics
>Toggle the flymake diagnostics list for the buffer clicked in EVENT.
Close the list if it is already visible, otherwise show it with
 `flymake-show-buffer-diagnostics'.

```
(defun my-flymake-toggle-buffer-diagnostics (event)
  "Toggle the flymake diagnostics list for the buffer clicked in EVENT.
Close the list if it is already visible, otherwise show it with
  `flymake-show-buffer-diagnostics'."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (let* ((buf (get-buffer (flymake--diagnostics-buffer-name)))
           (win (and buf (get-buffer-window buf))))
      (if win
          (quit-window nil win)
        (flymake-show-buffer-diagnostics)))))

(defvar my-flymake-modeline-map
  (my-modeline-mouse-map '((mouse-1 . my-flymake-toggle-buffer-diagnostics))))

(defface my-flymake-pill-error
  '((t :foreground "white" :background "firebrick" :weight bold))
  "Pill face for the flymake error count.")

(defface my-flymake-pill-warning
  '((t :foreground "black" :background "goldenrod" :weight bold))
  "Pill face for the flymake warning count.")

(defface my-flymake-pill-info
  '((t :foreground "white" :background "forest green" :weight bold))
  "Pill face for the flymake note/info count.")
```

## my-flymake--refresh-pill-faces
>Refresh all of the flymake pill faces.
Pull the colors from the active modus palette's `err'/`warning'/`info'
slots as backgrounds, with text in `bg-main' for contrast. A no-op when
modus-themes isn't loaded.

```
(defun my-flymake--refresh-pill-faces (&rest _)
  "Refresh all of the flymake pill faces.
Pull the colors from the active modus palette's `err'/`warning'/`info'
slots as backgrounds, with text in `bg-main' for contrast. A no-op when
modus-themes isn't loaded."
  (when (fboundp 'modus-themes-get-color-value)
    (let ((fg (modus-themes-get-color-value 'bg-main t)))
      (dolist (spec '((my-flymake-pill-error . err)
                      (my-flymake-pill-warning . warning)
                      (my-flymake-pill-info . info)))
        (let ((bg (modus-themes-get-color-value (cdr spec) t)))
          (when (and (stringp bg) (stringp fg))
            (set-face-attribute (car spec) nil :background bg :foreground fg)))))))

(add-hook 'enable-theme-functions #'my-flymake--refresh-pill-faces)
(my-flymake--refresh-pill-faces)
```

## my-flymake--pill-svg-source
>SVG source for a pill of height H showing TEXT in FG on BG using FAMILY.
Every interpolated string is XML-escaped.

```
(defun my-flymake--pill-svg-source (text bg fg family h)
  "SVG source for a pill of height H showing TEXT in FG on BG using FAMILY.
Every interpolated string is XML-escaped."
  (let* ((fsize (* h 0.78))
         (w (round (+ (* fsize 0.62 (string-width text)) (* h 0.6)))))
    (format "<svg xmlns='http://www.w3.org/2000/svg' width='%d' height='%d'>\
  <rect width='%d' height='%d' rx='%f' ry='%f' fill='%s'/>\
  <text x='50%%' y='50%%' dy='.35em' text-anchor='middle' font-family='%s' \
  font-size='%f' font-weight='800' fill='%s'>%s</text></svg>"
            w h w h (/ h 2.0) (/ h 2.0) (xml-escape-string bg)
            (xml-escape-string family) fsize (xml-escape-string fg)
            (xml-escape-string text))))

(defvar my-flymake--pill-svg-cache (make-hash-table :test #'equal)
  "Pill images keyed by (TEXT BG FG FAMILY HEIGHT), so redisplay reuses them.
Reusing the same image object also lets Emacs's image cache hit.")
```

## my-flymake--pill-svg
>An SVG image of TEXT in a fully rounded pill colored from FACE.
Can be nil when this Emacs can't display SVG. Images are cached per
 text, colors, font and height.

```
(defun my-flymake--pill-svg (text face)
  "An SVG image of TEXT in a fully rounded pill colored from FACE.
Can be nil when this Emacs can't display SVG. Images are cached per
  text, colors, font and height."
  (when (and (display-graphic-p) (image-type-available-p 'svg))
    (let* ((h (frame-char-height))
           (bg (face-attribute face :background nil t))
           (fg (face-attribute face :foreground nil t))
           (family (face-attribute 'default :family nil t))
           (key (list text bg fg family h)))
      (or (gethash key my-flymake--pill-svg-cache)
          (puthash key
                   (create-image
                    (my-flymake--pill-svg-source text bg fg family h)
                    'svg t :ascent 'center :scale 1)
                   my-flymake--pill-svg-cache)))))
```

## my-flymake--pill
>A pill for the flymake COUNTER string (plain TEXT) in FACE.
Drawn as a rounded SVG when possible, keeping COUNTER's text properties
 (help-echo, keymap, ...) so clicking and scrolling still work; otherwise a
 padded block of FACE.

```
(defun my-flymake--pill (text face counter)
  "A pill for the flymake COUNTER string (plain TEXT) in FACE.
Drawn as a rounded SVG when possible, keeping COUNTER's text properties
  (help-echo, keymap, ...) so clicking and scrolling still work; otherwise a
  padded block of FACE."
  (let ((img (my-flymake--pill-svg text face)))
    (if img
        (let ((s (copy-sequence counter)))
          (add-text-properties 0 (length s) (list 'display img 'face nil) s)
          s)
      (let ((s (concat " " counter " ")))
        (add-text-properties 0 (length s) (list 'face face) s)
        s))))
```

## my-flymake--icon-chunk
>CHUNK, a flymake count of TYPE, prefixed with an emoji for that level.
The emoji carries CHUNK's mouse properties (keymap, help-echo, ...), so
 clicking and scrolling work over it too.

```
(defun my-flymake--icon-chunk (type chunk)
  "CHUNK, a flymake count of TYPE, prefixed with an emoji for that level.
The emoji carries CHUNK's mouse properties (keymap, help-echo, ...), so
  clicking and scrolling work over it too."
  (let ((icon (copy-sequence (pcase type
                               (:error "⛔")
                               (:warning "⚠️")
                               (_ "💡")))))
    (add-face-text-property 0 (length icon) '(:height 0.80) nil icon)
    (dolist (prop '(keymap mouse-face help-echo flymake--diagnostic-type))
      (put-text-property 0 (length icon) prop (get-text-property 0 prop chunk) icon))
    (concat icon (propertize " " 'display '(space :width 0.3)) chunk)))
```

## my-flymake--pillify
>Return COUNTERS with each flymake count drawn as a colored pill.
Runs tagged with a `flymake--diagnostic-type' property get a pill face
 by type: red for errors, yellow for warnings, green for notes. When
 `my-modeline-flymake-pills' is nil the counts stay plain text, each
 led by an error/warning/note emoji (see `my-flymake--icon-chunk').

```
(defun my-flymake--pillify (counters)
  "Return COUNTERS with each flymake count drawn as a colored pill.
Runs tagged with a `flymake--diagnostic-type' property get a pill face
  by type: red for errors, yellow for warnings, green for notes. When
  `my-modeline-flymake-pills' is nil the counts stay plain text, each
  led by an error/warning/note emoji (see `my-flymake--icon-chunk')."

  (let ((pos 0) (len (length counters)) (out nil) (pilled nil))
    (while (< pos len)
      (let* ((type (get-text-property pos 'flymake--diagnostic-type counters))
             (end (or (next-single-property-change
                       pos 'flymake--diagnostic-type counters)
                      len))
             (chunk (substring counters pos end))
             (face (when my-modeline-flymake-pills
                     (pcase type
                       (:error 'my-flymake-pill-error)
                       (:warning 'my-flymake-pill-warning)
                       (:note 'my-flymake-pill-info)))))
        (cond
         (face
          (setq pilled t)
          (push (my-flymake--pill (substring-no-properties chunk) face chunk)
                out))
         ;; Not drawing pills: lead each count with its emoji instead.
         (type (push (my-flymake--icon-chunk type chunk) out))
         (t
          ;; Untyped text: flymake's "[" "]" (possibly merged with the
          ;; separator space after/before it) -- drop the brackets, and any
          ;; whitespace they leave at either end of the whole string.
          (let ((text (replace-regexp-in-string "[][]" "" chunk)))
            (when (null out) (setq text (string-trim-left text)))
            (when (>= end len) (setq text (string-trim-right text)))
            (unless (string-empty-p text) (push text out)))))
        (setq pos end)))
    (if pilled
        (concat " " (apply #'concat (nreverse out)) " ")
      (apply #'concat (nreverse out)))))
```

## my-flymake--add-background
>Return SEGMENT with the position face added behind everything in it.
Done without overriding any face SEGMENT already carries.

```
(defun my-flymake--add-background (segment)
  "Return SEGMENT with the position face added behind everything in it.
Done without overriding any face SEGMENT already carries."

  (add-face-text-property 0 (length segment) (my-modeline--position-face) t segment)
  segment)
```

## my-flymake-segment
>Flymake's error/warning/note counter, shown when `flymake-mode' is on.
When `my-modeline-flymake-pills' is non-nil, each count is drawn as a
 colored pill (see `my-flymake--pillify') on the position segment's
 background. Right click anywhere in the segment to toggle flymake's
 diagnostics list for the buffer, even when it's currently empty. While
 a backend is still running and hasn't reported yet, a ⟳ glyph is shown
 after the counters1 and the tooltip also says "flymake is running".

```
(defun my-flymake-segment ()
  "Flymake's error/warning/note counter, shown when `flymake-mode' is on.
When `my-modeline-flymake-pills' is non-nil, each count is drawn as a
  colored pill (see `my-flymake--pillify') on the position segment's
  background. Right click anywhere in the segment to toggle flymake's
  diagnostics list for the buffer, even when it's currently empty. While
  a backend is still running and hasn't reported yet, a ⟳ glyph is shown
  after the counters1 and the tooltip also says \"flymake is running\"."
  (when (bound-and-true-p flymake-mode)
    (let* ((counters (my-flymake--pillify
                      (format-mode-line flymake-mode-line-counters)))
           (checking (seq-difference (flymake-running-backends)
                                     (flymake-reporting-backends)))
           (busy (propertize "⟳" 'face 'compilation-mode-line-run)))
      (my-flymake--add-background
       (propertize (cond ((not checking)
                          (if (string-empty-p counters) "  OK  " counters))
                         ((string-empty-p counters) (concat "  " busy "  "))
                         (t (concat (string-trim-right counters) " " busy " ")))
                   ;; flymake's counters carry their own `keymap' property
                   ;; (mouse-1 -> show-only), which outranks `local-map'.
                   'keymap my-flymake-modeline-map
                   'local-map my-flymake-modeline-map
                   'mouse-face 'mode-line-highlight
                   'help-echo (concat (if checking "flymake is running\n" "")
                                      "mouse-1: toggle flymake diagnostics"))))))
```

# Zoom slider

## my-modeline-zoom-in
>Increase the buffer's text scale (see `text-scale-adjust').

```
(defun my-modeline-zoom-in ()
  "Increase the buffer's text scale (see `text-scale-adjust')."
  (interactive)
  (text-scale-adjust 1))
```

## my-modeline-zoom-out
>Decrease the buffer's text scale (see `text-scale-adjust').

```
(defun my-modeline-zoom-out ()
  "Decrease the buffer's text scale (see `text-scale-adjust')."
  (interactive)
  (text-scale-adjust -1))

(defvar-local my-modeline-zoom-slider-active nil
  "Track the zoom slider state.
Non-nil when `my-modeline-segment-zoom' should show the draggable
  slider (`my-modeline--zoom-bar') instead of its default
  magnifying-glass icon, in this buffer. Toggled by
  `my-modeline-zoom-show-slider' (mouse-1 on the icon) and
  `my-modeline-zoom-show-icon' (mouse-3 on the slider).")
```

## my-modeline-zoom-show-slider
>Switch `my-modeline-segment-zoom' to its draggable-slider display.
Bound to `mouse-1' on the magnifying-glass icon via
 `my-modeline-zoom-icon-map'.

```
(defun my-modeline-zoom-show-slider ()
  "Switch `my-modeline-segment-zoom' to its draggable-slider display.
Bound to `mouse-1' on the magnifying-glass icon via
  `my-modeline-zoom-icon-map'."
  (interactive)
  (setq my-modeline-zoom-slider-active t)
  (force-mode-line-update))
```

## my-modeline-zoom-show-icon
>Switch the zoom segment back to its magnifying-glass-icon display.
Bound to `mouse-3' on the slider via `my-modeline-zoom-map'.

```
(defun my-modeline-zoom-show-icon ()
  "Switch the zoom segment back to its magnifying-glass-icon display.
Bound to `mouse-3' on the slider via `my-modeline-zoom-map'."
  (interactive)
  (setq my-modeline-zoom-slider-active nil)
  (force-mode-line-update))
```


A draggable slider in the same spirit as `mlscroll''s mode-line scrollbar:
the track and thumb are drawn with plain propertized space characters
carrying a `(space :width (N))' `display' spec (see `my-modeline--zoom-bar'),
not an image It replaces the magnifying-glass icon on `mouse-1' (see
`my-modeline-zoom-show-slider') and hands display back to that icon on
`mouse-3' (see `my-modeline-zoom-show-icon').

```
(defconst my-modeline-zoom-min -6
  "Lower bound for the zoom slider.
Purely a UI limit on the slider's own range.  So a value set by other
means (e.g. `text-scale-increase' well past this) still displays, just
clamped to the near end of the track.")

(defconst my-modeline-zoom-max 5
  "Upper UI bound for the zoom slider.
See `my-modeline-zoom-min'.")

(defconst my-modeline-zoom-track-width 50
  "Pixel width of the zoom slider's track excluding the thumb.")

(defconst my-modeline-zoom-thumb-width 6
  "Pixel width of the zoom slider's thumb in `my-modeline-segment-zoom'.")

(defface my-modeline-zoom-track-face
  '((t :inherit my-modeline-position-face))
  "Background face for the left/right track portions of the zoom slider.
Inherits `my-modeline-position-face' which gives the track the same
\"emphasis\" background `my-modeline-segment-position' already uses
elsewhere in this mode-line  Its `:box' color is overridden
explicitly by `my-modeline--sync-zoom-faces' to the plain, regular
mode-line background, so the padding above/below reads as ordinary box
padding rather than a border in this face's own, different, background.")

(defface my-modeline-zoom-thumb-face
  '((t :inherit mode-line))
  "Background face for the zoom slider's thumb/handle .
Its `:background' is overridden explicitly by
`my-modeline--sync-zoom-faces' to the mode-line's own current
*foreground* (text) color, so the thumb reads as a solid block in the
same ink the rest of the mode-line's text is drawn in, against the
emphasized track either side of it. Its `:box' color is likewise forced
to the plain, regular mode-line background, consistent with the track's
box; the inherited `mode-line' here is only the fallback before that
first sync runs.")
```

## my-modeline--sync-zoom-faces
>Set the segment background to the mode-line's own current foreground color.
Give both `my-modeline-zoom-track-face' and `-thumb-face' a `:box' whose
color is the plain, regular mode-line background, not their own,
different, fill colors so the padding above/below the slider reads as
the same seamless box `my-modeline--sync-frame-box' gives every other
segment, rather than a colored border matching whichever segment's own
background happens to be showing. Called fresh on every render, like
`my-modeline--sync-frame-box' itself, so a theme switch can't leave it
stale.

```
(defun my-modeline--sync-zoom-faces ()
  "Set the segment background to the mode-line's own current foreground color.
Give both `my-modeline-zoom-track-face' and `-thumb-face' a `:box' whose
color is the plain, regular mode-line background, not their own,
different, fill colors so the padding above/below the slider reads as
the same seamless box `my-modeline--sync-frame-box' gives every other
segment, rather than a colored border matching whichever segment's own
background happens to be showing. Called fresh on every render, like
`my-modeline--sync-frame-box' itself, so a theme switch can't leave it
stale."
  (let ((bg (face-attribute 'mode-line :background nil t))
        (fg (face-attribute 'mode-line :foreground nil t)))
    ;; Clear any stale explicit `:background' left over on the track face by
    ;; an earlier version of this function (`set-face-attribute' sticks to
    ;; the live face across `eval-buffer', redefining the `defface' above
    ;; does not reset it) -- so it reliably falls through to its inherited
    ;; `my-modeline-position-face' background instead.
    (set-face-attribute 'my-modeline-zoom-track-face nil :background 'unspecified)
    (when (stringp fg)
      (set-face-attribute 'my-modeline-zoom-thumb-face nil :background fg))
    (when (stringp bg)
      (dolist (face '(my-modeline-zoom-track-face my-modeline-zoom-thumb-face))
        (set-face-attribute face nil :box
                            (list :line-width my-modeline-box-line-width :color bg))))))
```

## my-modeline--zoom-frac
>Calculate the fraction (0.0-1.0) along the zoom slider's track for AMOUNT.
a `text-scale-mode-amount' value, clamped to `my-modeline-zoom-min'/`-max'.

```
(defun my-modeline--zoom-frac (amount)
  "Calculate the fraction (0.0-1.0) along the zoom slider's track for AMOUNT.
a `text-scale-mode-amount' value, clamped to `my-modeline-zoom-min'/`-max'."
  (/ (float (- (max my-modeline-zoom-min (min my-modeline-zoom-max amount))
               my-modeline-zoom-min))
     (float (- my-modeline-zoom-max my-modeline-zoom-min))))
```

## my-modeline--zoom-amount-at-x
>Map X, a pixel offset into the slider's track span.
Spans from  0 at its left edge to  `my-modeline-zoom-track-width' at its right.

```
(defun my-modeline--zoom-amount-at-x (x)
  "Map X, a pixel offset into the slider's track span.
Spans from  0 at its left edge to  `my-modeline-zoom-track-width' at its right."
  (let ((frac (max 0.0 (min 1.0 (/ (float x) my-modeline-zoom-track-width)))))
    (round (+ my-modeline-zoom-min (* frac (- my-modeline-zoom-max my-modeline-zoom-min))))))
```

## my-modeline--zoom-absolute-x
>Return the absolute pixel x, relative to the whole zoom bar's left edge.
For mouse position POSN landing on one of zoom bar's three segments, or
nil if POSN isn't over one of them.

```
(defun my-modeline--zoom-absolute-x (posn)
  "Return the absolute pixel x, relative to the whole zoom bar's left edge.
For mouse position POSN landing on one of zoom bar's three segments, or
nil if POSN isn't over one of them."
  (let* ((str-pos (posn-string posn))
         (origin (and str-pos
                      (get-text-property (cdr str-pos) 'my-modeline-zoom-origin (car str-pos))))
         (local-x (car (posn-object-x-y posn))))
    (and origin local-x (+ origin local-x))))
```

## my-modeline-zoom-mouse
>Event handler for the zoom segment.
START-EVENT is the beginning event passed to all handlers. Click-to-set
then live-drag the zoom slide. Bound to `down-mouse-1' on the slider's
track/thumb. Mirrors `mlscroll-mouse' almost exactly: jump to the
clicked position immediately, then track further mouse movement.
Thisupdates live as the pointer moves, not only on release until a
non-movement event (the button release) ends the drag.

```
(defun my-modeline-zoom-mouse (start-event)
  "Event handler for the zoom segment.
START-EVENT is the beginning event passed to all handlers. Click-to-set
then live-drag the zoom slide. Bound to `down-mouse-1' on the slider's
track/thumb. Mirrors `mlscroll-mouse' almost exactly: jump to the
clicked position immediately, then track further mouse movement.
Thisupdates live as the pointer moves, not only on release until a
non-movement event (the button release) ends the drag."
  (interactive "e")
  (let* ((start-posn (event-start start-event))
         (win (posn-window start-posn))
         (x (my-modeline--zoom-absolute-x start-posn))
         (xstart-abs (car (posn-x-y start-posn)))
         xnew event)
    (when (and (window-live-p win) x xstart-abs)
      (with-selected-window win (text-scale-set (my-modeline--zoom-amount-at-x x)))
      (force-mode-line-update)
      (let ((mouse-fine-grained-tracking t))
        (track-mouse
          (setq track-mouse 'dragging)
          (while (and (setq event (read-event)) (mouse-movement-p event))
            (let ((end (event-end event)))
              (when (memq (posn-area end) '(mode-line header-line))
                (setq xnew (+ x (- (car (posn-x-y end)) xstart-abs)))
                (with-selected-window win (text-scale-set (my-modeline--zoom-amount-at-x xnew)))
                (force-mode-line-update)))))))))

(defvar my-modeline-zoom-map
  (my-modeline-mouse-map
   (list (cons 'down-mouse-1 #'my-modeline-zoom-mouse)
         (cons 'mouse-3 #'my-modeline-zoom-show-icon)
         (cons 'wheel-up #'my-modeline-zoom-in)
         (cons 'wheel-down #'my-modeline-zoom-out)))
  "Keymap for the draggable track/thumb portion of the zoom segment.")

(defvar my-modeline-zoom-icon-map
  (my-modeline-mouse-map
   (list (cons 'mouse-1 #'my-modeline-zoom-show-slider)
         (cons 'wheel-up #'my-modeline-zoom-in)
         (cons 'wheel-down #'my-modeline-zoom-out)))
  "Keymap for the magnifying-glass icon in `my-modeline-segment-zoom'.
`mouse-1' switches display to the draggable slider
\(`my-modeline-zoom-show-slider'); wheel up/down step zoom in/out, same
as `my-modeline-zoom-map'.")
```

## my-modeline--zoom-bar
>Return the string for the draggable track+thumb portion of the zoom segment.
Composed of three adjacent stretchable space characters (before-thumb,
thumb, after-thumb),

```
(defun my-modeline--zoom-bar ()
  "Return the string for the draggable track+thumb portion of the zoom segment.
Composed of three adjacent stretchable space characters (before-thumb,
thumb, after-thumb),"
  (my-modeline--sync-zoom-faces)
  (let* ((frac (my-modeline--zoom-frac (if (bound-and-true-p text-scale-mode)
                                           text-scale-mode-amount
                                         0)))
         (before (round (* my-modeline-zoom-track-width frac)))
         (after (- my-modeline-zoom-track-width before))
         (bar (concat
               (propertize " " 'face 'my-modeline-zoom-track-face
                           'display `(space :width (,before))
                           'my-modeline-zoom-origin 0)
               (propertize " " 'face 'my-modeline-zoom-thumb-face
                           'display `(space :width (,my-modeline-zoom-thumb-width))
                           'my-modeline-zoom-origin before)
               (propertize " " 'face 'my-modeline-zoom-track-face
                           'display `(space :width (,after))
                           'my-modeline-zoom-origin (+ before my-modeline-zoom-thumb-width)))))
    (propertize bar 'local-map my-modeline-zoom-map)))

(defconst my-modeline-zoom-amount-width 2
  "Fixed character width reserved for the digits/sign of the zoom amount.")
```

## my-modeline--zoom-icon
>The magnifying-glass icon portion of zoom segment.
It's shown instead of the draggable slider (`my-modeline--zoom-bar')
until `mouse-1' switches to it.

```
(defun my-modeline--zoom-icon ()
  "The magnifying-glass icon portion of zoom segment.
It's shown instead of the draggable slider (`my-modeline--zoom-bar')
until `mouse-1' switches to it."
  (or (my-modeline-icon-safe #'nerd-icons-faicon "nf-fa-magnifying_glass"
                             :face 'mode-line-emphasis)
      "?"))
```

## my-modeline-segment-zoom
>Return the whole zoom segment. GUI only since terminal doesn't have fonts.

```
(defun my-modeline-segment-zoom ()
  "Return the whole zoom segment. GUI only since terminal doesn't have fonts."
  (when (display-graphic-p)
    (let ((amount (string-pad (if (bound-and-true-p text-scale-mode)
                                  (number-to-string text-scale-mode-amount)
                                "")
                              my-modeline-zoom-amount-width ?\s t))
          (control (if my-modeline-zoom-slider-active
                       (my-modeline--zoom-bar)
                     (propertize (my-modeline--zoom-icon)
                                 'help-echo "mouse-1: show zoom slider"
                                 'mouse-face 'mode-line-highlight
                                 'local-map my-modeline-zoom-icon-map))))
      (concat control amount))))

(provide 'modeline)
```

## my-modeline-switch-to-header
>Experimental function that puts the modeline in the header.

Experimental use of header for the modeline
```
(defun my-modeline-switch-to-header ()
  "Experimental function that puts the modeline in the header."
  (set-face-attribute 'header-line nil :background "gray90")
  (setq-default header-line-format mode-line-format)
  (setq-default mode-line-format nil)
  (set-face-attribute 'header-line nil :box
                      (list :line-width 8
                            :color "gray90")))
```

# modeline.el ends here

> This file was auto-generated by elispdoc.el
