;;; solarized-theme.el --- Minimal Modus theme example -*- lexical-binding:t -*-
;;; Commentary:
;;; Code:

(require 'modus-themes)

(defcustom solarized-palette-user nil "Extra palette entries." :type '(repeat sexp) :group 'solarized-palette)
(defcustom solarized-palette-overrides nil "Palette overrides." :type '(repeat sexp) :group 'solarized-palette)

(defconst solarized-palette
  (let ((base00 "#657b83") ;; not used by modus by default
	(base01 "#586e75") ;; not used by modus by default
        (base0 "#839496") ;; not used by modus by default
        (base1 "#93a1a1") ;; not used by modus by default
        (base2 "#eee8d5") ;; not used by modus by default
        (base3 "#fdf6e3") ;; not used by modus by default
        (yellow "#b58900")
        (orange "#cb4b16") ;; not used by modus by default
        (red "#dc322f")
        (magenta "#d33682")
        (violet "#6c71c4") ;; not used by modus by default
        (blue "#268bd2")
        (cyan "#2aa198")
        (green "#859900"))

    (modus-themes-generate-palette
     `(
       ;; base tones
       (base00 ,base00)
       (base01 ,base01)
       (base0 ,base0)
       (base1 ,base1)
       (base2 ,base2)
       (base3 ,base3)

       ;; colors
       (yellow ,yellow)
       (orange ,orange)
       (red ,red)
       (magenta ,magenta)
       (violet ,violet)
       (blue ,blue)
       (cyan ,cyan)
       (green ,green)

       ;; bg, fg and border which are generated otherwise here.
       (bg-main ,base3)
       (bg-dim ,base2)
       (fg-main ,base00)
       (fg-alt ,base01)
       (fg-dim ,base0)
       (border ,base1))
     'warm
     nil
     '(
       ;; cursor
       (cursor base00 )

       ;; syntax
       (string cyan)
       (keyword green)
       (type yellow)
       (comment base1)
       (docstring cyan)
       (fnname blue)
       (variable blue)
       (constant cyan)
       (builtin blue)
       (preprocessor orange)

       ;; highlights
       (bg-region base1)
       (fg-region base3)
       (bg-hl-line base2)
       (bg-mode-line-active base2)
       (fg-mode-line-active base01)
       (bg-mode-line-inactive base2)
       (fg-mode-line-inactive base1)
       (bg-search-current orange)
       (fg-search-current base3)
       (bg-search-lazy yellow)
       (fg-search-lazy base3)
       (bg-paren-match base2)

       ;; links and messages
       (fg-link violet)
       (warning orange)
       (info green)
       )
     )))

(modus-themes-theme 'solarized  ;; name that will be used when choosing the theme in the ui
		    'modus-themes-solarized ;; family the theme belongs to.
		    "Minimal example."  ;; description
		    'light  ;; Is it a light or dark theme.
                    'solarized-palette   ;; the palette from above
		    'solarized-palette-user ;; the user extra color from above
		    'solarized-palette-overrides) ;; the user paletee overrides from above

(provide 'solarized-theme)

;;; solarized-theme.el ends here
