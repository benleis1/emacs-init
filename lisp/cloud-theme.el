;;; cloud-theme.el --- Minimal Modus theme example -*- lexical-binding:t -*-
;;; Commentary:
;;; Code:

(require 'modus-themes)

(defcustom cloud-palette-user nil "Extra palette entries." :type '(repeat sexp) :group 'cloud-palette)
(defcustom cloud-palette-overrides nil "Palette overrides." :type '(repeat sexp) :group 'cloud-palette)

(defconst cloud-palette
  (modus-themes-generate-palette
   '((bg-main "#000000") (fg-main "#ffffff") (cursor "#cd749c")
     (bg-dim "#222827") (fg-alt "#e6ebe5") (fg-dim "#5d6f74")
     (red "#d5a8e3") (green "#9c75dd") (yellow "#9898ae")
     (blue "#654a96") (magenta "#625566") (cyan "#a9d1df")
     (term-purple "#8d6fcf") (term-purple-bright "#a58be3"))
   'cool
   modus-themes-vivendi-palette
   '((bg-region blue) (bg-mode-line-active blue) (modeline-info fg-main)
     (keyword green) (builtin red) (type red)
     (string cyan) (constant cyan-cooler) (variable green-warmer)
     (bg-term-black bg-main) (fg-term-black bg-main)
     (bg-term-black-bright fg-dim) (fg-term-black-bright fg-dim)
     (bg-term-white fg-alt) (fg-term-white fg-alt)
     (bg-term-white-bright fg-alt) (fg-term-white-bright fg-alt)
     (bg-term-blue term-purple) (fg-term-blue term-purple)
     (bg-term-blue-bright term-purple-bright)
     (fg-term-blue-bright term-purple-bright)
     (bg-term-green cyan-cooler) (fg-term-green cyan-cooler)
     (bg-term-green-bright cyan-warmer) (fg-term-green-bright cyan-warmer))))

(modus-themes-theme 'cloud 'modus-themes-cloud "Minimal example." 'dark
                    'cloud-palette 'cloud-palette-user 'cloud-palette-overrides)

(provide 'cloud-theme)

;;; cloud-theme.el ends here
