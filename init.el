;;; init.el --- Emacs configuration -*- lexical-binding: t; -*-
;; ```
;;  oooooooooooo
;;  `888'     `8
;;   888         ooo. .oo.  .oo.    .oooo.    .ooooo.   .oooo.o
;;   888oooo8    `888P"Y88bP"Y88b  `P  )88b  d88' `"Y8 d88(  "8
;;   888    "     888   888   888   .oP"888  888       `"Y88b.
;;   888       o  888   888   888  d8(  888  888   .o8 o.  )88b
;;  o888ooooood8 o888o o888o o888o `Y888""8o `Y8bod8P' 8""888P'
;; ```
;;
;; Author: Benjamin Leis

;;; Commentary:

;; I use Emacs for development, knowledge management and blogging. This configuration pushes the
;; boundaries of UX and workflow scripting with modern versions of Emacs.

;; ![sample screen](./images/sample-screen.png)
;;> basic UX

;; ## Quick Start
;;
;; ```
;; git clone https://github.com/benleis1/emacs-init.git ~/emacs-init
;; cd ~/emacs-init
;; ./install.sh              # or: ./install.sh -d /path/to/emacs.d
;; ```
;;
;; To try it out without touching your existing `~/.emacs.d`, install into a scratch directory
;; and point Emacs at it (Emacs 29+):
;;
;; ```
;; git clone https://github.com/benleis1/emacs-init.git ~/emacs-init
;; cd ~/emacs-init
;; ./install.sh -d ~/emacs-try
;; emacs --init-directory ~/emacs-try
;; ```
;;
;; ## Philosophy
;;
;; This generation of Emacs config files originally arose out of my migration to MacOS and
;; simultaneously realizing the value of git as a backing store. When starting over I decided to
;; reexamine my workflows and take advantage of some of the modern enhancements available in Emacs.
;; As a bonus this medium makes it easy to learn from and share with others. What follows are the
;; high level priorities that inform the decisions I've made throughout this file.
;;
;; Philosophically, I have strong instincts about how I want an editor to behave and part of the
;; appeal of Emacs is the ability to configure as deeply as I want. While I try to find the cleanest
;; mechanisms to do so, I will use advice and replace systems that don't meet my needs. The tradeoff
;; here is the possibility of more maintenance fixes from release to release. Periodically, I like to
;; revisit some of the larger decisions I've made. For example my current DAPE customizations have
;; become large and perhaps the public packages will catch up and then I'll return back to them.
;;
;; Unlike many other users who have shared their config files, I like using the mouse and even the
;; occasional menu rather than remembering key bindings for everything. So I've spent some time
;; trying to get Emacs to work more consistently for these modes. For example with flyspell on you
;; can right click and get a context menu with the possible spellings like in most other
;; applications.  Wherever possible I try to wire in useful help text to show when hovering. This
;; is most extensive in the modeline pieces.
;;
;; If possible I'll use built in functionality or packages that require minimal adaptation and just
;; a use-package declaration. If not I try to keep everything in one section by general
;; functionality area. Along these lines currently I prefer one larger file to a series of smaller
;; ones for both reading and modifying.  This may shift in the future but currently I only move code
;; out to a new file if it reaches a "sufficiently" large size. I also do not use a literate style
;; config file and prefer a code first strategy with embedded comments. However, I do want to
;; generate readable documentation and I accomplish that through consistent structured comments and
;; my own package, elispdoc, which takes an elisp file and builds markup out of it.
;;
;; Two areas in particular are key to many of my workflows. First, is imenu and imenu-list which I
;; use in multiple modes to see document structure and leave open on the right side at almost all
;; times. I've invested a fair amount of configuration tailoring this via custom indexing, styling
;; key mode maps, sorting and modeline changes. Second, is the completion framework which I have
;; increasingly found to be fundamental. I use the modern completion stack of vertico, orderless
;; marginalia and consult. And where needed I have added additional completion at point routines
;; like the ones I added for markdown tags.
;;
;; I have a work style where I want to have a manageable small set of files open in a tabbed format.
;; I'll save these to a desktop and reload them when I start things up again. I've plumbed save/load
;; desktop into the system menus and also extensively modified tab-line to fit my work flow.
;; Longterm if the need arises I plan to either integrate in bookmark+ or activities to save related
;; sets of these files. For now I have customized tab-line with "views" to facilitate this. See
;; https://github.com/benleis1/tab-plus for more details.
;;
;; Style-wise, I prefer a fairly minimal design theme. I'm currently using the folio theme which is
;; based on the builtin modus-themes and have changed most faces to just use the same default
;; foreground color or a bolder one for emphasis. I really only want color in critical locations.
;; Likewise, I currently have a very minimal custom mode line that only features segments I actually
;; use and leverages the hover help text to convey extra information like a full buffer file path.
;;
;; Normally I run a gui standalone Emacs as well as an Emacs server for terminal
;; mode editing. My typical alias setup:
;;
;; ```
;; # launcher for terminal Emacs alias
;; emacs='emacsclient -t -s default --alternate-editor='
;;
;;  # launcher for gui Emacs
;;  function gemacs() {
;;     /opt/homebrew/bin/emacs $* &
;;  }
;; ```
;;
;; ## Portability
;;   I have the config on github both for my own backup and as a
;;   way to share snippets and ideas.  I've worked to make this mostly reusable
;;   where reasonable but there is still some coupling to my own environment and
;;   workflow discussed below.
;;
;; ## Prerequisites
;;   Things you'll want in place before this config will load and work cleanly:
;;   - MacOS or ubuntu have been tested so far. MacOS is my primary environment.
;;   - Emacs 30 or later (31 preferred).
;;   - git on PATH -- elpaca (the package manager) clones both its own
;;     repo and every package's repo, including a handful pulled straight
;;     from GitHub rather than MELPA.
;;   - DejaVu Sans Mono Nerd Font installed (required). It's the startup font
;;     set in early-init.el, and a missing font makes Emacs fall back to a
;;     terminal frame instead of a GUI one. It also supplies the mode-line and
;;     Dired icons. To use another font, change `my-default-fixed-pitch-font'
;;     in early-init.el.
;;   - aspell installed (falls back to ispell if not found) for flyspell.
;;   - A Java installation reachable via `my-java-home` (defaults to a jenv
;;     path) plus jdtls on PATH if you want eglot's Java support.
;;   - For JUnit test debugging via dape/jdtls: vscode-java-test's bundle
;;     jars. Use `dape-java-fetch-test-bundle` to set this up.
;;   - pgformatter on PATH if you want the SQL formatting commands to work.
;;
;; ## Major areas configured
;; - Markdown
;; - Org
;; - Java
;; - Ediff
;; - Python (partly)
;; - SQL
;; - Ghostel terminal
;; - Flymake both UI and integration with Elisp
;; - Menu system
;; - Weather dashboard
;;

;; ![sample lsp screen](./images/lsp.png)
;;> eglot programming UX

;;
;; ## Installation

;; I have an optional `install.sh` script that will do basic symlinking of the Lisp files into the
;; emacs.d directory and other prerequisite checking.  Run `my-config-diagnostics` to check on
;; external dependencies once running.

;; ## File Layout
;;
;; ```
;; emacs-root/
;; ├── early-init.el
;; ├── init.el
;; ├── elpaca.lock
;; ├── install.sh
;; ├── lisp/
;; │   ├── macos.el
;; │   ├── linux.el
;; │   ├── modeline.el
;; │   ├── menu-config.el
;; │   ├── dape-java.el
;; │   ├── config-diagnostics.el
;; │   ├── speedbar-config.el
;; │   ├── weather-dash.el
;; │   └── local.el              (optional, yours, not in the repo)
;; └── tests/                    (ERT tests, not installed)
;; ```
;;
;; * `early-init.el` - runs before the GUI and package system start: startup fonts, GC and frame
;; settings.
;; * `init.el` - this file.  Nearly all configuration, grouped into sections by functional area.
;; * `lisp/` - modules that grew large enough to leave init.el, plus the hand written themes.
;;   * `macos.el` / `linux.el` - OS specific settings, loaded by `system-type`.
;;   * `modeline.el` - the custom mode line (see [doc](./docs/modeline.md)).
;;   * `menu-config.el` - menu bar reorganization (Help, Edit and Text menus) adapted from anju.
;;   * `dape-java.el` - Java debugging and JUnit test support on top of dape and jdtls.
;;   * `config-diagnostics.el` - `my-config-diagnostics`, which also runs standalone from install.sh.
;;   * `weather-dash.el` - a currently under development weather dashboard.
;;   * `*-theme.el` - hand written themes such as `modus-vivendi-matrix`.
;; * `elpaca.lock` - pinned package versions (see below).
;;
;; ## Elpaca Bootstrap and Maintenance

;; * `elpaca.lock` lives in the emacs.d directory and is tracked in git.  Bring it along when setting
;; up if you want to pin to the same package versions that I have run on.  It is only used if it exists;
;; without it, every package resolves to its latest version.

;; * To update the packages - run `elpaca-update-all`, then `M-x elpaca-write-lock-file` and give it
;; the path to emacs.d/elpaca.lock.  From Lisp the path argument is required:
;; `(elpaca-write-lock-file (locate-user-emacs-file "elpaca.lock"))`.

;; * The lockfile should also be refreshed after adding any new packages.

;; * If an update breaks something, `git checkout elpaca.lock` restores the previous pins; rebuild
;; the affected packages afterwards.

;; * `elpaca-log` is useful for debugging any package install failures.

;; * `elpaca-wait` appears at three points in this file on purpose.  Each one synchronizes package
;; installation before code that depends on those packages runs, so don't remove them.

;; ## Performance
;; * Using the elpaca lockfile and byte compiling the Lisp files will speed up startup times.
;; * See the profile section for more built in options for optimizing startup.
;; * I currently see start times around .6-.7 seconds. While another .1 seconds could be saved by not
;; doing an elpaca-wait at the end of this file, I prefer the consistency that synchronization provides

;; ## Theming and Faces
;; * folio is the current default theme. [Link](https://github.com/kn66/folio-theme.el) and set in the
;; the  [modus theme](https://protesilaos.com/emacs/modus-themes) configuration section.
;; * `load-theme` has been set to first unload any active themes and then activate the chosen new theme.
;; * Do not generally update faces directly and instead tweak the modus palette overrides:
;; `modus-themes-common-palette-overrides` for all themes, or a per-theme variable such as
;; `folio-theme-palette-overrides`, `modus-vivendi-palette-overrides` or `nano-like-palette-overrides`.
;; * Margin color follows the theme background: gray for dark themes and tan for light ones.  It is
;; set through the `bg-margins` palette entry in `load-theme` advice (see `my-theme-margin-color`).  The
;; first guess comes from the theme name (vivendi = dark); once the theme has loaded, a hook corrects
;; it from the real background mode and reloads if the guess was wrong.
;; * Face tweaks that the modus palette cannot express are applied in the `enable-theme-functions`
;; hook in the modus section (e.g. tab-line inactive/modified colors, folio's `mode-line-highlight`,
;; imenu highlight and modeline position faces).  Add any new per-theme face fixes there.
;; * Any themes directly installed in the emacs.d/lisp directory are assumed to be hand written and
;; trusted. `load-theme` skips the "Loading a theme can run Lisp code" prompt for them. Currently
;; these are `modus-vivendi-matrix` (see [doc](./docs/modus-vivendi-matrix.md)) and
;; `modus-vivendi-embers`. All other themes, such as folio should be loaded via elpaca.

;; ## UX
;; * Buffers are shown in a heavily customized `tab-line` organized into "views": named sets
;; of buffers, each with its own tab list. For more detailed explanations of the tabbing system see:
;; https://github.com/benleis1/tab-plus
;; * For more detailed explanations of the modeline see:
;; [doc](./docs/modeline.md)
;; * Key bindings:
;; * `C-<tab>` / `C-S-<tab>` - next / previous tab
;; * `s-]` / `s-[` - next / previous view
;; * `C-\` - toggle the imenu-list sidebar
;; * `C-c m` - toggle the popup menus.

;; ![](./images/menu+weather.png)
;; > popup menu

;; ## Customization and Local Overrides
;; Several places exist where you can change behavior without editing this file, which keeps `git pull`
;; clean.  They load in this order:

;; 1. `early-init.el` variables - `my-default-fixed-pitch-font` and `my-default-font-size`.  Edit
;;    these there since they must be set before the first frame is created.
;; 2. `custom.el` (emacs.d/custom.el) - where the Emacs Customize interface writes.  It is loaded
;;    after the theme and OS files, if it exists.  I mostly avoid Customize and set values directly
;;    in this file with default values that can be overridden.
;; 3. `lisp/local.el` (emacs.d/lisp/local.el) - an optional file loaded at the very end of init.el,
;;    after everything else is defined, so it can override any setting or add private or
;;    machine specific code.  It is not part of the repo; create it yourself.  For example:
;;
;;    ```
;;    ;; -*- lexical-binding: t; -*-
;;    (setq my-org-root "~/Documents/org")
;;    (setq my-java-home "/usr/lib/jvm/java-21-openjdk")
;;    ```
;;
;; Variables worth knowing about:
;; * `my-org-root` - directory holding org files, agenda, capture and meeting files (default `~/org`).
;; * `my-java-home` - JDK used by jdtls and Java tooling.  Setting it through Customize or
;;   `customize-set-variable` also updates the dependent jdtls settings; a plain `setq` in local.el
;;   after startup will not, so use `customize-set-variable` there.
;; * `my-max-auto-revert-size` - largest file that global auto-revert will watch.
;; * `my-ghostel-escape-timeout` - delay for distinguishing a bare escape from an escape sequence
;;   in ghostel terminals.
;; * `my-default-fixed-pitch-font`, `my-default-font-size` - startup font (early-init.el).

;; ## Everything else

;; What follows is an autogenerated table of contents and then the fully commented configuration
;; code. Major sections often have writeups about functionality, and I try to comment along the way
;; in a "literate" style about design and implementation decisions.
;;
;; Further writeups live in the docs directory:
;; * [lsp-mode](./docs/lsp-mode.md) - the migration from lsp-mode to eglot and some of the challenges.
;; * [modeline](./docs/modeline.md) - an in-depth look at the modeline code.
;; * [flymake](./docs/flymake.md) - adapting flymake to work with elisp files in particular.
;; * [menu-config](./docs/menu-config.md) - the rationale behind how I modified the menus.

;;; Code:

;; Define an ignore macro that doesn't even evaluate the argument. This is useful for
;; display purposes when using elispdoc rather than commenting whole regions out.
(defmacro my-ignore (_form) "Ignore whatever follows." )

;; Set up basic paths for the lisp subdirectory and themes before any are required. For now,
;; install.sh symlinks themes and custom modules like mode-line all in the same lisp subdirectory.
;; This directory must be manually compiled once.
(eval-and-compile
  (add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory)))
(add-to-list 'custom-theme-load-path (expand-file-name "lisp" user-emacs-directory))
;; `trusted-content-p' compares the symlink-resolved, `abbreviate-file-name'd path, so files in
;; lisp/ that are symlinks into other checkouts must be listed by their truenames.
(let ((lisp-dir (file-name-as-directory (expand-file-name "lisp" user-emacs-directory))))
  (setq trusted-content
        (cons (abbreviate-file-name lisp-dir)
              (mapcar (lambda (file) (abbreviate-file-name (file-truename file)))
                      (seq-filter #'file-symlink-p
                                  (directory-files lisp-dir t "\\.el\\'"))))))

;;; Byte-compile warning fixups

;; The predeclarations that keep this file warning-clean live in lisp/compile-declarations.el.
;; They have to be spliced into this file (a `require' would not carry bare `defvar' or
;; `declare-function' across files), hence the macro.
(eval-and-compile
  (defmacro my-include-declarations ()
    "Expand to the forms in lisp/compile-declarations.el, or nil when not compiling."
    (when (bound-and-true-p byte-compile-current-file)
      (let ((file (expand-file-name "lisp/compile-declarations.el" user-emacs-directory))
            forms)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (condition-case nil
              (while t (push (read (current-buffer)) forms))
            (end-of-file nil)))
        `(progn ,@(nreverse forms))))))
(my-include-declarations)

;;; Profiling
;; The profiling machinery (`my-toggle-profiler', `my-profile-mark', `emacs --profile-init' support)
;; lives in early-init.el. This no-op fallback only matters when init.el is loaded without
;; early-init.el, e.g. `emacs -Q --batch -l init.el' for tests, where the `my-profile-mark' calls
;; below would otherwise hit a void function.

(declare-function my-profile-mark "early-init")
(unless (fboundp 'my-profile-mark)
  (defun my-profile-mark (_name)))

(eval-when-compile (require 'cl-lib))

(my-profile-mark "Package setup")
;;; Package setup

;; Current packages are managed via Elpaca which allows loading directly from git where needed and
;; also does asynchronous installation. The elpaca lock file should be used both for predictable
;; package versions but also to short circuit version resolution which can take measurable time.
;;
;; What follows from here is the elpaca bootstrap -- verbatim from the installed elpaca's own
;; doc/installer.el (progfolio/elpaca), not a memorized/older copy, since the internal var names
;; (`elpaca-sources-directory', `elpaca-activate') have changed across elpaca releases.
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Use the version lock file if it exists.  To regenerate elpaca.lock after intentionally upgrading
;; packages: (elpaca-write-lock-file (locate-user-emacs-file "elpaca.lock")).
(when (file-exists-p (locate-user-emacs-file "elpaca.lock"))
  (setq elpaca-lock-file (locate-user-emacs-file "elpaca.lock")))

;; use-package has been part of core emacs since version 29 so I assume its OK
;; to just require it.
(require 'use-package)

;; Bridge elpaca into use-package's :ensure keyword and make elpaca+its
;; use-package integration ready before any use-package form below runs.
(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setq use-package-always-ensure t))
;; The async native-comp child starts with -Q, so without this it expands
;; use-package forms (e.g. in macos.el) into a bare `require' that runs before
;; elpaca has activated the package. Mirror the setup above in the child.
(setq native-comp-async-env-modifier-form
      '(progn (require 'elpaca)
              (require 'elpaca-use-package)
              (elpaca-use-package-mode)
              (setq use-package-always-ensure t)))
(my-profile-mark "elpaca-wait 1 (elpaca-use-package)")
(elpaca-wait)
(my-profile-mark "Package setup (after elpaca-wait 1)")

;; early on setup follow-symlinks to true for loaded files
(setq vc-follow-symlinks t)

;;; Customizations

(my-profile-mark "Font setup")
;;; Font setup
;; This needs to be done prior to theme setup.
;; Note: font sets are to some extent os dependent

;; Mixed-pitch mode. I use this in markdown and org modes currently.
;; `my-default-fixed-pitch-font' is defined in early-init.el.  This fallback (keep the value in sync)
;; only matters when init.el is loaded without early-init.el, e.g. `emacs -Q --batch -l init.el'
;; for tests, where the use-package blocks below would otherwise hit a void variable.
(defvar my-default-fixed-pitch-font "DejaVuSansM Nerd Font"
  "Default fixed-pitch font family.")
(defvar my-default-variable-pitch-font (if (eq system-type 'gnu/linux) "Sans" "Helvetica")
  "Default variable-pitch font family.")

;; I like using a 1.3 scaled version of the system UI font for the tabs on MacOS.
(when (eq system-type 'darwin)
  (custom-set-faces
   '(tab-line ((t :family ".AppleSystemUIFont" :height 1.3))))

  (custom-set-faces
   '(tab-line-active ((t :family ".AppleSystemUIFont" :height 1.3))))

  (custom-set-faces
   '(tab-line-inactive ((t :family ".AppleSystemUIFont" :height 1.3)))))

;; No italics for non-file buffers in the tab-line.
(custom-set-faces
 '(tab-line-tab-special ((t :slant normal))))

;; Expand the default font height enough that emacs looks normal when opened.
(set-face-attribute 'default nil :height 160)

;; Tooltips are set to 1.3 for readability
(set-face-attribute 'tooltip nil :height 1.3)

(use-package mixed-pitch
  :ensure t
  :init
  (set-face-attribute 'variable-pitch nil
                      :font my-default-variable-pitch-font
                      :height 1.0)

  ;; Ensure the fixed-pitch face strictly inherits from the default font
  (set-face-attribute 'fixed-pitch nil
                      :inherit 'default)

  ;; Leave cursor-type alone; don't let mixed-pitch swap it to a bar cursor.
  (setq mixed-pitch-variable-pitch-cursor nil)

  :config
  (dolist (face '(typst-ts-markup-raw-indicator-face
                  typst-ts-markup-raw-blob-face
                  typst-ts-markup-rawblock-indicator-face
                  typst-ts-markup-rawblock-lang-face
                  typst-ts-markup-rawblock-blob-face
                  typst-ts-markup-rawspan-indicator-face
                  typst-ts-markup-rawspan-blob-face))
    (add-to-list 'mixed-pitch-fixed-pitch-faces face))

  :hook ((org-mode . mixed-pitch-mode)
	 (markdown-mode . mixed-pitch-mode)
	 (typst-ts-mode . mixed-pitch-mode)))

(my-profile-mark "modus theme configuration")
;;; Modus theme configuration.

;;
;; Color name redirection for use with custom faces
;; requires manual editing of custom-set-faces or modus definitions
;; to  use i.e with the  ` back tick operator.
;;

(defvar margin-tan-bg "#EEE8D5")
(defvar margin-gray-bg "gray20")
(defvar margin-light-gray-bg "gray95")

;; Margin color by background: dark -> gray, light -> tan.
;; A theme's `theme-properties' only exist once it has loaded, so on its
;; first load fall back to the modus naming convention (vivendi = dark).
(defun my-theme-margin-color (theme)
  "Define the color used in the left hand margin for the THEME."
  (if (or (modus-themes--background-p theme 'dark)
          (string-match-p "vivendi" (symbol-name theme)))
      margin-gray-bg
    margin-tan-bg))

;; Disable all previously loaded themes before loading another one.
(advice-add 'load-theme :before
            (lambda (theme &rest _varargs)
              (mapc #'disable-theme custom-enabled-themes)
              (setf (alist-get 'bg-margins modus-themes-common-palette-overrides)
                    (list (my-theme-margin-color theme)))))

;; Themes in `user-emacs-directory'/lisp are mine; skip the "Loading a theme can run Lisp code"
;; prompt, whose per-edit hash check otherwise fires after every tweak.
(defconst my-local-theme-dir (expand-file-name "lisp" user-emacs-directory))

(advice-add 'load-theme :filter-args
            (lambda (args)
              (if (file-exists-p (expand-file-name (format "%s-theme.el" (car args)) my-local-theme-dir))
                  (list (car args) t (nth 2 args))
                args)))

;; The untrusted-theme prompt leaves the theme's temp buffer dead, so
;; `load-theme' would `eval-buffer' an unrelated buffer.  Re-create it.
(advice-add 'custom-theme-load-confirm :around
            (lambda (orig hash)
              (let ((buf (current-buffer))
                    (text (buffer-string))
                    (lexical lexical-binding))
                (prog1 (funcall orig hash)
                  (unless (buffer-live-p buf)
                    (set-buffer (get-buffer-create " *custom-theme-restore*"))
                    (erase-buffer)
                    (insert text)
                    (setq lexical-binding lexical))))))

;; Once the theme has loaded its real `:background-mode' is known. If the
;; name-based guess above picked the wrong margin color, fix it and reload.
(add-hook 'enable-theme-functions
          (lambda (theme)
            (when (and (get theme 'theme-properties)
                       (not (equal (car (alist-get 'bg-margins modus-themes-common-palette-overrides))
                                   (my-theme-margin-color theme))))
              (load-theme theme t))))

;; These mostly global level changes make switching around easier between themes
;; They preserve the tabbing styling I use and mute the colors a bit.
;; The consequence of moving over to modus is the need to not generally customize faces in
;; custom.el.

;; Specifically:
;; * Override all modus themes to use the background color from tab-line
;; * This keeps visual parity with what I currently use
;; * Make headers all the same color as foreground

(setq modus-themes-common-palette-overrides
      `((bg-margins ,margin-tan-bg)  ;; common setup for a color alias to override.
	(bg-tab-bar bg-margins)
        (bg-tab-current bg-main)
        (bg-tab-other bg-margins)
	(bg-line-number-inactive bg-margins)

	;; A highlight emphasis color
	(fg-hl-emphasis  "DarkOrange2")

	;; Wire it to the imenu highlight
	(fg-hl-imenu  fg-hl-emphasis)

	;; Hotkey letters in the tui-menus drop-down menus
	(fg-menu-hotkey fg-hl-emphasis)

	;; Use it also for current date
	(date-now fg-hl-emphasis)

	;; Tone down the headings: use the default foreground instead
        ;; of the theme's per-level accent colors.
        (fg-heading-0 fg-main)
        (fg-heading-1 fg-main)
        (fg-heading-2 fg-main)
        (fg-heading-3 fg-main)
        (fg-heading-4 fg-main)
        (fg-heading-5 fg-main)
        (fg-heading-6 fg-main)
        (fg-heading-7 fg-main)
        (fg-heading-8 fg-main)

	;; tone down code blocks
	(bg-prose-block-contents unspecified)
	(bg-prose-code unspecified)
        (bg-prose-block-delimiter unspecified)
        (fg-prose-block-delimiter fg-dim)

	;;diffs - duplicate modus deuteranopia colors (I don't like red/green)
	(bg-added             bg-yellow-subtle)
        (bg-added-faint       bg-yellow-faint)
        (bg-added-refine      bg-yellow-refine)
        (bg-added-intense     bg-yellow-intense)
        (fg-added             yellow)
        (fg-added-intense     yellow-intense)
        (bg-removed           bg-blue-subtle)
        (bg-removed-faint     bg-blue-faint)
        (bg-removed-refine    bg-blue-refine)
        (bg-removed-intense   bg-blue-intense)
        (fg-removed           blue)
        (fg-removed-intense   blue-intense)

	;; default red-syntax is too close to error
	(warning  yellow-syntax)

	;; Lighter ANSI "white" (LightGray) so pspg's cursor/status bars in ghostel aren't dark.
	(bg-term-white "#e0e0e0")
	(fg-term-white "#e0e0e0")

	))

;; enable fixed fonts for code and variable for text
(setq modus-themes-mixed-fonts t)

;; bold works well for coding faces
(setq modus-themes-bold-constructs t)

;; Tone down the cursor specifically for modus-operandi-tinted.
(setq modus-operandi-tinted-palette-overrides
      '((cursor "gray60")
	(comment fg-main)
	(keyword yellow-intense)
	(bg-completion bg-yellow-nuanced)
	))

;; Specific folio theme overrides
(setq folio-theme-palette-overrides
      ;; headers need some color and overlines stripped
      `(
	(bg-margins ,margin-tan-bg)
	(bg-heading-2 unspecified)
	(overline-heading-1 unspecified)
        (overline-heading-2 unspecified)
	(overline-heading-3 unspecified)
        (overline-heading-4 unspecified)
	(bg-prose-block-contents bg-tab-bar)

	;; Menu hotkeys in blue rather than the orange emphasis color
	(fg-menu-hotkey red-intense)

	;; I like a slightly bolder mode-line background
	(bg-mode-line-active "gray75")
	(bg-mode-line-emphasis "gray85")

	;; paren-matching
	(fg-paren-match red)
	(bg-paren-match bg-red-intense)

	;; highlight
	(bg-completion yellow-soft)

	;; Current set of coding keyword color selections.
	(keyword green-warmer)
	(type unspecified)
	(fnname yellow-cooler)
	(fnname-call unspecified)

	;; Solarized blue/green for terminal (ghostel) ANSI colors only for legibility in the prompt.
	(bg-term-blue "#268bd2")
	(fg-term-blue "#268bd2")
	(bg-term-blue-bright "#268bd2")
	(fg-term-blue-bright "#268bd2")
	(bg-term-green "#859900")
	(fg-term-green "#859900")
	(bg-term-green-bright "#859900")
	(fg-term-green-bright "#859900")
	))

(setq modus-vivendi-palette-overrides
      `((bg-mode-line-emphasis "gray50")
	(fg-hl-imenu magenta-cooler)
	))

(setq nano-like-palette-overrides
      `((bg-margins "gray95")
	))

;; Give nano-like its own fixed/variable-pitch fonts (relies on
;; `modus-themes-mixed-fonts', set above, actually using `fixed-pitch' and
;; `variable-pitch'). Revert to the unspecified/default family otherwise.

(defvar my-nano-fixed-pitch-font "Roboto Mono for Powerline"
  "Fixed-pitch font family used while the nano-like theme is active.")
(defvar my-nano-variable-pitch-font "Fira Code"
  "Variable-pitch font family used while the nano-like theme is active.")

;; Loop through all the buffers and force mixed-pitch-mode ones to reload.
(defun my-reload-fonts ()
  "Reload all of the fonts for every buffer."
  (interactive)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (bound-and-true-p mixed-pitch-mode)
	(mixed-pitch-mode 1)))))

;; Add the font changes onto the enable theme hook
(add-hook 'enable-theme-functions
          (lambda (theme)
            (if (eq theme 'nano-like-modus)
                (progn
		  (set-face-attribute 'default nil :family my-nano-fixed-pitch-font)
                  (set-face-attribute 'fixed-pitch nil :family my-nano-fixed-pitch-font)
                  (set-face-attribute 'variable-pitch nil :family my-nano-variable-pitch-font)
		  (my-reload-fonts))
              (progn
		(set-face-attribute 'default nil :family my-default-fixed-pitch-font)
                (set-face-attribute 'fixed-pitch nil :family my-default-fixed-pitch-font)
                (set-face-attribute 'variable-pitch nil :family my-default-variable-pitch-font)
		(my-reload-fonts)
		))

	    ;; I'd like to have select on the modeline change the foreground rather than
	    ;; than the background and that needs a custom hook.
	    (when (eq theme 'folio)
	      (set-face-attribute 'mode-line-highlight nil :foreground "DarkOrange4"
				  :background 'unspecified))

	    ;; I have my own handling for tab line modified outside of modus
	    (if (facep 'tab-line-tab-modified)
		(set-face-attribute 'tab-line-tab-modified nil :foreground 'unspecified))

            ;; Additional color overrides modus doesn't control by default
	    (if (facep 'tab-line-tab-inactive)
		(set-face-attribute 'tab-line-tab-inactive nil :foreground
				    (modus-themes-get-color-value 'fg-alt t)))

	    (if (facep 'my-hl-imenu-face)
		(set-face-attribute 'my-hl-imenu-face nil :foreground
				    (modus-themes-get-color-value 'fg-hl-imenu t)))

	    (if (facep 'my-modeline-position-face)
		(set-face-attribute 'my-modeline-position-face nil :background
				    (modus-themes-get-color-value 'bg-mode-line-emphasis t)))))

;; Currently folio is my main theme.
(use-package folio-theme
  :vc (:url "https://github.com/kn66/folio-theme.el")
  :config
  (load-theme 'folio t))

(use-package nano-like-modus-theme
  :vc (:url "https://github.com/benleis1/nano-like-modus-theme"))

(defvar my-alpha-frame-params nil
  "Frame parameters enabling transparency/blur; set by macos.el / linux.el.")

(defvar my-alpha-frame-reset-params '((alpha-background . 1.0))
  "Frame parameters restoring an opaque frame; OS files may override it.")

(defun my-alpha-blend--apply (sym val)
  "`:set' function for `my-alpha-blend': update new and existing frames.
SYM is the variable and VAL its new value."
  (set-default sym val)
  (let ((params (if val my-alpha-frame-params my-alpha-frame-reset-params)))
    (dolist (p params)
      (setf (alist-get (car p) default-frame-alist) (cdr p)))
    (dolist (f (frame-list))
      (modify-frame-parameters f params))
    (when (fboundp 'my-modeline--sync-file-icon-face)
      (my-modeline--sync-file-icon-face))
    (force-mode-line-update t)))

(defcustom my-alpha-blend nil
  "Non-nil means frames get transparency/blur.
The modeline glyphs are blended to match. Change it with `setopt' or
`customize-set-variable' to update live frames; `setq' does not."
  :type 'boolean
  :group 'frames
  :set #'my-alpha-blend--apply)

;; OS-specific config lives in macos.el (homebrew exec-path, ns-auto-titlebar,
;; pbcopy/paste, appt sound) and linux.el (wl-copy clipboard, appt sound).
;; Loaded here, after elpaca/use-package are ready.
(cond ((eq system-type 'darwin)
       (load "macos"))
      ((eq system-type 'gnu/linux)
       (load "linux")))
(add-hook 'emacs-startup-hook
          (lambda ()
            (when my-alpha-blend
              (my-alpha-blend--apply 'my-alpha-blend my-alpha-blend))))

;; See https://www.gnu.org/software/emacs/manual/html_node/emacs/Easy-Customization.html
;; All customizations are stored on the side in custom.el
;; In general, I try to avoid usage and declare directly here instead.
(setq custom-file (concat user-emacs-directory "custom.el"))
(when (file-exists-p custom-file)
  (load custom-file))

(my-profile-mark "Basic Appearance and startup")
;;; Basic Appearance and startup
;; A set of configurations related to display style that are not covered by themes or faces.

;; Make things silently start.
(setq inhibit-splash-screen t
      inhibit-startup-screen t
      initial-buffer-choice nil
      initial-scratch-message "")

;; Initial major mode is text for new buffers
(setq-default major-mode 'text-mode)
;; break paragraphs on after 100 characters.
(setq-default fill-column 100)
;; Box cursor everywhere.
(setq-default cursor-type 'box)

;; turn off menu mode in text mode to save space
(unless (display-graphic-p)
  (menu-bar-mode 0))

;; Tool bar is already disabled via `default-frame-alist' in early-init.el.

;; Emacs works really hard to be incredibly compatible out-of-the-box
;; with a wide variety of languages. That comes at the cost of a
;; little performance. These tell Emacs to assume left-to-right text
;; in all buffers.
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; turn on scroll bars when in window mode
;; testing on-demand scroll bar
;; Use the normal right click brings up a context menu
;; Add a faint window divider
(declare-function mouse-shift-adjust-mode "mouse")
(when (display-graphic-p)
  (use-package on-demand-scroll-bar
    :vc (:url "https://github.com/florommel/on-demand-scroll-bar")
    :config
    ;; Folded ilist entries are invisible overlays, so window-end falls short of point-max
    ;; and the package wrongly shows the bar when the window is fitted to the content.
    ;; Exclude ilist from the package's check and run our own that uses
    ;; `pos-visible-in-window-p', which accounts for invisible text.
    (add-to-list 'on-demand-scroll-bar-exclude-major-modes 'ilist-plus-major-mode)
    (defun my-ilist-scroll-bar-update (&rest _)
      (dolist (frame (frame-list))
        (dolist (window (window-list frame t))
          (with-current-buffer (window-buffer window)
            (when (derived-mode-p 'ilist-plus-major-mode)
              (let ((bar (unless (and (= (window-start window) (point-min))
                                      (pos-visible-in-window-p (point-max) window))
                           'right)))
                (unless (eq bar (nth 2 (window-scroll-bars window)))
                  (set-window-scroll-bars window scroll-bar-width bar)
                  (force-window-update window))))))))
    (advice-add 'on-demand-scroll-bar--update :after #'my-ilist-scroll-bar-update)
    (on-demand-scroll-bar-mode 1))

  (context-menu-mode)
  ;; mouse-shift mode to allow shift-left click regions when  its available.
  (when (>= emacs-major-version 31)
    (mouse-shift-adjust-mode))

  ;; Add dividers on the right and bottom
  (setq window-divider-default-places t)
  ;; Set the width of the dividers. Thicker for vertical.
  (setq window-divider-default-right-width 8
	window-divider-default-bottom-width 4)
  (window-divider-mode 1)

  ;; Draw tooltips directly - they look better
  (setq use-system-tooltips nil)
  )

(my-ignore (setq scroll-conservatively 10))
;; don't allow overscrolling.

;; Smooth pixel-based scrolling so tall images in markdown don't make
;; page up/down jump.
;; Nothing is activated or bound until a graphical frame exists, so this also
;; works for daemons and terminal-first sessions.
(declare-function pixel-scroll-interpolate-down "pixel-scroll")
(declare-function pixel-scroll-interpolate-up "pixel-scroll")
(defun my-pixel-scroll-setup (&optional frame)
  "Enable pixel scrolling and its keybindings once a graphical FRAME exists."
  (when (and (display-graphic-p frame)
             (not (bound-and-true-p pixel-scroll-precision-mode)))
    (pixel-scroll-precision-mode 1)
    (setq pixel-scroll-precision-interpolate-page t)
    (keymap-global-set "<next>"  #'pixel-scroll-interpolate-down)
    (keymap-global-set "<prior>" #'pixel-scroll-interpolate-up)
    (keymap-global-set "C-v"     #'pixel-scroll-interpolate-down)
    (keymap-global-set "M-v"     #'pixel-scroll-interpolate-up)

    ;; pixel-scroll-precision-mode-map binds <next>/<prior> itself, which beats
    ;; ghostel's local map, so PgUp/PgDn never reach the terminal (e.g. in less).
    (add-hook 'ghostel-mode-hook
              (lambda ()
                (let ((map (copy-keymap pixel-scroll-precision-mode-map)))
                  (define-key map [next] nil)
                  (define-key map [prior] nil)
                  (setq-local minor-mode-overriding-map-alist
                              (list (cons 'pixel-scroll-precision-mode map))))))))

(my-pixel-scroll-setup)
(add-hook 'after-make-frame-functions #'my-pixel-scroll-setup)

;; Use winner mode by default for managing window configurations
;; particularly useful when popping up a 2nd or 3rd window and
;; wanting to go back to the previous config.
(winner-mode 1)

;; Typing over an active selection should replace it, like every other app.
(delete-selection-mode 1)

;; Generally remove trailing white space except on markdown where trailing space is meaningful
(defun my-before-save-hook ()
  "Hook that takes care of removing trailing whitespace for most modes."
  (unless (equal major-mode 'markdown-mode)
    (delete-trailing-whitespace)))

(add-hook 'before-save-hook #'my-before-save-hook)

;; Auto complete on tab if not at start of line in modes
;; where tab auto indents
(setq tab-always-indent 'complete)
(add-to-list 'completion-styles 'initials t)

;; Override the default value so isearch is always full screen. If set too low emacs
;; tries to render less
(setq baud-rate 19200)
;; turn on M-< M-> inside isearch.
(setq isearch-allow-motion t)

;; Use short y or no prompts.
(setopt use-short-answers t)

;; Revert most buffers when the underlying file has changed
(setopt auto-revert-avoid-polling t)
(my-ignore (setopt auto-revert-interval 5))
(setopt auto-revert-check-vc-info t)
(global-auto-revert-mode 1)

;; Ignore attribute-only file notifications.  With `auto-revert-check-vc-info',
;; each one runs `vc-refresh-state' -> git, and git reading a modified file
;; changes its atime, which fires another kqueue attrib event: a ~25/s loop of
;; synchronous git calls that starves the UI.  Real edits arrive as `changed'.
(define-advice auto-revert-notify-handler (:around (orig event) my-ignore-attrib)
  "Drop `attribute-changed' EVENTs to break the git/atime feedback loop."
  (unless (eq (nth 1 event) 'attribute-changed)
    (funcall orig event)))

;; Define a size threshold currently 50 megabytes in bytes) for autorevert
;; larger files will be managed manually. These are typically logs which may
;; be live and constantly reloading them is disruptive.
(defcustom my-max-auto-revert-size (* 50 1024 1024)
  "Maximum file size in bytes to allow auto-reverting."
  :type 'integer
  :group 'environment)

;; Function to check if the file is small enough to be considered stale/revertible
(defun my-skip-large-files-stale-p (buffer)
  "Check if the BUFFER is too large for auto revert.
Customize the thresholds via `my-max-auto-revert-size'."
  (let* ((filename (buffer-file-name buffer))
	 (size (and filename (nth  7 (file-attributes filename)))))
    (and size (> size my-max-auto-revert-size))))

(setq-default global-auto-revert-ignore-buffer #'my-skip-large-files-stale-p)

;; Save history of minibuffer: future invocations will have recently-used
;; selections sorted first
(savehist-mode)

;; Remember the cursor position as well.
(save-place-mode)

;; Revert Dired and other buffers
(customize-set-variable 'global-auto-revert-non-file-buffers t)

;; Enable mouse in text mode
;; Note: this removes iterm2 cut and paste integration so we add advice later on to call pbcopy
;; after copying to the kill ring
(unless (display-graphic-p)
  (require 'mouse)
  (xterm-mouse-mode t))

;; Setup recent files mode - this is much more in use now that I have consult
;; `recentf-auto-cleanup' defaults to `mode', which runs a synchronous
;; `recentf-cleanup' pass (stat-checking every entry in the saved list)
;; the moment `recentf-mode' turns on -- measured ~49ms total, of which
;; ~23ms is the cleanup itself (the rest is just loading the saved list).
;; Deferring cleanup to 30s idle keeps it fully automatic but takes it
;; off the startup critical path.
(use-package recentf
  :ensure nil
  :config
  (setq recentf-auto-cleanup 30)
  (recentf-mode 1)
  (setq recentf-max-menu-items 25)
  (setq recentf-max-saved-items 50)

  ;; Every 10 minutes up date the list since I usually either run the server or keep
  ;; the gui app open for long periods of time
  (run-at-time nil 600 'recentf-save-list))

;; Switch focus to help windows when they come up and kill rather than bury them when you quit
(setq help-window-select t)
(setq quit-window-kill-buffer t)

(my-profile-mark "backup and autosave")
;;; Backup and autosave.
;; Put old version in .saves under .emxacs.d and disable autosaves.

;; Define a directory for auto-save and backup files
(defconst my-save-folder (file-name-as-directory (locate-user-emacs-file ".saves")))

;; Ensure the directory exists
(unless (file-exists-p my-save-folder)
  (make-directory my-save-folder t))

(setq
 auto-save-file-name-transforms `((".*" , my-save-folder t))
 backup-by-copying t      ; don't clobber symlinks
 backup-directory-alist
 `(("." . ,my-save-folder))    ; don't litter my fs tree
 delete-old-versions t
 kept-new-versions 6
 kept-old-versions 2
 version-control t)

;; Lock files (.#filename) are a separate mechanism from auto-save/backup and
;; by default always land next to the original file; redirect them into
;; .saves too.
(setq lock-file-name-transforms `((".*" , my-save-folder t)))

;; alternative strategy - just turn off auto-save.
;;(setq auto-save-default nil)

(setq auto-save-default t)

;; Zone / screensaver is whimsical but its built-in and lightweight,
(my-ignore (when (display-graphic-p)
	     (use-package zone
	       :ensure nil ; Built-in package
	       :config
	       ;; 1 hour
	       (zone-when-idle 3600))))

;; Brief pulse/highlight for various motions
(use-package pulsar
  :ensure t
  ;; Loaded at the first idle moment instead of at startup; saves ~7 ms.
  :defer 1
  :init
  ;; Alias resolution walks the whole obarray each time `pulsar-mode' turns on in a buffer, which
  ;; is costly. Do it once, before the global mode is enabled below.
  (setq pulsar-resolve-pulse-function-aliases nil)
  :config
  (pulsar-resolve-function-aliases)
  (pulsar-global-mode 1)
  (setq pulsar-delay .1)
  (setq pulsar-iterations 15)
  (setq pulsar-face 'pulsar-cyan)
  (setq pulsar-region-face 'pulsar-yellow)
  (setq pulsar-highlight-face 'pulsar-magenta)
  ;; explicit pulse needed because clicking on an entry in ilist is just a push-button and that's too
  ;; generic for the pulsar-pulse-functions list
  (add-hook 'ilist-plus-after-jump-hook #'pulsar-pulse-line t)
  ;; Likewise, clicking a diagnostic runs `push-button', not a command pulsar watches.
  (advice-add 'flymake-goto-diagnostic :after (lambda (&rest _) (pulsar-pulse-line))))

(my-profile-mark "Dired")
;;; Dired

;; nerd icons setup.
;; These are used by my-modeline (see modeline.el) and nerd-icons-dired; color
;; adjustments need to be done prior to loading either.
(use-package nerd-icons
  :config
  ;; set the nerd icon color for lisp mode prior to starting up. Yellow doesn't read well.
  (add-to-list 'nerd-icons-mode-icon-alist
               '(lisp-interaction-mode nerd-icons-sucicon "nf-custom-emacs" :face nerd-icons-green))

  (defun my-show-file-icons ()
    "Show the dir/regexp/extension icon mappings used by `nerd-icons-icon-for-dir' and `-for-file'."
    (interactive)
    (with-current-buffer (get-buffer-create "*nerd-icon-map*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "\n== special-case dirs (checked first by nerd-icons-icon-for-dir) ==\n")
        (dolist (e '(("remote path"         nerd-icons-codicon "nf-cod-remote")
                     ("symlink"             nerd-icons-codicon "nf-cod-file_symlink_directory")
                     ("git submodule"       nerd-icons-codicon "nf-cod-file_submodule")
                     ("contains .git (repo)" nerd-icons-octicon "nf-oct-repo")))
          (insert (format "%s  %-24s %s\n"
                          (funcall (nth 1 e) (nth 2 e))
                          (car e) (nth 2 e))))
        (dolist (tbl '(nerd-icons-dir-icon-alist
                       nerd-icons-regexp-icon-alist
                       nerd-icons-extension-icon-alist))
          (insert (format "\n== %s ==\n" tbl))
          (dolist (e (symbol-value tbl))
            (insert (format "%s  %-24s %s\n"
                            (apply (nth 1 e) (nth 2 e) (nthcdr 3 e))
                            (car e) (nth 2 e)))))
        (goto-char (point-min))
        (special-mode))
      (pop-to-buffer (current-buffer))))

  (defun my-show-nerd-icon-for-file (file)
    "Show the icon nerd-icons picks for FILE, and which rule chose it.
Directories follow `nerd-icons-icon-for-dir' (remote, symlink, submodule and
.git rules first); anything else follows `nerd-icons-icon-for-file'."
    (interactive "FFile: ")
    (let* ((case-fold-search nil)
           (path (expand-file-name file))
           (name (file-name-nondirectory (directory-file-name path)))
           (isdir (or (directory-name-p file) (file-directory-p path)))
           icon spec why)
      (if isdir
          (let ((entry (assoc (file-name-base (directory-file-name path))
                              nerd-icons-dir-icon-alist #'string-match)))
            (setq icon (nerd-icons-icon-for-dir path))
            (cond ((file-remote-p path)
                   (setq spec '(nerd-icons-codicon "nf-cod-remote")
                         why "remote path"))
                  ((file-symlink-p path)
                   (setq spec '(nerd-icons-codicon "nf-cod-file_symlink_directory")
                         why "directory is a symlink"))
                  ((nerd-icons-dir-is-submodule path)
                   (setq spec '(nerd-icons-codicon "nf-cod-file_submodule")
                         why "git submodule (listed in .gitmodules)"))
                  ((file-exists-p (format "%s/.git" path))
                   (setq spec '(nerd-icons-octicon "nf-oct-repo")
                         why "contains .git (repo root)"))
                  (t (setq spec (cdr entry)
                           why (format "directory name %S in `nerd-icons-dir-icon-alist'"
                                       (car entry))))))
        (let* ((ext (file-name-extension name))
               (re-entry (assoc name nerd-icons-regexp-icon-alist #'string-match))
               (ext-entry (and ext (assoc (downcase ext) nerd-icons-extension-icon-alist)))
               (entry (or re-entry ext-entry)))
          (setq icon (nerd-icons-icon-for-file name)
                spec (if entry (cdr entry) nerd-icons-default-file-icon)
                why (cond (re-entry (format "regexp %S in `nerd-icons-regexp-icon-alist'" (car re-entry)))
                          (ext-entry (format "extension %S in `nerd-icons-extension-icon-alist'" (car ext-entry)))
                          (t "no match; `nerd-icons-default-file-icon'")))))
      (message "%s  %s -> %s %S (%s)" icon name (nth 0 spec) (nth 1 spec) why))))

;; Icons for dired. I'm not sure if I care enough to keep this longterm yet.
(use-package nerd-icons-dired
  :defer t
  :if (display-graphic-p)
  :ensure t
  :hook ((dired-mode . nerd-icons-dired-mode))
  )

;; Do all dired ops in a single window
(setq dired-kill-when-opening-new-dired-buffer t)
;; allow find-alternate-file i.e. open and kill dired
(put 'dired-find-alternate-file 'disabled nil)
;; Clicks default to dired-mouse-find-file-other-window, which ignores the kill setting
(with-eval-after-load 'dired
  (define-key dired-mode-map [mouse-2] #'dired-mouse-find-file))

(my-profile-mark "modeline")
;;; modeline
;; Native mode-line/header-line implementation, replacing doom-modeline (see
;; modeline.el for the full rationale).
;; Note: its important to have a nerd font installed for the icons to work properly
;; I use DejaVu Sans Mono with the Nerd Font extension. For now I leave the icons on
;; even in terminal mode although they are a bit too small there.
;; modeline.el calls nerd-icons functions at load time, so make sure it's
;; fully activated first.
(my-profile-mark "elpaca-wait 2 (everything up to modeline)")
(elpaca-wait)
(my-profile-mark "modeline (after elpaca-wait 2)")
;; The modeline renders `appt-mode-string' before appt is loaded (appt loads at idle, see below).
(defvar appt-mode-string nil)
(load "modeline")
(my-modeline-mode 1)

;; Load all of my custom tab-line config.
(use-package tab-plus
  ;; For local testing
  ;; :load-path "~/dev/tab-plus/"
  :ensure (:host github :repo "benleis1/tab-plus" :files (:defaults "*.png"))
  :config
  (tab-plus-mode 1)
  (tab-plus-register-buffer-name-function 'ghostel-mode #'my-ghostel-tab-name))

;;; Speedbar customization.
;;This depends on modeline being loaded first.
(my-profile-mark "Speedbar config")
(require 'speedbar-config)

(my-profile-mark "Global key bindings")
;;; Global key bindings
;; After some analysis I have altered a couple of top level chords below.
;; my preference is for short key strokes and to usually bind other global things to
;; Control + a number key which are closer than the function keys and not in use.

(global-set-key (kbd "C-1") 'speedbar)
(global-set-key (kbd "C-2") 'org-capture)
(global-set-key (kbd "C-3") 'wikimode-toggle)
(global-set-key (kbd "C-\\") 'ilist-plus-toggle)
(global-set-key (kbd "C-<tab>") 'tab-plus-switch-to-next-tab)
(global-set-key (kbd "C-S-<tab>") 'tab-plus-switch-to-prev-tab)
(global-set-key (kbd "s-]") 'tab-plus-next-view)
(global-set-key (kbd "s-[") 'tab-plus-prev-view)
(global-set-key (kbd "C-c g") 'tab-plus-select-group)

;; I hit cmd-x too often expecting M-x which is dangerous so just bind it to that
(global-set-key (kbd "s-x") 'execute-extended-command)

;; pinching on a trackpad also causes chaos for me so disable.
(global-set-key (kbd "<pinch>") 'ignore)

;; Use control-shift and the arrow keys for moving between windows. Plain control-arrow is
;; taken by macOS and shift-arrow by shift-select.
(windmove-default-keybindings '(control shift))

;; Don't lose a paste from outside emacs because you killed a line
;; in preparation before pasting.
(setq save-interprogram-paste-before-kill t)

(my-profile-mark "flyspell config")
;;; flyspell config
;; currently not bound to a key

;; Set the ispell program name to aspell if available which generally offers better
;; performance than ispell.
(setq ispell-program-name (or (executable-find "aspell")
			      (executable-find "ispell")))

;; Set the global default dictionary for the Ispell process.
(setq ispell-dictionary "en_US")

;; Reduce unnecessary messages when checking individual words.
(setq ispell-quietly t)

;; Configure Aspell's suggestion mode to "ultra", which favors very close
;; spelling and phonetic matches when generating suggestions.
(setq ispell-extra-args '("--sug-mode=ultra"))

;; Free up M-TAB/C-M-i (normally `flyspell-auto-correct-word') so it falls
;; through to the default `completion-at-point' binding instead. I do corrections
;; typically via right-click context menus.
(setq flyspell-use-meta-tab nil)

(defun my-flyspell-prog-mode (&rest _args)
  "Enable `flyspell-prog-mode' with buffer-local Aspell arguments."
  ;; The --run-together flag instructs Aspell to accept words formed by
  ;; combining two or more valid dictionary words without spaces, treating the
  ;; resulting string as valid.
  ;;
  ;; This is excellent for source code. Code is heavily populated with
  ;; compound variable names and technical terms (e.g., filepath, buffername,
  ;; checkbox).
  ;; URL: https://www.jamescherti.com/emacs-spell-checker-flyspell-ispell-aspell/
  (make-local-variable 'ispell-extra-args)
  (dolist (item '("--run-together"
                  ;; "--ignore=2"
                  ;; "--run-together-min=3"
                  ;; "--run-together-limit=4"
                  ;; "--camel-case"
                  ))
    (add-to-list 'ispell-extra-args item))
  (flyspell-prog-mode))

;; All buffers share one aspell process, so the flag it was started with would
;; otherwise apply everywhere.  `$$cs' changes it on the fly and prints nothing.
;; The last value sent is cached on the process, so a restart clears it.
(defun my-ispell-sync-run-together (string)
  "Match aspell's run-together option to this buffer before checking STRING."
  (when (and (bound-and-true-p ispell-really-aspell)
             (processp ispell-process)
             (string-prefix-p "^" string))
    (let ((value (if (member "--run-together" ispell-extra-args) "true" "false")))
      (unless (equal value (process-get ispell-process 'my-run-together))
        (ispell-send-string (format "$$cs run-together,%s\n" value))
        (process-put ispell-process 'my-run-together value)))))

(with-eval-after-load 'ispell
  (advice-add 'ispell-send-string :before #'my-ispell-sync-run-together))

(defun flyspell-on-for-buffer-type ()
  "Enable Flyspell appropriately for the major mode of the current buffer.
Uses `flyspell-prog-mode' for modes derived from `prog-mode', so only
strings and comments get checked.  All other buffers get `flyspell-mode'
to check all text."
  (interactive)
  (if (not (symbol-value flyspell-mode)) ; if not already on
      (progn
        (if (derived-mode-p 'prog-mode)
            (my-flyspell-prog-mode)
          ;; else
          (flyspell-mode 1))
        )))

(defun flyspell-toggle ()
  "Turn Flyspell on if it is off, or off if it is on.
When turning on, it uses `flyspell-on-for-buffer-type' so code-vs-text
is handled appropriately."
  (interactive)
  (if (symbol-value flyspell-mode)
      (progn ; flyspell is on, turn it off
        (message "Flyspell off")
        (flyspell-mode -1))
    ;; else - flyspell is off, turn it on
    (flyspell-on-for-buffer-type)))

;; preset modes to have flyspell on. Deferred to the next idle moment rather
;; than enabled directly in the hook
(defun my-flyspell-defer-enable ()
  "Defer `flyspell-on-for-buffer-type' for the current buffer until Emacs is idle.
So opening a buffer doesn't block on starting Aspell."
  (let ((buf (current-buffer)))
    (run-with-idle-timer 0.1 nil
                         (lambda ()
                           (when (buffer-live-p buf)
                             (with-current-buffer buf
                               (flyspell-on-for-buffer-type)))))))

(add-hook 'text-mode-hook #'my-flyspell-defer-enable)
(add-hook 'prog-mode-hook #'my-flyspell-defer-enable)

;; Enable which key
(which-key-mode)
(setopt which-key-idle-delay 2.0)

(my-profile-mark "diff-hl")
;;; diff-hl
;; Defer turning diff-hl on until the first version-controlled file is
;; opened, rather than always paying its load cost at startup even on
;; sessions that never touch a VC-tracked buffer.

(defun my-diff-hl-enable-if-vc ()
  "Turn on `global-diff-hl-mode' the first time a VC-tracked file is visited."
  (when (and buffer-file-name (vc-backend buffer-file-name))
    (remove-hook 'find-file-hook #'my-diff-hl-enable-if-vc)
    (global-diff-hl-mode 1)
    (diff-hl-flydiff-mode 1)))

(add-hook 'find-file-hook #'my-diff-hl-enable-if-vc)

(defun my-diff-hl-update-faces (&rest _)
  "Give the diff-hl fringe faces the current theme's changed-fringe color."
  (when (facep 'diff-hl-insert)
    (let ((changed-color (modus-themes-get-color-value 'bg-changed-fringe t)))
      (dolist (face '(diff-hl-insert diff-hl-change diff-hl-delete))
        (set-face-attribute face nil :background changed-color)))))

;; diff-hl is deferred, so this does nothing until it loads; its :config applies
;; the current theme and the hook keeps it current across theme switches.
(add-hook 'enable-theme-functions #'my-diff-hl-update-faces)

(use-package diff-hl
  :ensure t
  :defer t
  :bind (:map diff-hl-mode-map
              ("<left-fringe> <mouse-3>" . my-diff-hl-fringe-menu)
              ("<right-fringe> <mouse-3>" . my-diff-hl-fringe-menu))
  :config
  (my-diff-hl-update-faces)
  (add-hook 'context-menu-functions #'my-diff-hl-gutter-context-menu))

;; Clicks on the line-number gutter are reported as ordinary text-area clicks
;; whose X pixel offset is measured from the left edge of the text area (which
;; includes the line-number glyphs), so a click is in the gutter when its X is
;; less than the line-number display's pixel width.
(defun my-line-number-click-pos (click)
  "Return the start of the line whose number CLICK landed on, or nil."
  (let* ((posn (event-end click))
         (x (car (posn-x-y posn))))
    (when (and x (posn-point posn)
               (< x (line-number-display-width t)))
      (save-excursion
        (goto-char (posn-point posn))
        (line-beginning-position)))))

(defun my-diff-hl-blame-line ()
  "Annotate the current file with `vc-annotate', starting at the current line."
  (interactive)
  (let ((file (or buffer-file-name (user-error "Buffer is not visiting a file"))))
    (vc-annotate file (vc-working-revision file) nil nil nil (vc-backend file))))

(defconst my-diff-hl-menu-actions
  '(("Revert change" diff-hl-revert-hunk t)
    ("Show old state" diff-hl-show-hunk t)
    ("Git blame" my-diff-hl-blame-line nil))
  "Context menu actions as (LABEL COMMAND HUNK-ONLY), in display order.
HUNK-ONLY actions are greyed out unless the line is part of a diff-hl hunk.")

(defun my-diff-hl-add-menu-actions (menu pos)
  "Add the `my-diff-hl-menu-actions' for the line at POS to keymap MENU."
  (let ((in-hunk (and (diff-hl-hunk-overlay-at pos) t)))
    ;; `define-key' prepends, so add in reverse to keep the display order.
    (dolist (action (reverse my-diff-hl-menu-actions))
      (pcase-let ((`(,label ,command ,hunk-only) action))
        (define-key menu (vector command)
                    `(menu-item ,label
                                ,(lambda ()
                                   (interactive)
                                   (goto-char pos)
                                   (call-interactively command))
                                :enable ,(or in-hunk (not hunk-only)))))))
  menu)

(defun my-diff-hl-fringe-menu (event)
  "Pop up a context menu for the line clicked in the fringe at EVENT."
  (interactive "e")
  (posn-set-point (event-start event))
  (popup-menu (my-diff-hl-add-menu-actions (make-sparse-keymap "Hunk") (point))))

(defun my-diff-hl-gutter-context-menu (menu click)
  "Add the diff-hl actions to MENU when CLICK is on a line number."
  (when (and (bound-and-true-p diff-hl-mode)
             (bound-and-true-p display-line-numbers-mode))
    (when-let* ((pos (my-line-number-click-pos click)))
      (my-diff-hl-add-menu-actions menu pos)))
  menu)

;; The stock `bookmark-mark' bitmap is only 8 rows tall; use a 16-row ribbon.
(define-fringe-bitmap 'my-bookmark-mark
  [#x7e #x7e #x7e #x7e #x7e #x7e #x7e #x7e
	#x7e #x7e #x7e #x7e #x7e #x66 #x66 #x42]
  16 8 'center)
(setopt bookmark-fringe-mark 'my-bookmark-mark)
(custom-set-faces
 '(bookmark-face ((t :foreground "red3" :distant-foreground "red3"))))

(my-profile-mark "markdown mode")
;;; markdown mode

(use-package markdown-mode
  :ensure t
  :defer t)

(use-package stripe-buffer
  :ensure t
  :defer t)

(use-package markdown-toc
  :ensure t
  :defer t)

(setq markdown-header-scaling t)

;; render remote images
(setq markdown-display-remote-images t)

;; When following a link whose target can't be found as-is, retry
;; with a ".md" extension appended (e.g. a link to "foo" or "foo.html"
;; falls back to "foo.md" if that file exists).
;; This helps with compatibility with how github does relative links in its wiki mode
(defun my-markdown-translate-filename-add-md-extension (filename)
  "Return FILENAME, retrying with a \".md\" extension if it doesn't exist."
  (if (file-exists-p filename)
      filename
    (let ((with-md (concat filename ".md")))
      (if (and (not (string-suffix-p ".md" filename t))
	       (file-exists-p with-md))
	  with-md
        filename))))

;; insert a date function for use in the markdown snippets.
(defun insert-date ()
  "Insert the current date and time."
  (interactive)
  (insert (format-time-string "%Y-%m-%d")))

(setq markdown-translate-filename-function #'my-markdown-translate-filename-add-md-extension)

(defconst my-markdown-liquid-post-url-regexp
  "{% post_url[[:space:]]*\\([^ ]*\\)[[:space:]]*%}"
  "Matches a Jekyll {% post_url NAME %} liquid tag; group 1 is NAME.")

;; Fix up for liquid style pre-processed links used by jekyll.
;; markdown-link-at-pos (called by markdown-link-url) splits an inline link's
;; parenthesized destination on the first whitespace into a url/title pair,
;; to support `[text](url "title")` syntax. That mangles a liquid tag like
;; "{% post_url NAME %}" down to just "{%" before we'd ever see it via
;; markdown-link-url. Detect the tag directly from
;; the raw buffer text instead and otherwise defer to the original function.
(defun my-markdown-liquid-post-url-at-point ()
  "Return NAME if point is on a link/tag whose destination is {% post_url NAME %}."
  (let* ((values (and (markdown-link-p) (markdown-link-at-pos (point))))
         (begin (nth 0 values))
         (end (nth 1 values)))
    (if (and begin end)
        ;; Formal `[text](...)` link: search its whole span, since point may
        ;; land on the visible text rather than the (possibly hidden) tag.
        (save-excursion
          (goto-char begin)
          (when (re-search-forward my-markdown-liquid-post-url-regexp end t)
            (match-string 1)))
      ;; No recognized link syntax: only match a bare tag point is inside.
      (save-excursion
        (let ((pt (point)) (eol (line-end-position)))
          (goto-char (line-beginning-position))
          (catch 'found
            (while (re-search-forward my-markdown-liquid-post-url-regexp eol t)
              (when (and (<= (match-beginning 0) pt) (<= pt (match-end 0)))
                (throw 'found (match-string 1))))))))))

(defun my-markdown-follow-liquid-post-url (orig-fn &rest args)
  "Browse a resolved liquid link at point, else call ORIG-FN with ARGS."
  (let ((name (my-markdown-liquid-post-url-at-point)))
    (if name
        (markdown--browse-url name)
      (apply orig-fn args))))

;; markdown-mode is now deferred (see its use-package declaration above),
;; so this can't run until markdown-follow-link-at-point actually exists.
(with-eval-after-load 'markdown-mode
  (advice-add 'markdown-follow-link-at-point :around #'my-markdown-follow-liquid-post-url))

(defun my-markdown-preview-base-href (orig-fn &rest args)
  "Call ORIG-FN with ARGS, adding a <base> tag for the visited file's directory.
`markdown-preview' opens a temp copy of the HTML, so relative image paths
would otherwise resolve against the temp directory."
  (let ((markdown-xhtml-header-content
         (if buffer-file-name
             (format "%s<base href=\"%s\">" markdown-xhtml-header-content
                     (url-encode-url (concat "file://" (file-name-directory buffer-file-name))))
           markdown-xhtml-header-content)))
    (apply orig-fn args)))

(with-eval-after-load 'markdown-mode
  (advice-add 'markdown-preview :around #'my-markdown-preview-base-href))

(add-hook 'markdown-mode-hook 'markdown-toggle-inline-images)
(add-hook 'markdown-mode-hook 'stripe-table-mode)

;;Prettify check boxes to use Unicode characters.
;; I've also adjusted the faces to scale these up quite a bit so they're more visible
(add-hook 'markdown-mode-hook (lambda ()
				"Beautify md Checkbox Symbol"
				(push '("[ ]" . "☐" ) prettify-symbols-alist)
				(push '("[X]" . "☑" ) prettify-symbols-alist)
				(push '("[x]" . "☑" ) prettify-symbols-alist)
				(push '("[-]" . "❍" ) prettify-symbols-alist)
				(prettify-symbols-mode)))


;; Automatically add the index menu entry for org and markdown modes. This will
;; also be available via the context menus
(my-ignore
 (add-hook 'markdown-mode-hook 'imenu-add-menubar-index))
(my-ignore
 (add-hook 'org-mode-hook 'imenu-add-menubar-index))

;; markdown-mode's own nested imenu index marks a heading's jump-to-self
;; entry with a literal "." leaf but I prefer the larger dot glyph for
;; readability.
(defun my-markdown-imenu-dot-glyph (index-alist)
  "Overrides the markdown mode heading dot with a larger glyph in INDEX-ALIST."
  (dolist (entry index-alist index-alist)
    (when (equal (car entry) ".")
      (setcar entry ""))
    (when (imenu--subalist-p entry)
      (my-markdown-imenu-dot-glyph (cdr entry)))))

(defun my-markdown-imenu-create-nested-index ()
  "Overrides markdown imenu creation to transform dot glyphs."
  (my-markdown-imenu-dot-glyph (markdown-imenu-create-nested-index)))

(add-hook 'markdown-mode-hook
          (lambda ()
            (setq-local imenu-create-index-function 'my-markdown-imenu-create-nested-index)))

;; Complete a frontmatter "tags:" value against every tag already used
;; elsewhere in the project, via wikimode's project-wide tag scan
;; (`wikimode-project-tags').
(defun my-markdown-frontmatter-bounds ()
  "Return (START . END) of the current buffer's YAML frontmatter body, or nil."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (when (looking-at-p "---[ \t]*$")
        (forward-line 1)
        (let ((start (point)))
          (when (re-search-forward "^---[ \t]*$" nil t)
            (cons start (line-beginning-position))))))))

(defun my-markdown-tags-line-value-start ()
  "If point's line is a frontmatter tags entry, return where its value starts.
Matches either the inline form (\"tags: [a, b]\" or \"tags: a, b\") or a
block-list item (\"  - a\") under a bare \"tags:\" header line above it."
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at "tags:[ \t]*") (match-end 0))
     ((looking-at "[ \t]*-[ \t]+")
      (let ((value-start (match-end 0)) (found nil))
        (while (and (not found) (zerop (forward-line -1)))
          (cond
           ((looking-at-p "[ \t]*-[ \t]+"))
           ((looking-at-p "tags:[ \t]*$") (setq found t))
           (t (setq found 'stop))))
        (and (eq found t) value-start))))))

(defun my-markdown-tags-capf ()
  "`completion-at-point-functions' entry for markdown frontmatter tag values."
  (let ((fm (my-markdown-frontmatter-bounds)))
    (when (and fm (<= (car fm) (point)) (< (point) (cdr fm)))
      (let ((value-start (my-markdown-tags-line-value-start)))
        (when value-start
          (let* ((eol (line-end-position))
                 (before (save-excursion
                           (if (re-search-backward "[,[]" value-start t)
                               (1+ (point))
                             value-start)))
                 (after (save-excursion
                          (if (re-search-forward "[],]" eol t)
                              (match-beginning 0)
                            eol)))
                 (start (save-excursion (goto-char before)
                                        (skip-chars-forward " \t\"'") (point)))
                 (end (save-excursion (goto-char after)
                                      (skip-chars-backward " \t\"'" start) (point))))
            (list (min start end) (max start end)
                  (wikimode-project-tags) :exclusive 'no)))))))

(add-hook 'markdown-mode-hook
          (lambda () (add-hook 'completion-at-point-functions #'my-markdown-tags-capf nil t)))

(my-profile-mark "typst mode")
;;; typst mode
;; I am currently evaluating how much I want to use typst. This required adding pdf-tools for inline
;; previews.

;; Use for inline render.
(use-package pdf-tools
  :ensure (:host github
		 :repo "vedang/pdf-tools"
		 :files (:defaults "Makefile" "server"))
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook (pdf-view-mode . auto-revert-mode)
  :custom
  (auto-revert-interval 0.5)
  :config
  (pdf-loader-install t))

(use-package typst-ts-mode
  :ensure t
  :mode "\\.typ\\'"
  :hook ((typst-ts-mode . my-typst-hide-markers-setup)
         (typst-ts-mode . eglot-ensure))
  :custom
  (typst-ts-preview-function #'my-typst-preview-in-emacs)
  ;; Per-level header faces; must be set before the package loads.
  (typst-ts-markup-header-same-height nil)
  :config

  ;; Reduce the default scaling a bit.
  (setq typst-ts-markup-header-scale '(1.5 1.3 1.2 1.1 1.0 1.0))

  ;; Color headers per level like markdown, with small muted "=" markers.
  (cl-loop for height in typst-ts-markup-header-scale
           for n from 1
           do (custom-set-faces
               `(,(intern (format "typst-ts-markup-header-face-%d" n))
                 ((t :inherit ,(intern (format "outline-%d" n))
                     :weight bold :height ,height)))
               `(,(intern (format "typst-ts-markup-header-indicator-face-%d" n))
                 ((t :inherit shadow)))))
  ;; Give embedded code the same background as markdown-mode.
  (require 'markdown-mode)
  (cl-loop for (face extend) in '((rawblock-indicator t)
                                  (rawblock-lang t)
                                  (rawblock-blob t)
                                  (rawspan-indicator nil)
                                  (rawspan-blob nil))
           for name = (intern (format "typst-ts-markup-%s-face" face))
           for base = (if (eq face 'rawblock-lang)
                          'font-lock-type-face
                        'shadow)
           do (custom-set-faces
               `(,name ((t :inherit (,base markdown-code-face)
                           :extend ,extend)))))

  (easy-menu-add-item
   typst-ts-mode-menu nil
   '("Show & Hide"
     ["Toggle Markup Hiding" my-typst-toggle-markup-hiding
      :style toggle
      :selected my-typst-hide-markup]
     ["Toggle Inline Images" my-typst-toggle-inline-images
      :style toggle
      :selected my-typst-inline-images]
     ["Keep Tables Rendered at Point" my-typst-toggle-keep-tables
      :style toggle
      :selected my-typst-keep-tables]))
  (easy-menu-add-item
   typst-ts-mode-menu nil
   '("Justify"
     ["Justify" my-typst-justify :active (not buffer-read-only)]
     ["Center" my-typst-center :active (not buffer-read-only)]
     "--"
     ["Justify Document" my-typst-justify-document
      :active (not buffer-read-only)])
   "Show & Hide")

  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(typst-ts-mode . ("tinymist")))
    (setq-default eglot-workspace-configuration
                  (plist-put (default-value 'eglot-workspace-configuration)
                             :tinymist '(:exportPdf "onType")))))

;; Run once interactively via M-x treesit-install-language-grammar RET typst RET
;; or automate if missing.  Note: My research shows uben0 is the maintainer but there
;; is a fork also.
(unless (treesit-language-available-p 'typst)
  (add-to-list 'treesit-language-source-alist
	       '(typst "https://github.com/uben0/tree-sitter-typst"))
  (treesit-install-language-grammar 'typst))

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
             ((or (string-prefix-p ".." text)
                  (string-match-p "\\`table\\.cell([^)]*rowspan" text))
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
                (when (string-match "colspan:[ \t\n]*\\([0-9]+\\)" text)
                  (setq span (string-to-number (match-string 1 text))))
                (setq node (treesit-node-child node -1 t))
                (when (equal (treesit-node-type node) "group")
                  (setq node (treesit-node-child node -1 t))))
              (dotimes (i span)
                (let ((cell (if (> i 0) "" (my-typst-cell-text node))))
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
    (my-typst-hide-code-fences)
    (my-typst-indent-paragraphs)))

(defun my-typst-reveal-line ()
  "Show raw markup on the current line and overlays elsewhere."
  (unless (eql my-typst-overlay-tick (buffer-chars-modified-tick))
    (setq my-typst-overlay-tick (buffer-chars-modified-tick))
    (my-typst-rebuild-overlays))
  (let ((beg (line-beginning-position))
        (end (line-end-position)))
    (move-overlay my-typst-reveal-overlay beg (line-beginning-position 2))
    (dolist (overlay my-typst-overlays)
      (pcase-let ((`(,from . ,to)
                   (or (overlay-get overlay 'my-typst-region)
                       (cons (overlay-start overlay) (overlay-end overlay)))))
        (overlay-put overlay (overlay-get overlay 'my-typst-property)
                     (and (symbol-value (overlay-get overlay 'my-typst-toggle))
                          ;; Not touching the current line, or a kept table.
                          (or (and my-typst-keep-tables
                                   (overlay-get overlay 'my-typst-table))
                              (< end from) (> beg to))
                          (overlay-get overlay 'my-typst-value)))))))

(defun my-typst-toggle-markup-hiding ()
  "Toggle hiding of Typst markup and its overlays."
  (interactive)
  (setq my-typst-hide-markup (not my-typst-hide-markup))
  (if my-typst-hide-markup
      (add-to-invisibility-spec 'my-typst-marker)
    (remove-from-invisibility-spec 'my-typst-marker))
  (my-typst-reveal-line))

(defun my-typst-toggle-inline-images ()
  "Toggle inline display of Typst images."
  (interactive)
  (setq my-typst-inline-images (not my-typst-inline-images))
  (my-typst-reveal-line))

;; Clickable links.
(defun my-typst-toggle-keep-tables ()
  "Toggle keeping tables drawn when point is on them."
  (interactive)
  (setq my-typst-keep-tables (not my-typst-keep-tables))
  (my-typst-reveal-line))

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
      (goto-char (point-min))
      (if (re-search-forward "^#set par(justify: true)" nil t)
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
             '("Link" ("Follow Link" . typst-ts-mc-open-at-point)))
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
  (my-typst-reveal-line))

(defun my-typst-preview-in-emacs (pdf-file)
  "Show PDF-FILE in a right side window, compiling it first if missing."
  (unless (file-exists-p pdf-file)
    (call-process "typst" nil nil nil "compile"
		  (concat (file-name-sans-extension pdf-file) ".typ")
		  pdf-file))
  (display-buffer-in-side-window
   (find-file-noselect pdf-file)
   '((side . right) (slot . 0) (window-width . 0.5))))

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
      (not (treesit-parent-until
            (treesit-node-at (point) 'typst)
            (lambda (node)
              (pcase (treesit-node-type node)
                ;; ERROR covers half-typed tables and calls.
                ((or "heading" "item" "term" "comment" "ERROR") t)
                ((or "code" "raw_blck")
                 (not (eq (my-typst-block-type node) 'inline)))
                ("math" (string-search "\n" (treesit-node-text node t)))))
            t)))))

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

(my-profile-mark "Appt setup")
;;; Appt setup

;; I use appt for managing notifications on the modeline. The primary source of events is my
;; calendar which is imported into org-agenda.

;; Set warning time in minutes before the event
(use-package appt
  :ensure nil
  ;; Loading appt pulls in calendar and diary-lib (~20 ms); nothing needs it before the first idle moment.
  :defer 1
  :config
  (setq appt-message-warning-time 10)

  ;; Only do mode line notifications - my calendar is already sync'ed
  ;; with the OS notification center. Emacs isn't the source of truth.
  (setq appt-display-format 'mode)

  ;; don't do a popup on activation of the diary.
  (setq appt-display-diary nil)

  ;; Activate appointment notifications
  (appt-activate t))

;; Sort diary everything by time in fancy-diary. Mostly superseded by org-agenda
(add-hook 'diary-list-entries-hook #'diary-sort-entries t)

;; Populate `appt-time-msg-list' from Org's own SCHEDULED/DEADLINE
;; timestamps in `org-agenda-files', refreshed whenever the agenda
;; rebuilds and hourly besides, so it stays current even if the agenda is
;; never opened. `org-agenda' is otherwise deferred until first use, so
;; do the first population (and the `org-agenda' load it triggers) on
;; Emacs's first idle moment instead of blocking startup.
(defun my-org-agenda-to-appt ()
  "Refresh `appt-time-msg-list' from Org, without the \"No event to add\" message."
  (let ((inhibit-message t)
        (message-log-max nil))
    (org-agenda-to-appt t)))

(run-with-idle-timer
 1 nil
 (lambda ()
   (add-hook 'org-agenda-finalize-hook #'my-org-agenda-to-appt)
   (my-org-agenda-to-appt)
   (run-with-timer 3600 3600 #'my-org-agenda-to-appt)))

;; Replace the default "App't in N min." mode-line text with an alarm-clock glyph and a bare
;; countdown; the full title(s) go on the help-echo tooltip The glyph's color is interpolated across
;; the whole warning window, from `my-appt-mode-line-color-far' when it first appears down to
;; `my-appt-mode-line-color-near' right as the appointment hits. The ramp is eased quadratically
;; (not linear) so it stays calm for most of the window and then intensifies sharply near the end,
;; and the glyph turns bold once that intensity is high.
(require 'color)

(defvar my-appt-mode-line-color-far nil
  "Glyph color when an appointment has just entered its warning window.
Nil means use the current `default' face foreground, so it stays legible
across light/dark theme switches instead of a fixed color like green.")

(defvar my-appt-mode-line-color-near (modus-themes-get-color-value 'date-deadline t)
  "Glyph color when an appointment is due now.")

(add-hook 'enable-theme-functions
          (lambda (_theme)
            (setq my-appt-mode-line-color-near
                  (modus-themes-get-color-value 'date-deadline t))))

(defvar my-appt-mode-line-bold-intensity 0.6
  "Intensity (0..1) above which the mode-line glyph is shown bold.")

(defun my-appt-mode-line-intensity (min-to-app warn-time)
  "Return an eased urgency in [0,1] for MIN-TO-APP minutes left of WARN-TIME."
  (let* ((warn-time (max warn-time 1))
         (frac (- 1.0 (/ (float (min min-to-app warn-time)) warn-time))))
    (expt frac 2)))

(defun my-appt-mode-line-color (intensity)
  "Interpolate the glyph color for the given eased urgency INTENSITY.
Falls back to `my-appt-mode-line-color-near' unmixed if either endpoint
color can't be resolved to RGB -- e.g. `face-foreground' returns nil for
the `default' face when called before any frame exists, as happens while
a daemon is still starting up."
  (let ((from (color-name-to-rgb (or my-appt-mode-line-color-far
                                     (face-foreground 'default nil t))))
        (to (color-name-to-rgb my-appt-mode-line-color-near)))
    (if (and from to)
        (apply #'color-rgb-to-hex
               (append (cl-mapcar (lambda (a b) (+ a (* intensity (- b a)))) from to)
                       '(2)))
      my-appt-mode-line-color-near)))

(defun my-appt-due-list ()
  "Return (MINUTES TITLE WARN-TIME KEY) for appointments due a mode-line warning.
KEY is a stable (TIME . TITLE) pair -- unlike MINUTES, which counts down on
every call -- so dismissal can identify a given appointment occurrence
across checks."
  (let* ((now (decode-time))
         (now-mins (+ (* 60 (decoded-time-hour now)) (decoded-time-minute now))))
    (delq nil
          (mapcar (lambda (appt)
                    (let* ((min-to-app (- (caar appt) now-mins))
                           (warn-time (or (nth 3 appt) appt-message-warning-time)))
                      (when (and (>= min-to-app 0) (<= min-to-app warn-time))
                        (list min-to-app (cadr appt) warn-time (cons (caar appt) (cadr appt))))))
                  appt-time-msg-list))))

(defvar my-appt-dismissed-keys nil
  "Appointment KEYs (see `my-appt-due-list') dismissed from the mode line.
An entry stays suppressed until it ages out of the warning window on its own.
KEYs are (MINUTES-SINCE-MIDNIGHT . TITLE), with no date component, so this
is reset daily by `my-appt-mode-line-update' -- see `my-appt-dismissed-day'
-- otherwise a recurring meeting dismissed today would stay permanently
suppressed on every later day it recurs at the same time.")

(defvar my-appt-overdue-list nil
  "List of (TITLE . KEY) for appointments whose time has passed.
`appt-check' deletes an appointment from `appt-time-msg-list' the moment it
is reached, so this is the only record of it left; it is shown as \"Due\"
in the mode line until dismissed or superseded by another appointment
entering its warning window.")

(defvar my-appt-dismissed-day nil
  "Day (per `time-to-days') that `my-appt-dismissed-keys' was last reset for.")

(defvar my-appt-beeped-keys nil
  "Track if appointment KEYs were already announced with a sound.
Unlike `my-appt-dismissed-keys', this is set automatically -- the first
`appt-check' cycle in which a key enters its warning window adds it
here, so later cycles stay silent for that same occurrence without
requiring a manual dismiss. Reset daily alongside
`my-appt-dismissed-keys'.")

(defvar my-appt--pre-check-due nil
  "This holds a snapshot of `my-appt-due-list'.
It's taken just before `appt-check' mutates `appt-time-msg-list'. So
`my-appt-mode-line-update' can tell which appointment, if any, just
matured and was deleted by this check.")

(defun my-appt-glass-bell (orig-fun &rest args)
  "Advice for appt-active that changes the sound and then calls ORIG-FUN with ARGS.
The actual sound is platform specific and defined under `my-play-appt-sound'."
  (setq my-appt--pre-check-due (my-appt-due-list))
  ;; Compute new appointments and only chime if there are any.
  (let* ((newly-due (seq-remove (lambda (entry)
                                  (let ((key (nth 3 entry)))
                                    (or (member key my-appt-dismissed-keys)
                                        (member key my-appt-beeped-keys))))
                                my-appt--pre-check-due))
         (ring-bell-function (if newly-due
                                 #'my-play-appt-sound
                               #'ignore)))
    (when newly-due
      (setq my-appt-beeped-keys
            (append (mapcar (lambda (entry) (nth 3 entry)) newly-due)
                    my-appt-beeped-keys)))
    (apply orig-fun args)))

;; `appt-activate' above calls `appt-check' synchronously as part of activating,
;; before `my-appt-due-list' is even defined, so this advice must not become
;; active until after that point. `my-play-appt-sound' is defined in
;; macos.el / linux.el.
(when (fboundp 'my-play-appt-sound)
  (advice-add 'appt-check :around #'my-appt-glass-bell))

;; TODO: should this move to modeline.el?

(defun my-appt-mode-line-open-agenda (_event)
  "Open `org-agenda' from the appointment mode-line segment and select its window."
  (interactive "e")
  (org-agenda-list))

(defun my-appt-mode-line-dismiss (_event)
  "Dismiss the appointment(s) currently shown in the mode line.
It will also log clocked time for each newly-dismissed one via
`my-meeting-log-record-dismissed-appointmeants'. Each stays dismissed
until it ages out of the warning window on its own. The dismissed-keys
check also keeps a repeat dismiss click from logging the same
appointment twice."
  (interactive "e")
  (let* ((due-keys (mapcar (lambda (entry) (nth 3 entry)) (my-appt-due-list)))
         (overdue-keys (mapcar #'cdr my-appt-overdue-list))
         (new-keys (seq-remove (lambda (key) (member key my-appt-dismissed-keys))
                               (append due-keys overdue-keys))))
    (my-meeting-log-record-dismissed-appointments new-keys)
    (setq my-appt-dismissed-keys (append new-keys my-appt-dismissed-keys)))
  (setq my-appt-overdue-list nil)
  (my-appt-mode-line-update)
  (force-mode-line-update t))

(defvar my-appt-mode-line-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'my-appt-mode-line-open-agenda)
    (define-key map [mode-line mouse-3] #'my-appt-mode-line-dismiss)
    map)
  "Keymap for mouse clicks on the appointment mode-line segment.")

(defun my-appt-mode-line-update (&optional _force)
  "Replace `appt-mode-string' with a custom one.
I use an alarm-clock glyph and countdown or a lingering \"Due\" glyph
  for an appointment whose time has passed. Takes an optional, ignored
  argument so it tolerates being called as
  :after advice on `appt-check', which itself takes an optional FORCE arg."
  (let ((today (time-to-days nil)))
    (unless (equal today my-appt-dismissed-day)
      (setq my-appt-dismissed-keys nil
            my-appt-overdue-list nil
            my-appt-beeped-keys nil
            my-appt-dismissed-day today)))
  (let* ((raw-post (my-appt-due-list))
         (due (seq-remove (lambda (entry) (member (nth 3 entry) my-appt-dismissed-keys))
                          raw-post)))
    ;; `appt-check' deletes an appointment from `appt-time-msg-list' the moment
    ;; it matures, so anything that was in the pre-check snapshot at 0 minutes
    ;; and is now simply gone from `raw-post' just matured this check.
    (dolist (entry my-appt--pre-check-due)
      (let ((key (nth 3 entry)))
        (when (and (zerop (nth 0 entry))
                   (not (member key my-appt-dismissed-keys))
                   (not (seq-some (lambda (e) (equal (nth 3 e) key)) raw-post))
                   (not (rassoc key my-appt-overdue-list)))
          (push (cons (nth 1 entry) key) my-appt-overdue-list))))
    ;; Drop overdue entries dismissed in the meantime. Overdue entries are kept
    ;; (not cleared) while another appointment is active so overlapping meetings
    ;; still get logged on dismiss; the `cond' below shows the countdown first.
    (setq my-appt-overdue-list
          (seq-remove (lambda (e) (member (cdr e) my-appt-dismissed-keys)) my-appt-overdue-list))
    (setq appt-mode-string
          (cond
           (due
            (let* ((soonest-entry (car (sort (copy-sequence due)
                                             (lambda (a b) (< (car a) (car b))))))
                   (soonest (nth 0 soonest-entry))
                   (warn-time (nth 2 soonest-entry))
                   (titles (mapconcat (lambda (entry) (nth 1 entry)) due "\n"))
                   (intensity (my-appt-mode-line-intensity soonest warn-time))
                   (color (my-appt-mode-line-color intensity)))
              (concat (propertize (format "⏰ %s" (if (zerop soonest) "now"
                                                    (format "%dm" soonest)))
                                  'face (list :inherit 'appt-notification
                                              :foreground color
                                              :weight (if (>= intensity my-appt-mode-line-bold-intensity)
                                                          'bold
                                                        'normal))
                                  'help-echo (concat titles
                                                     "\n\nmouse-1: open agenda\nmouse-3: dismiss")
                                  'mouse-face 'mode-line-highlight
                                  'keymap my-appt-mode-line-keymap)
                      " ")))
           (my-appt-overdue-list
            (let ((titles (mapconcat #'car my-appt-overdue-list "\n")))
              (concat (propertize "⏰ Due"
                                  'face (list :inherit 'appt-notification
                                              :foreground my-appt-mode-line-color-near
                                              :weight 'bold)
                                  'help-echo (concat titles
                                                     "\n\nmouse-1: open agenda\nmouse-3: dismiss")
                                  'mouse-face 'mode-line-highlight
                                  'keymap my-appt-mode-line-keymap)
                      " ")))))
    (force-mode-line-update t)))

(advice-add 'appt-check :after #'my-appt-mode-line-update)

(setopt calendar-latitude 47.6            ; Seattle, Washington
	calendar-longitude -122.3)

(my-profile-mark "org-mode")
;;; org-mode
;; My typical usage of Org includes a main work tracking file, org-agenda,
;; integration with my exchange calendar and simple daily journal for which I
;; have a capture template to add standup entries. Most of my notes still live
;; in markdown so that I can easily share them with colleagues.

;; Define an org root directory

(defcustom my-org-root "~/org"
  "Root location for org files."
  :type 'string
  :group 'environment)

;; How `my-meetings-file' actually gets populated is set up in local.el.
;; once excorporate is settled again it will be done there.
(defconst my-meetings-file (file-name-concat my-org-root "calendar.org")
  "Org file holding external meetings from outlook in my case.
Part of `'org-agenda-files' so meetings show up in the agenda, the
org-timegrid strip/week view, and via `org-agenda-to-appt' in the
mode-line appointment countdown.")

(with-eval-after-load 'org
  (add-to-list 'org-agenda-files my-meetings-file))

;; `my-meetings-file' is transient, my-meeting-log-file is not and is the
;; permanent logs of meetings which is used for reporting etc.
(defconst my-meeting-log-file (file-name-concat my-org-root "meeting-log.org")
  "Org file logging clocked time for dismissed calendar appointments.
Unlike `my-meetings-file', this file is never overwritten so entries
logged here persist. See `my-meeting-log-record-dismissed-appointments'.")

(defconst my-meeting-log-excluded-title-regexp "\\`Declined: "
  "Regexp for headings that excludes meeting from clocked meeting-log entries.
Currently used for meetings the Outlook sync marks as declined, which
the I never actually attended.")

(defun my-meeting-log--parse-calendar-entries (&optional buffer)
  "Parse the calendar entries in BUFFER.
Return (START-MINUTES TITLE START-TIME END-TIME) for every timed,
non-excluded (see `my-meeting-log-excluded-title-regexp') heading in
BUFFER (default the current buffer), which is expected to hold
`my-meetings-file''s layout: a heading followed by a timestamp."
  (with-current-buffer (or buffer (current-buffer))
    (delq nil
          (org-map-entries
           (lambda ()
             (let* ((heading (org-trim
                              (replace-regexp-in-string
                               org-link-bracket-re "\\2"
                               (org-get-heading t t t t))))
                    (ts (save-excursion
                          (end-of-line)
                          (skip-chars-forward " \t\n")
                          (org-element-timestamp-parser))))
               (when (and ts (org-timestamp-has-time-p ts)
                          (not (string-match-p my-meeting-log-excluded-title-regexp heading)))
                 (list (+ (* 60 (org-element-property :hour-start ts))
                          (org-element-property :minute-start ts))
                       heading
                       (org-timestamp-to-time ts)
                       (org-timestamp-to-time ts t)))))))))

(defun my-meeting-log--match-entry (start-minutes title entries)
  "Return the entry in ENTRIES (as from `my-meeting-log--parse-calendar-entries')
at START-MINUTES whose heading matches TITLE, or nil. Titles are matched
exactly first, then as a substring either way, since the appointment
text org hands to `appt-add' may be a prefix/suffix of the full heading."
  (seq-find (lambda (entry)
              (and (= (nth 0 entry) start-minutes)
                   (let ((heading (nth 1 entry)))
                     (or (string-equal heading title)
                         (string-match-p (regexp-quote title) heading)
                         (string-match-p (regexp-quote heading) title)))))
            entries))

(defun my-meeting-log--ensure-week-summary (week)
  "Ensure the current buffer ends with a clock-summary section for this WEEK."
  (let ((heading (format "* Clock Summary %s" week)))
    (unless (save-excursion
              (goto-char (point-min))
              (re-search-forward (concat "^" (regexp-quote heading) "$") nil t))
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "%s\n#+BEGIN: clocktable :scope file :block %s\n#+END:\n"
                      heading week)))))

(defun my-meeting-log--append-clock (title start-time end-time)
  "Append a clocked entry for TITLE clocked from START-TIME to END-TIME.
Then refresh its clock-summary dynamic blocks and save. A new per-week
clock-summary section is added the first time a given ISO week is logged."

  ;; `org-clock-into-drawer' and `org-duration-from-minutes' have no
  ;; autoload cookie, so org-clock.el/org-duration.el must be required
  ;; explicitly -- plain `(require 'org)' at the top of this file doesn't
  ;; pull them in, and org-agenda/org-clock stay deferred until now.
  (require 'org-clock)
  (require 'org-duration)
  (with-current-buffer (find-file-noselect my-meeting-log-file)
    (save-excursion
      (my-meeting-log--ensure-week-summary (format-time-string "%G-W%V" start-time))
      (goto-char (point-max))
      (let* ((drawer (org-clock-into-drawer))
             (minutes (max 0 (round (/ (float-time (time-subtract end-time start-time)) 60))))
             (clock-line (format "CLOCK: %s--%s =>  %s\n"
                                 (format-time-string (org-time-stamp-format t t) start-time)
                                 (format-time-string (org-time-stamp-format t t) end-time)
                                 (org-duration-from-minutes minutes))))
        (insert (format "* %s\n%s\n%s\n"
                        title
                        (format-time-string (org-time-stamp-format t) start-time)
                        (if (stringp drawer)
                            (format ":%s:\n%s:END:" drawer clock-line)
                          clock-line)))))
    (org-update-all-dblocks)
    (save-buffer)))

(defun my-meeting-log-record-dismissed-appointments (keys)
  "Log clocked time for each dismissed appointment in KEYS.
See `my-appt-due-list' above for the format. Looks up each appointment's
scheduled start/end in `my-meetings-file' and records that range as a
CLOCK entry in `my-meeting-log-file'. A lookup miss or write failure is
reported to *Messages* and otherwise ignored. This must never block
dismissing the mode-line notice."
  (let* ((today (time-to-days nil))
         (all-entries (my-meeting-log--parse-calendar-entries (find-file-noselect my-meetings-file)))
	 ;; filter to today first.
         (entries (seq-filter (lambda (entry) (= (time-to-days (nth 2 entry)) today))
                              all-entries)))
    (dolist (key keys)
      (condition-case err
          (let ((entry (my-meeting-log--match-entry (car key) (cdr key) entries)))
            (if entry
                (my-meeting-log--append-clock (cdr key) (nth 2 entry) (nth 3 entry))
              (message "my-meeting-log: no calendar.org match for %S" (cdr key))))
        (error (message "my-meeting-log: couldn't log %S: %s" (cdr key) (error-message-string err)))))))

;; mouse support
;; This is fairly expensive so we defer it until org is actually loaded
;; rather than paying the cost on every startup.
(with-eval-after-load 'org
  (require 'org-mouse))

;; hide emphasis markers
(setq org-hide-emphasis-markers t)

;; word wrap for normal text and stripe mode for tables
(with-eval-after-load 'org
  (add-hook 'org-mode-hook #'visual-line-mode)
  ;; this overstripes things. Revisit table formatting
  ;;  (add-hook 'org-mode-hook #'stripe-buffer-mode)
  (my-ignore (add-hook 'org-mode-hook (lambda() (setq line-spacing 0.5)))))

;; set the org-agenda prefix to skip printing the source files
(setq org-agenda-prefix-format '(
				 ;; (agenda  . " %i %-12:c%?-12t% s") ;; file name + org-agenda-entry-type
				 (agenda  . " %-12t ")
				 (timeline  . "  % s")
				 (todo  . " %i %-12:c")
				 (tags  . " %i %-12:c")
				 (search . " %i %-12:c")))

;; Meetings live in Org now (`my-meetings-file'), not the diary.
(setq org-agenda-include-diary nil)

;; `org-agenda-add-time-grid-maybe' only applies the `org-agenda-current-time'
;; face from character 2 onward, leaving the leading prefix (a space and the
;; first digit of the padded time, from our " %-12t " prefix format)
;; unfaced. Extend the face to cover the whole line.
(defun my-org-agenda-extend-current-time-face (list)
  "Face for the prefix of the `org-agenda' time portion in LIST."
  (dolist (item list list)
    (when (and (stringp item)
               (> (length item) 2)
               (eq (get-text-property 2 'face item) 'org-agenda-current-time))
      (put-text-property 0 2 'face 'org-agenda-current-time item))))

(advice-add 'org-agenda-add-time-grid-maybe :filter-return
            #'my-org-agenda-extend-current-time-face)

;; replace the default "?" binding with describe-mode to show the full keymap
(with-eval-after-load 'org-agenda
  (define-key org-agenda-mode-map "?" #'describe-mode))

;; 3 States for TODO
(setq org-todo-keywords
      '((sequence "TODO" "BLOCKED" "|" "DONE" )))

;; Autolist completion
(use-package org-autolist
  :ensure t
  :hook (org-mode . org-autolist-mode))

;; org-modern styling - handles bullets, checkboxes, styling of todo, timestamps etc.
;; disable table formatting in favor of org-pretty-table because of header rendering issues
(use-package org-modern
  :defer t
  :ensure t
  :hook (org-mode . org-modern-mode)
  :config
  (setq org-modern-table nil)
  ;; Level-3's default fold indicator (⯈/⯆, U+2BC8/U+2BC6) lives in the sparse
  ;; Miscellaneous Symbols and Arrows block and doesn't render in our fonts, so
  ;; reuse level 4.
  (setq org-modern-fold-stars
        '(("▶" . "▼") ("▷" . "▽") ("▹" . "▿") ("▹" . "▿") ("▸" . "▾"))))

;; Indent by heading depth
(setq org-startup-indented t)

;; Setup the standup summary capture template
(defconst my-capturefile (file-name-concat my-org-root "standup.org") "Standup summary filename.")
(setq org-capture-templates
      '(    ;; ... other templates

	("s" "Standup Entry"
         entry (file+datetree my-capturefile )
         "* %?"
         :empty-lines 1)

        ;; ... other templates
	))

;; Show up to 4 levels of org headings in the imenu and imenu-list
;; This is set due to how expensive building the org imenu tree is.
(setq org-imenu-depth 4)

;; I'm using org-pretty-table rather than org-modern's support for now
;; because it works better
(use-package org-pretty-table
  :vc (:url "https://github.com/Fuco1/org-pretty-table")
  :config
  :hook (org-mode . org-pretty-table-mode)
  )

;; SVG calendar view
(use-package org-timegrid
  :vc (:url "https://github.com/Gleek/org-timegrid")
  :commands (org-timegrid-week)
  ;; Add the daily strip at the top of agendas. Deferred to `org-agenda'
  ;; loading (not `:init', which would run at startup) so that enabling the
  ;; strip mode doesn't force org-agenda's own require chain eagerly.
  :init
  (with-eval-after-load 'org-agenda
    (org-timegrid-agenda-mode 1))
  (with-eval-after-load 'org-timegrid-agenda
    ;; The strip otherwise mirrors `org-starting-day', which for our default
    ;; Monday-anchored weekly agenda span is the preceding Monday, not
    ;; today -- keep the strip itself always on today regardless of span.
    (advice-add 'org-timegrid-agenda--display-day :override
                (lambda () (calendar-absolute-from-gregorian (calendar-current-date))))))

(my-profile-mark "Terminal support")
;;; Terminal support via ghostel
;; Modifications include:
;; 1. Support for the capslock key used as ESC to flow through to ghostel.
;; 2. Disabling pixel scrolling in ghostel mode which interacts poorly.
;; 3. Kill/Yank integration for readline i.e. bash.
;; 4. OSC hyperlink handling (cut/paste semantics)
;; 5. OSC notification integration for busy/needs input.

;; Terminal support requires some additions on the shell side to work best.

;; 1. Alias `eza --hyper-link`to `ls` which allows directly clicking on the output of ls to open a
;; file or treat it like a single unit in my case for pasting.

;; 2. Also define a bash function for general file opens in your bashrc or zshrc
;; ```
;; e() {
;;    if [[ -n "$INSIDE_EMACS" ]]; then
;;       ghostel_cmd find-file $*
;;    else
;;	echo "Not running ghostel"
;;    fi
;;}
;; ```

;; 3. The shell title will also reflect in the emacs tabs. I use:
;; ```
;; # Inside Emacs (ghostel) the tab title is owned by Emacs: set-tab-title sends it
;; # there (where it is persisted in the desktop) and the prompt only reports the
;; # unique default name.  Elsewhere the shell keeps the title in MY_TITLE.
;; interal-set-window-title() {
;;    if [[ -n "$INSIDE_EMACS" ]]; then
;;        [[ -z "$DEFAULT_TAB_TITLE" ]] && claim-default-tab-title
;;        printf '\e]0;%s\a' "${MY_TITLE:-$DEFAULT_TAB_TITLE}"
;;    else
;;        printf '\e]0;\xe2\x80\x83%s%s\a' "${MY_TITLE:+$MY_TsITLE }" "$(abbrev-path)"
;;    fi
;; }

;; # function meant for interactive use
;; set-tab-title() {
;;     if [[ -n "$INSIDE_EMACS" ]] && declare -F ghostel_cmd >/dev/null; then
;;         ghostel_cmd set-tab-title "$@"
;;     else
;;         export MY_TITLE=$*
;;     fi
;; }

;; export PROMPT_COMMAND=interal-set-window-title
;; ```

(defvar-local my-ghostel-input-needed nil
  "Non-nil when the terminal sent a notification and no input has followed.")

(use-package ghostel
  :ensure t
  :defer t
  ;; my-ghostel-dwim is defined in :config below, so :bind makes it an autoload
  ;; that loads ghostel on first use instead of a void/non-command symbol.
  :bind (("C-c t" . my-ghostel-dwim))
  :config
  ;; OSC 9 / OSC 777 notifications (e.g. Claude Code waiting on you) flag the
  ;; buffer as needing input until the next keystroke or command.
  (defun my-ghostel--set-input-needed (value)
    (unless (eq value my-ghostel-input-needed)
      (setq my-ghostel-input-needed value)
      (force-mode-line-update t)
      (tab-line-force-update t)))

  (defun my-ghostel-notify (title body)
    (my-ghostel--set-input-needed t)
    (ghostel-default-notify title body))
  (setq ghostel-notification-function #'my-ghostel-notify)

  (define-advice ghostel--on-user-input (:before () my-clear-input-needed)
    (my-ghostel--set-input-needed nil))
  (add-hook 'ghostel-command-start-functions
            (lambda (_buf) (my-ghostel--set-input-needed nil)))

  (defcustom my-ghostel-escape-timeout 0.25
    "Seconds to wait after Esc for a key that should become Meta in Emacs."
    :type 'number
    :group 'environment)

  (defun my-ghostel-escape ()
    "Esc: M-<key> for keys in `ghostel-keymap-exceptions', else send Esc to
the terminal."
    (interactive)
    (let ((next (read-event nil nil my-ghostel-escape-timeout)))
      (if (and (characterp next)
               (member (format "M-%c" next) ghostel-keymap-exceptions))
          (setq unread-command-events
                (list (logior next (ash 1 27))))
        (ghostel--send-event)
        (when next (push next unread-command-events)))))

  ;; Let tab switching reach Emacs instead of being sent to the terminal.
  ;; `setopt' runs the :set function that rebuilds the semi-char keymap,
  ;; so bind <escape> only afterwards or the rebuild wipes it.
  (setopt ghostel-keymap-exceptions
          (append ghostel-keymap-exceptions '("C-<tab>" "C-S-<tab>")))

  (define-key ghostel-semi-char-mode-map (kbd "<escape>") #'my-ghostel-escape)

  ;; Start new terminals in the current project's root, else the current directory.
  (define-advice ghostel (:around (fn &rest args) my-start-in-project-root)
    (let* ((project (project-current nil))
           (default-directory (if project (project-root project) default-directory))
           (buf (apply fn args)))
      (when (and project (buffer-live-p buf))
        (with-current-buffer buf
          (tab-plus-repin-buffer (project-root project))))
      buf))

  ;; Mirror readline cuts into the Emacs kill ring, then let the shell do the cut.
  (defun my-ghostel-kill-range (kind)
    "Return (BEG . END) of the input text readline KIND would cut, or nil."
    (when-let* ((cur ghostel--cursor-char-pos)
                (start (or (ghostel-input-start-point)
                           (save-excursion (goto-char cur) (line-beginning-position)))))
      (save-excursion
        (goto-char cur)
        (pcase kind
          ('line-end (cons cur (line-end-position)))
          ('line-start (cons (max start cur) cur))
          ('bigword-back
           (skip-chars-backward " \t" start)
           (skip-chars-backward "^ \t\n" start)
           (cons (point) cur))
          ('word-back
           (skip-chars-backward "^[:alnum:]" start)
           (skip-chars-backward "[:alnum:]" start)
           (cons (point) cur))
          ('word-forward
           (let ((limit (line-end-position)))
             (skip-chars-forward "^[:alnum:]" limit)
             (skip-chars-forward "[:alnum:]" limit)
             (cons cur (point))))))))

  (defun my-ghostel-kill-and-send (kind)
    (unless (ghostel-alt-screen-p)
      (when-let* ((range (my-ghostel-kill-range kind))
                  (text (string-trim-right
                         (buffer-substring-no-properties (car range) (cdr range)))))
        (unless (string-empty-p text)
          (if (eq last-command 'my-ghostel-kill)
              (kill-append text (memq kind '(bigword-back word-back line-start)))
            (kill-new text))
          (setq this-command 'my-ghostel-kill))))
    (ghostel--send-event))

  (dolist (spec '(("C-k" . line-end) ("C-u" . line-start) ("C-w" . bigword-back)
                  ("M-DEL" . word-back) ("<M-backspace>" . word-back)
                  ("M-d" . word-forward)))
    (let ((kind (cdr spec)))
      (define-key ghostel-semi-char-mode-map (kbd (car spec))
                  (lambda () (interactive) (my-ghostel-kill-and-send kind)))))

  (defun my-git-edit-file (file)
    "Open FILE in another window; on first save, kill it and resume the terminal.
Resumes by sending Return to the ghostel buffer that requested the edit, which
releases the editor script (e2.sh) waiting on it so git sees the saved file.
A window created for the edit is deleted afterwards."
    (let* ((term (current-buffer))
           (old-windows (window-list nil 'no-minibuf)))
      (find-file-other-window file)
      (let* ((buf (current-buffer))
             (win (get-buffer-window buf))
             (created (and win (not (memq win old-windows)))))
        (add-hook 'after-save-hook
                  (lambda ()
                    (run-at-time
                     0 nil
                     (lambda ()
                       ;; `with-editor-finish' may already have killed BUF.
                       (when (buffer-live-p buf)
                         (let ((kill-buffer-query-functions nil))
                           (kill-buffer buf)))
                       (when (and created (window-live-p win)
                                  (not (one-window-p t)))
                         (delete-window win))
                       (when (and (buffer-live-p term)
                                  (with-current-buffer term
                                    (derived-mode-p 'ghostel-mode)))
                         (with-current-buffer term
                           (ghostel-send-string "\r"))))))
                  nil t))))

  (with-eval-after-load 'ghostel
    (add-to-list 'ghostel-eval-cmds '("git-edit" my-git-edit-file)))

  (defun my-ghostel-click-link (event)
    "Paste the path of the file link clicked in EVENT at the prompt.
Other kinds of links are opened with `ghostel-open-link-at-click'.
Either way the file path or URI is also added to the kill ring."
    (interactive "e")
    (let* ((uri (ghostel--uri-at-pos (posn-point (event-start event))))
           (file (cond
                  ((and uri (string-match ghostel--fileref-regex uri))
                   (match-string 1 uri))
                  ((and uri (string-match "\\`file://\\(?:localhost\\)?\\(/.*\\)" uri))
                   (url-unhex-string (match-string 1 uri))))))
      (when (or file uri) (kill-new (or file uri)))
      (if file
          (progn (ghostel--on-user-input)
                 (ghostel--paste-text (concat (shell-quote-argument file) " ")))
        (ghostel-open-link-at-click event))))

  (with-eval-after-load 'ghostel-links
    (define-key ghostel-link-map (kbd "<mouse-1>") #'my-ghostel-click-link)
    (define-key ghostel-link-map (kbd "<mouse-2>") #'my-ghostel-click-link))

  ;; add onto project-switch
  (setq project-switch-commands  (cl-remove 'project-eshell  project-switch-commands :key #'car))

  (defun my-ghostel-project (&optional arg)
    "Run `ghostel-project' with ARG, titling the shell if it was newly started.
The title is the project root's directory name."
    (let* ((root (project-root (project-current t)))
           (existing (get-buffer (ghostel--project-buffer-name root)))
           (buf (ghostel-project arg)))
      (when (and (not existing) (buffer-live-p buf))
        (with-current-buffer buf
          (my-ghostel-set-title
           (file-name-nondirectory (directory-file-name root)))))
      buf))

  (defun my-ghostel-project-switch ()
    "Start or visit the project's ghostel and show the Project tab filter.
A newly created shell gets the project root as its tab title."
    (interactive)
    (my-ghostel-project current-prefix-arg)
    (when (fboundp 'tab-plus-select-group)
      (tab-plus-select-group "Project")))

  (add-to-list 'project-switch-commands '(my-ghostel-project-switch "Ghostel" ?t) t)

  (defun my-ghostel-dwim (&optional arg)
    "Open or reuse the current project's ghostel, else the global `ghostel'.
From the project's primary terminal, switch to its secondary one if any.
ARG is passed through to either command."
    (interactive "P")
    (let* ((root (tab-plus-buffer-project-root (current-buffer)))
           ;; Reuse any terminal tab-plus assigns to this project, including ones
           ;; pinned to it or created via plain `ghostel' (whose identity
           ;; `ghostel-project' would not match).
           (terms (and root (not arg) (my-ghostel--project-terminals root)))
           (existing (if (and (eq (current-buffer) (car terms)) (cdr terms))
                         (cadr terms)
                       (car terms))))
      (cond (existing (pop-to-buffer existing
                                     (append display-buffer--same-window-action
                                             '((category . comint)))))
            ((project-current nil) (my-ghostel-project arg))
            (t (ghostel arg)))))

  (defun my-ghostel--project-terminals (root)
    "Return live ghostel buffers whose tab-plus project root is ROOT."
    (seq-filter (lambda (b)
                  (and (buffer-local-value 'ghostel--term b)
                       (equal (tab-plus-buffer-project-root b) root)))
                (ghostel--all-buffers)))

  (defun my-ghostel-other ()
    "Switch to a secondary ghostel in the current project, creating it if needed.
The primary terminal (the one `my-ghostel-dwim' reuses) is never returned.
Returns the buffer."
    (interactive)
    (let* ((root (tab-plus-buffer-project-root (current-buffer)))
           (terms (and root (my-ghostel--project-terminals root)))
           (others (cdr terms))
           (target (or (seq-find (lambda (b) (not (eq b (current-buffer)))) others)
                       (car others))))
      (if target
          (pop-to-buffer target
                         (append display-buffer--same-window-action
                                 '((category . comint))))
        (let ((default-directory (or root default-directory))
              (ghostel-buffer-name (if root
                                       (ghostel--project-buffer-name root)
                                     ghostel-buffer-name)))
          ;; A fresh buffer takes the next free name, so the existing primary
          ;; (if any) keeps its identity.
          (ghostel '(4))))))
  )


(with-eval-after-load 'nerd-icons
  (add-to-list 'nerd-icons-mode-icon-alist
               '(ghostel-mode nerd-icons-mdicon "nf-md-ghost" :face nerd-icons-lblue)))

;; make copy mode happen automatically on a highlighted selection in bash
(add-hook 'ghostel-mode-hook (lambda () (setq-local mouse-drag-copy-region t)))

;; Persist ghostel buffers in the desktop: only the name and directory come back,
;; as a fresh shell (running processes can't be restored).  The handler is
;; registered here rather than in the use-package block because ghostel is
;; deferred and `desktop-read' needs the handler before ghostel loads.
(defvar-local my-ghostel-user-title nil
  "Tab title set from the shell via `set-tab-title', or nil.
Owned by Emacs so it can be saved in the desktop; it overrides the
terminal-reported title in the buffer name.")

(defun my-ghostel-set-title (&rest words)
  "Set `my-ghostel-user-title' from WORDS (empty clears it).
Called from the shell via `ghostel-eval-cmds'; the buffer is renamed when
the next prompt reports its title."
  (setq my-ghostel-user-title
        (let ((title (string-trim (string-join words " "))))
          (unless (string-empty-p title) title))))

(defun my-ghostel-buffer-name (title)
  "Set the current ghostel buffer name based on TITLE and a user override."
  (if my-ghostel-user-title
      (format "*ghostel: %s*" my-ghostel-user-title)
    (ghostel-buffer-name-by-title title)))

(defvar ghostel--command-running)
(defvar ghostel--managed-buffer-name)
(defvar ghostel--buffer-identity)

(defun my-ghostel-tab-name (name buffer)
  "Return the tab text for ghostel BUFFER named NAME.
Strips the \"*ghostel: \" decoration (keeping any <N> suffix) and adds a
a status icon: keyboard when input is needed, spinner when a command is
running, otherwise a terminal icon."
  (when (string-match "\\`\\*ghostel: \\(.*\\)\\*\\(<[0-9]+>\\)?\\'" name)
    (setq name (concat (match-string 1 name) (match-string 2 name))))
  ;; The shell title starts with an em space; `nobreak-char-display' would underline it.
  (setq name (string-replace "\u2003" " " name))
  (cond
   ((buffer-local-value 'my-ghostel-input-needed buffer)
    (concat (my-modeline-keyboard-icon) "  " name))
   ((buffer-local-value 'ghostel--command-running buffer)
    (concat (my-modeline-busy-icon) "  " name))
   (t
    (concat (when-let* ((icon (my-modeline-icon-safe
                               #'nerd-icons-octicon "nf-oct-terminal")))
              (concat icon "  "))
            name))))

(with-eval-after-load 'ghostel
  (add-to-list 'ghostel-eval-cmds '("set-tab-title" my-ghostel-set-title))
  (setq ghostel-buffer-name-function #'my-ghostel-buffer-name))

(defun my-ghostel-desktop-persistent-info (_dirname)
  "Create a list for serialization of ghostel buffers to the desktop file."
  (list :directory default-directory :identity ghostel--buffer-identity
        :title my-ghostel-user-title
        :project (tab-plus-buffer-project-root (current-buffer))))

(add-hook 'ghostel-mode-hook
          (lambda () (setq-local desktop-save-buffer #'my-ghostel-desktop-persistent-info)))

(defun my-ghostel-desktop-restore (_file-name buffer-name misc)
  "Custom desktop restore function for ghostel BUFFER-NAME with MISC info.
See `my-ghostel-desktop-persistent-info' for the format."
  (require 'ghostel)
  (let* ((default-directory (or (plist-get misc :directory) default-directory))
         ;; Prefix arg forces a new buffer (never reuses a live one); `ghostel'
         ;; pops to it, but desktop restores the layout itself.
         (buffer (save-window-excursion (ghostel '(4)))))
    (with-current-buffer buffer
      ;; Take the saved name so the by-name view lookup after desktop-read hits.
      (rename-buffer buffer-name t)
      ;; Otherwise ghostel sees a manual rename and stops renaming on title changes.
      (setq ghostel--managed-buffer-name (buffer-name))
      (setq my-ghostel-user-title (plist-get misc :title)
            ghostel--buffer-identity (or (plist-get misc :identity) (buffer-name)))
      (when-let* ((project (plist-get misc :project)))
        (tab-plus-repin-buffer project)))
    buffer))

(with-eval-after-load 'desktop
  (add-to-list 'desktop-buffer-mode-handlers
               '(ghostel-mode . my-ghostel-desktop-restore)))

(my-profile-mark "Programming modes")
;;; Programming modes

;; magit - git porcelain installation.
;; transient is bundled with Emacs, but the bundled copy here is older than
;; what current magit requires. Explicitly managing it via package.el gets a
;; fresh install that satisfies magit's minimum.
(use-package transient
  :ensure t
  :defer t)

(use-package magit
  :ensure t
  :defer t)

;; For all programming modes - use line numbers in the margin, turn on column tracking
;; and turnoff the fringe line overflow markers since the line numbers show the same
;; thing and are much easier to see.
(defun my-common-prog-mode-setup ()
  "Common setup for all programming modes."
  (display-line-numbers-mode)
  (setq-local fringe-indicator-alist
              (delq (assq 'continuation fringe-indicator-alist)
                    fringe-indicator-alist))
  (column-number-mode))

;; Add ansi color code support to all compilation buffers.
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;; Name each byte-compile log buffer after the file being compiled, so
;; "*Compile-Log: foo.el*" is identifiable in the buffer list instead of one
;; shared "*Compile-Log*" mixing every file.
(defvar byte-compile-log-buffer)
(with-eval-after-load 'bytecomp
  (define-advice byte-compile-file (:around (orig filename &rest args) my/per-file-log)
    (let ((byte-compile-log-buffer
           (if (equal byte-compile-log-buffer "*Compile-Log*")
               (format "*Compile-Log: %s*" (file-name-nondirectory filename))
             byte-compile-log-buffer)))
      (apply orig filename args))))

;; Set display line number mode on
(add-hook 'prog-mode-hook #'my-common-prog-mode-setup)

;;;; Project.el settings.

;; Set project boundary at the first build.gradle found as well
(setopt project-vc-extra-root-markers '("build.gradle" "pom.xml"))

;;;; treesit-fold - useful for folding things like imports in java
;;
;; Java's grammar has no single node wrapping all the imports -- each
;; import_declaration is just a sibling of the next, so folding on
;; import_declaration alone (e.g. via treesit-fold-range-seq) only ever
;; folds one import. This walks forward across the run of consecutive
;; import_declaration (and interleaved comment) siblings so that folding
;; on any import line collapses that line and every import after it.
(defun treesit-fold-range-java-imports (node offset)
  "Fold the contiguous run of Java import declarations starting at NODE and OFFSET."
  (let ((last-node node)
        (sibling (treesit-node-next-sibling node t)))
    (while (member (treesit-node-type sibling)
                   '("import_declaration" "line_comment" "block_comment"))
      (when (equal (treesit-node-type sibling) "import_declaration")
        (setq last-node sibling))
      (setq sibling (treesit-node-next-sibling sibling t)))
    (unless (treesit-node-eq last-node node)
      (treesit-fold--cons-add
       (cons (treesit-node-start node) (treesit-node-end last-node))
       offset))))

;; Automatically fold the import block when a Java buffer is opened, called
;; from `setup-common-java' below.
(defun treesit-fold-close-java-imports ()
  "Fold the run of Java import declarations at the top of the buffer, if any."
  (when (and (treesit-available-p) (treesit-parser-list) (treesit-fold-usable-mode-p))
    (when-let* ((first-import
                 (seq-find (lambda (n) (equal (treesit-node-type n) "import_declaration"))
                           (treesit-node-children (treesit-buffer-root-node)))))
      ;; `treesit-fold-summary-java' recovers the folded node from `point',
      ;; so move there rather than passing the node to `treesit-fold-close'
      ;; directly -- see the comment above `treesit-fold-summary-java'.
      (goto-char (treesit-node-start first-import))
      (treesit-fold-close))))

(defun treesit-fold-summary-java (doc-str)
  "Summarize a folded Java DOC-STR by the tree-sitter node type it came from."
  (let* ((node (treesit-fold--foldable-node-at-pos))
         (type (and node (treesit-node-type node))))
    (if (member type '("block_comment" "line_comment"))
        (treesit-fold-summary-javadoc doc-str)
      (or type (treesit-fold-summary-javadoc doc-str)))))

;; Add a "Fold Line" entry to the right-click context menu when the click
;; lands on the line-number gutter (see `my-line-number-click-pos').
(defun context-menu-fold-line (menu click)
  "Add a fold-line entry to MENU when CLICK lands on the line-number gutter."
  (when (and (bound-and-true-p display-line-numbers-mode)
             (treesit-available-p)
             (treesit-parser-list)
             (treesit-fold-usable-mode-p))
    (let ((pos (my-line-number-click-pos click)))
      (when (and pos (treesit-fold--foldable-node-at-pos pos))
        (define-key menu [treesit-fold-line]
		    `(menu-item "Fold Line"
				,(lambda ()
				   (interactive)
				   ;; `treesit-fold-summary-java' recovers the folded
				   ;; node from `point', so move there rather than
				   ;; passing the node to `esit-fold-close' directly.
				   (save-excursion
				     (goto-char pos)
				     (treesit-fold-close)))
				:help "Fold the code at this line")))))
  menu)

(use-package treesit-fold
  :vc (:url "https://github.com/emacs-tree-sitter/treesit-fold")
  ;; Only java-mode/java-ts-mode buffers actually call into this (see
  ;; `setup-common-java'), so there's no need to load it eagerly at
  ;; startup -- its own autoloads cover `treesit-fold-mode' et al, and
  ;; that first call is what triggers this :config block to run.
  :defer t
  :config
  ;; Add a rule for java-mode and java-ts-mode to fold the whole run of imports at once
  (dolist (mode '(java-mode java-ts-mode))
    (push '(import_declaration . treesit-fold-range-java-imports)
          (alist-get mode treesit-fold-range-alist)))
  (dolist (mode '(java-mode java-ts-mode))
    (setf (alist-get mode treesit-fold-summary-parsers-alist)
          #'treesit-fold-summary-java))
  (add-hook 'context-menu-functions #'context-menu-fold-line))

;;;; Java

;; set java home
(defgroup my-environment nil
  "Personal environment config."
  :group 'environment)

(defun my-java-home-set (symbol value)
  "Set SYMBOL `my-java-home' to VALUE and propagate it to dependent Java tooling.
Re-applies JAVA_HOME and the jdtls settings derived from it so
customizing `my-java-home' (e.g. via \\[customize-variable]) takes
effect without a restart."
  (set-default symbol value)
  (setenv "JAVA_HOME" value)
  (setq my-jdtls-settings `(:java (:home ,value)))
  (setq-default eglot-workspace-configuration
                (plist-put (and (default-boundp 'eglot-workspace-configuration)
                                (default-value 'eglot-workspace-configuration))
                           :java (plist-get my-jdtls-settings :java))))

(defcustom my-java-home
  (expand-file-name "~/.jenv/versions/21.0")
  "Java path used by eglot/jdtls."
  :type 'directory
  :set #'my-java-home-set
  :group 'environment)

;; Establish the initial jdtls settings derived from my-java-home.
;; This is the single source of truth for that derivation -- see
;; `my-java-home-set', which also reruns it on later customization.
(my-java-home-set 'my-java-home my-java-home)

(defun setup-common-java ()
  "Common setup for java."
  (setq c-basic-offset 4
        tab-width 4
        indent-tabs-mode t)
  (setq-local imenu-depth 3)
  (setq-local imenu-create-index-function 'ilist-plus-java-ts-index)
  (treesit-fold-mode)
  (hl-line-mode)
  (treesit-fold-close-java-imports))

(add-hook 'java-mode-hook 'setup-common-java)
(add-hook 'java-ts-mode-hook 'setup-common-java)

;; The Java tree-sitter grammar isn't bundled with Emacs. Run
;; `M-x treesit-install-language-grammar RET java' once (needs a C compiler)
;; and restart; until then Java buffers stay in `java-mode'. It isn't built
;; automatically at startup because a failed build would block every launch.
(with-eval-after-load 'treesit
  (add-to-list 'treesit-language-source-alist
               '(java "https://github.com/tree-sitter/tree-sitter-java")))

(when (and (treesit-available-p) (treesit-language-available-p 'java))
  (setq major-mode-remap-alist
	'((java-mode . java-ts-mode))))

;;;; eglot

;; eglot configuration.
(setq eglot-max-file-watches 5000)
;; jdtls registers a watcher whose baseUri is the project's parent directory.
;; Eglot honors that with a synchronous `find' over the whole parent tree,
;; which froze Emacs for minutes when the parent is a large ~/dev.
(setq eglot-watch-files-outside-project-root nil)
(setq eglot-connect-timeout 180)
;; eglot really floods the progress queue during initial connections
;; and it cuts overhead to have a larger one
(setq read-process-output-max (* 1024 1024))
(setq eglot-report-progress 'messages) ;; progress updates in the message bar
;; tree sitter is fine for faces and we don't need highlighting on the current line.
(setq eglot-ignored-server-capabilities '(:semanticTokensProvider :documentHighlightProvider))
(setq eglot-stay-out-of '(imenu)) ;; Use my version
;; asynchronous connections to not freeze during initial handshake.
(setq eglot-sync-connect nil)

;; prettier format for the json rpc - needed a bit less with the eglot-report-progress to
;; messages buffer but still easier to parse
(setq eglot-events-buffer-config '(:size 2000000 :format short))

(defvar eglot-suppressed-progress-titles '("Publish Diagnostics")
  "A list of progress title to suppress showing on the modeline.
$/progress titles are never reported to the message bar or mode line,
not even the `report' updates. jdtls fires its \"Publish
Diagnostics\" task on essentially every edit, which drowns out
everything else `eglot-report-progress' shows, and none of its
begin/report/end carries anything useful anyway.")

(defvar eglot--suppressed-progress-tokens (make-hash-table :test #'equal)
  "Tokens of in-flight $/progress tasks currently being fully suppressed.
LSP guarantees a task's token is stable across its begin/report/end
notifications, so membership here is tracked from begin to end.")

(with-eval-after-load 'eglot
  (cl-defmethod eglot-handle-notification
    :around (_server (_method (eql $/progress)) &key token value &allow-other-keys)
    (let ((kind (plist-get value :kind))
          (title (plist-get value :title)))
      ;; `title' is only ever present on `begin' -- `report'/`end' carry nil,
      ;; so whether a token is suppressed has to be decided now and remembered.
      (when (and (equal kind "begin")
                 (member title eglot-suppressed-progress-titles))
        (puthash token t eglot--suppressed-progress-tokens))
      (let ((fully-suppressed (gethash token eglot--suppressed-progress-tokens)))
        (when (equal kind "end")
          (remhash token eglot--suppressed-progress-tokens))
        (unless fully-suppressed
          (cl-call-next-method))))))

;; Simplify eglot's progress reporter to not throttle. Its more useful to see them all.
(with-eval-after-load 'eglot
  (defalias 'eglot--reporter-update
    (lambda (reporter value &optional update-text)
      (progress-reporter-force-update reporter value nil update-text))))

;; Several errors  are false positives that I don't want to see in the
;; warning buffer.
;; 1. an attempt to reload the core of jdtls that can never happen.
;; 2. a race to find junit tests before the metadata is setup.
(defvar my-jdtls-suppressed-error-messages
  '("Cannot refresh bundle org.eclipse.jdt.ls.core because its dependency closure includes the org.eclipse.jdt.ls.core bundle."
    "at com.microsoft.java.test.plugin.searcher.JUnit5TestSearcher")
  "List of jdtls messages to suppress.")

;; Report back warnings of interest after eglot loads
(with-eval-after-load 'eglot
  (cl-defmethod eglot-handle-notification
    :before (_server (_method (eql window/logMessage)) &key type message &allow-other-keys)
    (when (and (eql type 1)
               (not (seq-some (lambda (s) (string-search s message))
                              my-jdtls-suppressed-error-messages)))
      (display-warning
       'jdtls
       (format "jdtls error: %s" (car (split-string message "\n")))
       :warning))))

;; Context menu additions for eglot/dape
(defun my-eglot-dape-context-menu (menu _click)
  "Augment context MENU with Eglot (LSP) and Dape (Debug) commands."
  (when (derived-mode-p 'prog-mode)
    ;; --- EGLOT (LSP) SECTIONS ---
    (when (bound-and-true-p eglot--managed-mode)
      (define-key-after menu [eglot-sep] '(menu-item "---"))
      (define-key-after menu [eglot-code-actions]
        '(menu-item "LSP Code Actions" eglot-code-actions :help "Execute LSP code actions")))

    ;; --- DAPE (Debugger) SECTIONS ---
    (when (featurep 'dape)
      (define-key-after menu [dape-sep] '(menu-item "---"))
      (define-key-after menu [dape-toggle-breakpoint]
        '(menu-item "Toggle Breakpoint" dape-toggle-breakpoint :help "Set/unset breakpoint"))
      (define-key-after menu [dape-step-in]
        '(menu-item "Debug: Step In" dape-step-in :help "Step into function"))
      (define-key-after menu [dape-next]
        '(menu-item "Debug: Next (Step Over)" dape-next :help "Step over line"))))
  menu)

;; Hook it into the native context menu system
(add-hook 'context-menu-functions #'my-eglot-dape-context-menu)

;; Dictionary/thesaurus lookups for text modes
(defun my-context-menu-lookup-word (click)
  "Return the active region's text, or the word at CLICK, or nil."
  (if (use-region-p)
      (buffer-substring-no-properties (region-beginning) (region-end))
    (let ((pos (and click (posn-point (event-end click)))))
      (save-excursion
        (when pos (goto-char pos))
        (thing-at-point 'word t)))))

(defun my-context-menu-dictionary (menu click)
  "Add dictionary and thesaurus lookups to MENU in `text-mode' buffers on CLICK.
They go right after the main undo/cut/copy/paste block."
  (when-let* (((derived-mode-p 'text-mode))
              (word (my-context-menu-lookup-word click)))
    (let* ((keys-in-menu (mapcar (lambda (e) (and (consp e) (car e))) (cdr menu)))
           (anchor (car (memq 'middle-separator keys-in-menu)))
           (after-anchor (and anchor (cdr (memq anchor keys-in-menu))))
           (keys (list (cons 'my-lookup-dictionary
                             `(menu-item ,(format "Look up \"%s\" in dictionary" (truncate-string-to-width word 20 nil nil "…"))
                                         ,(lambda () (interactive) (dictionary-search word))
                                         :help "Look up in the dictionary"))
                       (cons 'my-lookup-thesaurus
                             `(menu-item ,(format "Look up \"%s\" in thesaurus" (truncate-string-to-width word 20 nil nil "…"))
                                         ,(lambda () (interactive) (dictionary-search word "moby-thesaurus"))
                                         :help "Look up synonyms in the Moby thesaurus"))))
           (prev anchor))
      (dolist (k keys)
        (define-key-after menu (vector (car k)) (cdr k) prev)
        (setq prev (car k)))
      (when after-anchor
        (define-key-after menu [my-lookup-separator] '(menu-item "---") prev))))
  menu)

(add-hook 'context-menu-functions #'my-context-menu-dictionary 50)

;; my-jsonrpc--log-event's `short' branch is just the preamble
;; (direction/method/id) -- :log-text is only ever populated for
;; internal debug/warn events, never for real protocol messages, so
;; there's normally nothing after it. Inject a summary of :message
;; (method+params, or result/error) as :log-text when one isn't
;; already present; the `full'/`lisp' branches prefer :json/
;; :foreign-message over :log-text, so this only affects `short'.
(defun my-jsonrpc-elide-text-document (params)
  "Copy of PARAMS with params.textDocument.text elided.
That field carries a whole file's contents (e.g. on
textDocument/didOpen) and otherwise floods the short log format.
uri/version and everything else in PARAMS are left untouched."
  (if (and (listp params) (plist-member params :textDocument))
      (let ((td (plist-get params :textDocument)))
        (if (and (listp td) (plist-member td :text))
            (plist-put (copy-sequence params) :textDocument
                       (plist-put (copy-sequence td) :text "<elided>"))
          params))
    params))

(defun my-jsonrpc-elide-token (params)
  "Copy of PARAMS with a top-level :token field elided.
$/progress notifications carry a fresh token on every call and
otherwise flood the short log format with noise."
  (if (and (listp params) (plist-member params :token))
      (plist-put (copy-sequence params) :token "<elided>")
    params))

(defun my-jsonrpc-log-text (message)
  "One-line summary of my-jsonrpc MESSAGE, for `short' events format."
  (cond ((equal (plist-get message :method) "$/progress")
         (let ((value (plist-get (plist-get message :params) :value)))
           (format "%s: %s" (or (plist-get value :kind) "")
                   (or (plist-get value :message) ""))))
        ((plist-get message :method)
         ;; preamble already shows the method name (e.g. "--> $/progress"),
         ;; so only contribute the params here.
         (format "%s" (or (my-jsonrpc-elide-token
                           (my-jsonrpc-elide-text-document
                            (plist-get message :params)))
                          "")))
        ((plist-get message :result)
         (format "=> %s" (plist-get message :result)))
        ((plist-get message :error)
         (format "ERROR %s" (plist-get message :error)))))

(defun my-jsonrpc-skip-message-p (message)
  "Non-nil if MESSAGE shouldn't be logged at all.
Suppresses $/progress begin/end notifications entirely -- `begin'
just opens a task and `end' just closes it, neither carries
anything as useful as the `report' messages in between."
  (and (equal (plist-get message :method) "$/progress")
       (member (plist-get (plist-get (plist-get message :params) :value)
                          :kind)
               '("begin" "end"))))

(defun my-jsonrpc-log-event (connection origin &rest plist)
  "`jsonrpc-event-hook' replacement for `jsonrpc--log-event'.
Drops uninteresting messages and adds a one-line log-text summary.
CONNECTION, ORIGIN are pushed through. PLIST contains the message payload."
  (let ((message (plist-get plist :message)))
    (unless (my-jsonrpc-skip-message-p message)
      (when (and message (not (plist-get plist :log-text)))
        (setq plist (plist-put plist :log-text (my-jsonrpc-log-text message))))
      (apply #'jsonrpc--log-event connection origin plist))))

(with-eval-after-load 'jsonrpc
  (remove-hook 'jsonrpc-event-hook #'jsonrpc--log-event)
  (add-hook 'jsonrpc-event-hook #'my-jsonrpc-log-event))

(defvar my-jdt-uri-cache-dir
  (locate-user-emacs-file "jdtls-decompiled")
  "Cache directory for source decompiled by jdtls from jar files.")

(defun my-jdt-uri-handler (operation &rest args)
  "Handle a file OPERATION with ARGS on jdtls's `jdt://' URIs.

jdtls returns these for definitions/references that resolve into a
class inside a jar (library code, JDK classes) rather than a project
source file. There's no file on disk at that URI, so translate it
into a locally cached decompiled source file fetched from the server
via the `java/classFileContents' request, the first time it's seen."
  (let* ((uri (car args))
         (_ (unless (string-match
                     "\\`jdt://contents/\\([^/]+\\)/\\(.+\\)\\.\\([^.]+\\)\\?" uri)
              (error "Unrecognized jdt:// URI: %s" uri)))
         (jar (match-string 1 uri))
         ;; jdtls encodes the fully-qualified class name with `/' as the
         ;; package separator; use it verbatim so the class name is real
         ;; and readable instead of an opaque hash.
         (class-name (match-string 2 uri))
         (ext (match-string 3 uri))
         (cache-file (expand-file-name
                      (concat class-name "." (if (string= ext "class") "java" ext))
                      (expand-file-name jar my-jdt-uri-cache-dir))))
    (unless (file-readable-p cache-file)
      (let* ((server (eglot-current-server))
             (content (and server
                           (jsonrpc-request server :java/classFileContents
                                            (list :uri uri)))))
        (unless content
          (error "jdtls: No class file contents for %s" uri))
        (make-directory (file-name-directory cache-file) t)
        (with-temp-file cache-file (insert content))))
    (if (memq operation '(expand-file-name file-truename file-local-name))
        cache-file
      (let ((inhibit-file-name-handlers
             (cons 'my-jdt-uri-handler
                   (and (eq inhibit-file-name-operation operation)
                        inhibit-file-name-handlers)))
            (inhibit-file-name-operation operation))
        (apply operation args)))))

(add-to-list 'file-name-handler-alist '("\\`jdt://" . my-jdt-uri-handler))

(defun my-jdtls-cache-dir (&optional project)
  "Return the jdtls `-data' workspace directory.
Either find for the current PROJECT (or `default-directory' if PROJECT
is nil). The workspace is unique per project. This will be the same path
`eglot-server-programs' launches jdtls with."
  (expand-file-name (md5 (or (and project (project-root project))
                             default-directory))
                    (locate-user-emacs-file "jdtls-cache")))

;; Clean function for the jdtls workspace.
(defun my-jdtls-clean-workspace ()
  "Do a full cleanup of the current workspace.
This shots down the current buffer's jdtls connection, deletes its
cached `-data' workspace, and reconnects."
  (interactive)
  (unless (derived-mode-p 'java-mode 'java-ts-mode)
    (user-error "Not in a Java buffer"))
  (let* ((server (eglot-current-server))
         (cache-dir (my-jdtls-cache-dir (and server (eglot--project server))))
         (buf (current-buffer)))
    (unless (file-directory-p cache-dir)
      (user-error "No jdtls workspace found at %s" cache-dir))
    (when server
      (eglot-shutdown server))
    (delete-directory cache-dir t)
    (with-current-buffer buf
      (eglot-ensure))))

(with-eval-after-load 'eglot
  ;; `dape-breakpoint-global-mode' binds [left-fringe mouse-1] globally via
  ;; minor-mode-map-alist, which wins over the fringe bitmap's lack of its
  ;; own keymap -- so with dape's breakpoint mode on, that click always set
  ;; a breakpoint instead of running the code action. Give code actions a
  ;; real keybinding so it doesn't depend on any of these indicators.
  (define-key eglot-mode-map (kbd "C-c C-a") #'eglot-code-actions)
  ;; No fringe/margin glyph or ElDoc hint for available code actions --
  ;; just use `C-c C-a' above when wanted.
  (setq eglot-code-action-indications nil)

  ;; Keep jdtls metadata in a per-project dir under jdtls-cache.
  ;; Must be a lambda, not a precomputed path: eglot only loads
  ;; (and evaluates this let-binding) once, on first use, so a
  ;; a lambda is needed.

  ;; Add on the java.debug.plugin for DAPE and all of the test bundle jars
  ;; except:

  ;; 1. the standalone test-runner jar since we're running embedded.

  ;; 2. org.objectweb.asm/.commons/.tree jars which are already loaded in jdtls's
  ;; base platform

  ;; 3. jacocoagent.jar which isn't a proper OSGi bundle at all

  (add-to-list 'eglot-server-programs
               `((java-mode java-ts-mode)
                 . ,(lambda (&optional _interactive project)
                      (let* ((cache-dir (my-jdtls-cache-dir project)))
                        (list "jdtls"
                              "--jvm-arg=-Djava.import.generatesMetadataFilesAtProjectRoot=false"
                              "-data" cache-dir
                              :initializationOptions
                              (list :settings my-jdtls-settings
				    :bundles (dape-java-get-test-bundle-vector)
				    :extendedClientCapabilities
				    (list :classFileContentsSupport t)
				    )))))))

;;;; eglot for Python

;; Eglot's default `eglot-server-programs' already knows the common Python
;; servers (pylsp, pyright, jedi, ruff, ty) and uses the first one found on
;; PATH. Install one (e.g. `pip install python-lsp-server' or `pyright') and
;; start eglot automatically for python buffers.
(add-hook 'python-mode-hook #'eglot-ensure)
(add-hook 'python-ts-mode-hook #'eglot-ensure)

;;;; DAPE debugging

;; `dape-breakpoint-mode-map' outranks `diff-hl-mode-map' for fringe clicks, so
;; without this a right-click in a Java buffer's fringe prompts for a log
;; breakpoint instead of showing the hunk menu.
(defun my-fringe-context-menu (event)
  "Show the diff-hl menu for a fringe click at EVENT.
If there is no diff hl marker add a dape log breakpoint."
  (interactive "e")
  (if (bound-and-true-p diff-hl-mode)
      (my-diff-hl-fringe-menu event)
    (dape-mouse-breakpoint-log event)))

;; Use dape after eglot is loaded
(use-package dape
  :ensure t
  :after eglot
  :config

  (define-key dape-breakpoint-mode-map [left-fringe mouse-3] #'my-fringe-context-menu)

  (set-face-attribute 'dape-breakpoint-face nil
                      :foreground (modus-themes-get-color-value 'red-syntax t)
		      :weight 'bold)
  ;; Turn on support for adding breakpoints via clicking on the fringe, but only
  ;; for Java buffers: `dape-breakpoint-global-mode' enables it in every
  ;; `prog-mode' buffer and its click bindings then shadow other fringe menus
  ;; such as diff-hl's.  Enabling a globalized mode also covers buffers that
  ;; are already open, which matters since dape loads after the first Java buffer.
  (define-globalized-minor-mode my-dape-java-breakpoint-mode dape-breakpoint-mode
    dape-breakpoint-mode
    :predicate '(java-mode java-ts-mode))
  (my-dape-java-breakpoint-mode 1))

;; Visual debug toolbar (continue/step/restart/quit buttons) for dape.  Rendered
;;  as a header-line in the `*dape-repl*' buffer rather than via
;;  `dape-toolbar-mode''s own dedicated window -- the repl is already open for
;;  the whole debug session, so there's no extra window to lay out.
(use-package dape-toolbar
  :vc (:url "https://github.com/zsxh/dape-toolbar")
  :after dape
  :config
  (defun my-dape-toolbar-header-line-string ()
    "Render `dape-toolbar-buttons' as a clickable header-line string."
    (mapconcat
     #'identity
     (delq nil
           (mapcar
            (lambda (spec)
              (pcase-let ((`(,icon ,command ,help ,face ,predicate) (cdr spec)))
                (when (or (not predicate) (funcall predicate))
                  (propertize (condition-case nil
                                  (nerd-icons-codicon icon)
                                (error (propertize "?" 'face 'warning)))
                              'face `(:inherit ,face :height ,dape-toolbar-button-height)
                              'help-echo help
                              'mouse-face 'highlight
                              'keymap (let ((map (make-sparse-keymap)))
                                        (define-key map [header-line mouse-1] command)
                                        map)))))
            dape-toolbar-buttons))
     "  "))

  (defun my-dape-toolbar-update-repl-header ()
    "Refresh the toolbar header-line in the `*dape-repl*' buffer, if live."
    (when-let* ((buffer (get-buffer "*dape-repl*")))
      (with-current-buffer buffer
        (condition-case err
            (setq header-line-format (my-dape-toolbar-header-line-string))
          (error (message "my-dape-toolbar-update-repl-header: %s" err))))))

  (add-hook 'dape-repl-mode-hook #'my-dape-toolbar-update-repl-header)
  (add-hook 'dape-update-ui-hook #'my-dape-toolbar-update-repl-header))


;; Left-margin arrows next to every jdtls-discovered JUnit test method
;; and, if any test methods were found in the buffer, at the test
;; class's declaration too -- clickable to start the
;; `jdtls-junit-method' or `jdtls-junit' dape config respectively.
;; Shares the left margin with flymake's own indicators
;; (`flymake-indicator-type' is `margins' above) -- flymake only sets
;; `left-margin-width' once, when `flymake-mode' turns on, so it's
;; enough to widen it (never shrink it) to fit both glyphs. A single
;; `mouse-1' binding on the minor mode's own keymap (rather than a
;; `keymap' text property on each overlay) is used so
;; `mouse-3'/context-menu clicks there still fall through normally
;; instead of being shadowed -- the overlay clicked on records which
;; dape config to run, so the one binding can dispatch either arrow.
(with-eval-after-load 'dape

  ;; Load dape-java to setup plumbing.
  (load "dape-java")

  (defface my-dape-run-gutter-face
    '((t :inherit success))
    "Face for the clickable dape-runnable margin arrows.")

  ;; `defvar-local' inside `with-eval-after-load' trips a byte-compiler warning.
  (with-no-warnings
    (defvar-local my-junit-test-gutter-overlays nil
      "Overlays placed by `my-junit-test-gutter-refresh'.")

    (defvar-local my-class-run-gutter-overlays nil
      "Overlays placed by `my-class-run-gutter-refresh'."))

  (defun my-junit-test-gutter-clear ()
    "Remove all test-gutter overlays from the current buffer."
    (mapc #'delete-overlay my-junit-test-gutter-overlays)
    (setq my-junit-test-gutter-overlays nil))

  (defun my-class-run-gutter-clear ()
    "Remove the main-class-gutter overlay from the current buffer."
    (mapc #'delete-overlay my-class-run-gutter-overlays)
    (setq my-class-run-gutter-overlays nil))

  (defun my-dape-gutter-run-clicked (event)
    "Start the dape config recorded on the margin arrow EVENT was clicked on."
    (interactive "e")
    (let* ((posn (event-start event))
           (window (posn-window posn))
           (pos (posn-point posn)))
      (with-selected-window window
        (goto-char pos)
        ;; The gutter arrows are zero-length overlays -- `overlays-at'
        ;; explicitly excludes those, so `overlays-in' is required here.
        (if-let* ((config (seq-some (lambda (ov) (overlay-get ov 'my-dape-gutter-config))
                                    (overlays-in pos pos))))
            (progn
              ;; `dape-restart' falls back to replaying `(car dape-history)'
              ;; once a run's one-shot JVM has already exited -- but that
              ;; history is only ever populated by `dape''s own interactive
              ;; minibuffer read, never by this direct, non-interactive
              ;; call. Without pushing here, restart would keep replaying
              ;; whichever config was last run *interactively* (possibly
              ;; stale, and possibly the wrong kind -- e.g. a single test
              ;; method's config when the whole-class arrow was just
              ;; clicked) instead of the one actually just started.
              (push (symbol-name config) dape-history)
              (dape (dape--config-eval config nil)))
          (user-error "No runnable dape config at point")))))

  (defun my-dape--gutter-ensure-margin ()
    "Widen the left margin (never shrink it) to fit the gutter arrows.
  Leaves room for flymake's own indicator (a fixed width of 2, set
					     above) plus ours."
    (setq left-margin-width (max (or left-margin-width 0) 2))
    (dolist (win (get-buffer-window-list nil nil t))
      (set-window-margins win left-margin-width (cdr (window-margins win)))))

  (defun my-dape--gutter-arrow-overlay (pos help-echo config)
    "Build a right-justified green arrow overlay at POS running CONFIG."
    (let* ((arrow (concat (make-string (max 0 (1- left-margin-width)) ?\s) "▶"))
           (ov (make-overlay pos pos)))
      (overlay-put
       ov 'before-string
       (propertize
        " " 'display
        `((margin left-margin)
          ,(propertize arrow 'face 'my-dape-run-gutter-face
                       'mouse-face 'highlight
                       'help-echo help-echo))))
      (overlay-put ov 'my-dape-gutter-config config)
      ov))

  (defun my-junit-test-gutter-refresh ()
    "Mark every jdtls-discovered JUnit test method with a clickable
  green arrow in the left margin."
    (interactive)
    (my-junit-test-gutter-clear)
    (when (and (featurep 'eglot) (eglot-current-server) (dape-java-jdtls-support-p))
      (dape-java-junit-fetch-items-async
       (eglot-current-server) (eglot-path-to-uri (buffer-file-name))
       (lambda (items)
         (my-junit-test-gutter-clear)
         (my-dape--gutter-ensure-margin)
         (seq-doseq (it items)
           (when (eql (dape-java-junit-item-testlevel it) 6)
             (let ((pos (save-excursion
                          (goto-char (point-min))
                          (forward-line (dape-java-junit-item-line it))
                          (point))))
               (push (my-dape--gutter-arrow-overlay pos "mouse-1: debug this test" 'jdtls-junit-method)
                     my-junit-test-gutter-overlays))))))))

  (defun my-class-run-gutter-refresh ()
    "Mark the buffer's JUnit test class declaration with a clickable
  green arrow in the left margin that runs every test in the file, if
  jdtls-discovered any runnable test method in it.

  Deliberately not gated on jdtls's own \"is this class runnable\"
  determination (`vscode.java.resolveMainClass') -- that's known to
  get it wrong. The presence of a JUnit test method is already
  report via the same codelens query used for the method-level
  arrows is a more reliable signal."
    (interactive)
    (my-class-run-gutter-clear)
    (when (and (featurep 'eglot) (eglot-current-server) (dape-java-jdtls-support-p))
      (dape-java-junit-fetch-items-async
       (eglot-current-server) (eglot-path-to-uri (buffer-file-name))
       (lambda (items)
         (my-class-run-gutter-clear)
         (let ((class-item (and (seq-some (lambda (it) (eql (dape-java-junit-item-testlevel it) 6)) items)
                                (seq-find (lambda (it) (eql (dape-java-junit-item-testlevel it) 5)) items))))
           (when class-item
             (my-dape--gutter-ensure-margin)
             (let ((pos (save-excursion
                          (goto-char (point-min))
                          (forward-line (dape-java-junit-item-line class-item))
                          (point))))
               (push (my-dape--gutter-arrow-overlay pos "mouse-1: run all tests in this file" 'jdtls-junit)
                     my-class-run-gutter-overlays))))))))

  (defun my-dape--junit-gutter-refresh-when-ready (buf &optional delay)
    "Refresh both JUnit gutters in BUF once jdtls is actually capable,
  retrying with the same gradually increasing, never-ending backoff as
  `dape-java-junit-fetch-items-async' if it isn't yet."
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (if (and (featurep 'eglot) (eglot-current-server) (dape-java-jdtls-support-p))
            (progn
              (my-junit-test-gutter-refresh)
              (my-class-run-gutter-refresh))
          (let ((delay (or delay dape-java-junit-backoff-initial-delay)))
            (run-with-timer
             delay nil #'my-dape--junit-gutter-refresh-when-ready buf
             (min (* delay dape-java-junit-backoff-factor) dape-java-junit-backoff-max-delay)))))))

  (with-no-warnings
    (define-minor-mode my-dape-run-gutter-mode
      "Show clickable green arrows in the left margin next to every
  jdtls-discovered runnable JUnit test method, and at the test class's
  declaration if any such methods were found."
      :lighter nil
      :keymap (let ((m (make-sparse-keymap)))
                (define-key m [left-margin mouse-1] #'my-dape-gutter-run-clicked)
                m)
      (if my-dape-run-gutter-mode
          (progn
            (add-hook 'after-save-hook #'my-junit-test-gutter-refresh nil t)
            (add-hook 'after-save-hook #'my-class-run-gutter-refresh nil t)
            ;; The mode turns on right at `eglot-managed-mode-hook' time --
            ;; i.e. exactly when a freshly-connected jdtls is most likely still
            ;; busy importing the project and in no position to usefully answer a
            ;; per-file test query yet. So queue delayed gutter refreshes on a
            ;; timer with the backoff behavior.
            (run-with-timer 1.0 nil #'my-dape--junit-gutter-refresh-when-ready (current-buffer)))
        (remove-hook 'after-save-hook #'my-junit-test-gutter-refresh t)
        (remove-hook 'after-save-hook #'my-class-run-gutter-refresh t)
        (my-junit-test-gutter-clear)
        (my-class-run-gutter-clear))))

  (add-hook 'eglot-managed-mode-hook
            (lambda ()
              (my-dape-run-gutter-mode
               (if (and eglot--managed-mode (derived-mode-p 'java-mode 'java-ts-mode))
                   1 -1)))))

;; Left-margin arrows next to every `ert-deftest' in elisp buffers --
;; clicking one evaluates that test's definition (so unsaved edits are
;; picked up) and runs it with `ert'. Same margin sharing and mouse-1
;; dispatch approach as the dape JUnit arrows above.
(defface my-ert-run-gutter-face
  '((t :inherit success))
  "Face for the clickable ert-test margin arrows.")

(defvar-local my-ert-gutter-overlays nil
  "Overlays placed by `my-ert-gutter-refresh'.")

(defvar-local my-ert-gutter-margin-set nil
  "Non-nil when the gutter widened this buffer's left margin itself.")

(defun my-ert-gutter--set-margin (width)
  "Set the current buffer's left margin to WIDTH, including its windows."
  (setq left-margin-width width)
  (dolist (win (get-buffer-window-list nil nil t))
    (set-window-margins win width (cdr (window-margins win)))))

(defun my-ert-gutter-clear ()
  "Remove all ert-test gutter overlays, and the margin we added, from the buffer."
  (mapc #'delete-overlay my-ert-gutter-overlays)
  (setq my-ert-gutter-overlays nil)
  (when my-ert-gutter-margin-set
    (setq my-ert-gutter-margin-set nil)
    (my-ert-gutter--set-margin 0)))

(defun my-ert-gutter--find-tests ()
  "Return a list of (NAME . LINE-START) for each `ert-deftest' in the buffer."
  (let (tests)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward "^(ert-deftest[ \t]+\\(\\(?:\\sw\\|\\s_\\)+\\)" nil t)
          (push (cons (intern (match-string-no-properties 1))
                      (line-beginning-position))
                tests))))
    (nreverse tests)))

(defun my-ert-gutter-refresh ()
  "Mark every `ert-deftest' in the buffer with a clickable margin arrow.
The left margin is only opened up when the buffer has at least one test."
  (interactive)
  (my-ert-gutter-clear)
  (when-let* ((tests (my-ert-gutter--find-tests)))
    (when (< (or left-margin-width 0) 2)
      (setq my-ert-gutter-margin-set t)
      (my-ert-gutter--set-margin 2))
    (let ((arrow (concat (make-string (max 0 (1- left-margin-width)) ?\s) "▶")))
      (pcase-dolist (`(,name . ,pos) tests)
        (let ((ov (make-overlay pos pos)))
          (overlay-put
           ov 'before-string
           (propertize
            " " 'display
            `((margin left-margin)
              ,(propertize arrow 'face 'my-ert-run-gutter-face
                           'mouse-face 'highlight
                           'help-echo "mouse-1: run this ert test"))))
          (overlay-put ov 'my-ert-gutter-test name)
          (push ov my-ert-gutter-overlays))))))

(defun my-ert-gutter-run-clicked (event)
  "Evaluate and run the `ert-deftest' whose margin arrow EVENT was clicked on."
  (interactive "e")
  (let* ((posn (event-start event))
         (pos (posn-point posn)))
    (with-selected-window (posn-window posn)
      (goto-char pos)
      ;; Zero-length overlays are excluded by `overlays-at'.
      (if-let* ((name (seq-some (lambda (ov) (overlay-get ov 'my-ert-gutter-test))
                                (overlays-in pos pos))))
          (progn
            (require 'ert)
            (save-excursion
              (end-of-line)
              (eval-defun nil))
            (ert name))
        (user-error "No ert test at point")))))

(define-minor-mode my-ert-run-gutter-mode
  "Show clickable arrows in the left margin next to each `ert-deftest'."
  :lighter nil
  :keymap (let ((m (make-sparse-keymap)))
            (define-key m [left-margin mouse-1] #'my-ert-gutter-run-clicked)
            m)
  (if my-ert-run-gutter-mode
      (progn
        (add-hook 'after-save-hook #'my-ert-gutter-refresh nil t)
        (my-ert-gutter-refresh))
    (remove-hook 'after-save-hook #'my-ert-gutter-refresh t)
    (my-ert-gutter-clear)))

(add-hook 'emacs-lisp-mode-hook #'my-ert-run-gutter-mode)

;; In process - a treesitter mechanism to find test annotations instead.
(defun my-get-test-annotations ()
  "Get all @Test marker_annotation nodes inside methods of a class."
  (interactive)
  (let* ((query (treesit-query-compile
                 'java
                 '((class_declaration
                    body: (class_body
                           (method_declaration
                            (modifiers (marker_annotation name: (identifier) @annotation-name))
                            (:equal "Test" @annotation-name)))))))
         (nodes (treesit-query-capture (treesit-buffer-root-node) query)))
    (mapcar #'cdr nodes)))

;;;; flymake

;; I don't want flymake info notes about 2 spaces after a period
(setq sentence-end-double-space nil)

;; Flymake byte-compiles in a bare `emacs -Q' process that can't see elpaca's packages, so every
;; package needs a manual declaration. Hand it the lisp directory and elpaca's build directories.
(setq elisp-flymake-byte-compile-load-path
      (append '("./")
              (list (expand-file-name "lisp" user-emacs-directory))
              (when (file-directory-p elpaca-builds-directory)
                (seq-filter #'file-directory-p
                            (directory-files elpaca-builds-directory t "\\`[^.]")))))

;; The same bare process also expands every `use-package' form with `:ensure t' through package.el
;; (elpaca-use-package isn't there), which refreshes the archives and tries to install each package
;; over the network. That can take minutes, during which flymake just sits "running" with no
;; diagnostics. Turn the ensure step into a no-op in that process only.
(define-advice elisp-flymake-byte-compile (:around (fn &rest args) my-no-package-install)
  "Make the byte-compile subprocess skip `use-package' package installation."
  (let ((make-process (symbol-function 'make-process)))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest plist)
                 (let ((cmd (plist-get plist :command)))
                   ;; CMD is (EXECUTABLE "-Q" "--batch" ...); add our --eval after --batch.
                   (apply make-process
                          (plist-put (copy-sequence plist) :command
                                     (append (seq-take cmd 3)
                                             (list "--eval"
                                                   "(with-eval-after-load 'use-package-ensure (setq use-package-ensure-function #'ignore))")
                                             (nthcdr 3 cmd))))))))
      (apply fn args))))

;; The byte-compile backend refuses to run in untrusted buffers (see `trusted-content'). Rather
;; than just failing, offer to trust the file's directory the first time it's checked.
(defvar-local my-trust-declined nil
  "Non-nil once the user declined to trust this buffer's directory.")

(define-advice elisp-flymake-byte-compile (:around (fn &rest args) my-ask-trust)
  "Offer to add the current directory to `trusted-content' before running FN."
  (when (and (not (trusted-content-p))
             (not my-trust-declined)
             buffer-file-name
             (not (eq trusted-content :all)))
    (let ((dir (abbreviate-file-name
                (file-name-as-directory
                 (file-name-directory buffer-file-name)))))
      (if (y-or-n-p (format "Trust %s for flymake/macro expansion? " dir))
          (progn
            (add-to-list 'trusted-content dir)
            (when (y-or-n-p "Save permanently? ")
              (customize-save-variable 'trusted-content trusted-content)))
        (setq my-trust-declined t))))
  (apply fn args))

;; Dock the diagnostics list as a bottom "problems panel" instead of
;; letting it split whatever window happens to be current.
(add-to-list 'display-buffer-alist
             '("\\`\\*Flymake diagnostics for"
               (display-buffer-reuse-window display-buffer-in-side-window)
               (side . bottom)
               (slot . 0)
               (window-height . 0.25)
               (dedicated . t)))

;; Keep the default placement but dedicate the window, so `q' (special-mode's
;; `quit-window', which kills per `quit-window-kill-buffer') also deletes it
;; rather than showing some other buffer in it.
(add-to-list 'display-buffer-alist
             '("\\`\\*Warnings\\*\\'" nil (dedicated . t)))

;; [mode-line mouse-1] is globally bound to `mouse-select-window' (see
;; mouse.el), so clicking the flymake diagnostics window's mode-line
;; just focuses it instead of closing it. Override that specifically
;; for this mode.
(defun flymake-buffer-quit (event)
  "Handle an EVENT for the flymake diagnostics window.
The only action we do is close on click."
  (interactive "e")
  (quit-window nil (posn-window (event-start event))))

(defvar-keymap my-flymake-buffer-id-keymap
  "<mode-line> <mouse-1>" #'flymake-buffer-quit)

(add-hook 'flymake-diagnostics-buffer-mode-hook
          (lambda ()
            (setq-local mode-line-buffer-identification-keymap
                        my-flymake-buffer-id-keymap)))

;; Right-click quick fixes in the diagnostics window for checkdoc's
;; "Second line should not have indentation" note.
(defun my-flymake--second-line-p (diag)
  "Return non-nil if DIAG is the second-line-indentation note."
  (and diag
       (string-match-p "Second line should not have indentation"
                       (flymake-diagnostic-text diag))))

(defun my-flymake--strip-indentation (diag)
  "Delete the leading whitespace of the line DIAG points at.
Return non-nil if anything was deleted."
  (with-current-buffer (flymake-diagnostic-buffer diag)
    (save-excursion
      (goto-char (flymake-diagnostic-beg diag))
      (forward-line 0)
      (let ((start (point)))
        (skip-chars-forward " \t")
        (when (> (point) start)
          (delete-region start (point))
          t)))))

(defun my-flymake--second-line-diags (buffer)
  "Return BUFFER's second-line diagnostics, last in the buffer first."
  (with-current-buffer buffer
    (sort (seq-filter #'my-flymake--second-line-p (flymake-diagnostics))
          (lambda (a b) (> (flymake-diagnostic-beg a) (flymake-diagnostic-beg b))))))

(defun my-flymake-fix-all-second-line (buffer)
  "Remove the docstring indentation on every flagged line of BUFFER."
  (let ((fixed 0))
    (with-current-buffer buffer
      (undo-boundary)
      (dolist (diag (my-flymake--second-line-diags buffer))
        (when (my-flymake--strip-indentation diag)
          (cl-incf fixed)))
      (undo-boundary))
    (message "Fixed %d docstring line%s" fixed (if (= fixed 1) "" "s"))))

(defun my-flymake-context-menu (menu click)
  "Add the docstring quick fixes to MENU for a CLICK in a diagnostics buffer."
  (when-let* ((window (posn-window (event-start click)))
              ((window-live-p window)))
    (with-current-buffer (window-buffer window)
      (when (and (derived-mode-p 'flymake-diagnostics-buffer-mode)
                 (buffer-live-p flymake--diagnostics-buffer-source))
        (let* ((source flymake--diagnostics-buffer-source)
               (pos (posn-point (event-start click)))
               (id (and pos (tabulated-list-get-id pos)))
               (diag (and id (plist-get id :diagnostic)))
               (count (length (my-flymake--second-line-diags source))))
          (when (or (my-flymake--second-line-p diag) (> count 0))
            (define-key-after menu [my-flymake-separator] '(menu-item "--"))
            (when (my-flymake--second-line-p diag)
              (define-key-after menu [my-flymake-fix-one]
                `(menu-item "Fix: remove docstring indentation"
                            ,(lambda () (interactive) (my-flymake--strip-indentation diag))
                            :help "Strip the indentation from this docstring line")))
            (when (> count 0)
              (define-key-after menu [my-flymake-fix-all]
                `(menu-item ,(format "Fix all %d in buffer" count)
                            ,(lambda () (interactive) (my-flymake-fix-all-second-line source))
                            :help "Strip the indentation from every flagged docstring line"))))))))
  menu)

(add-hook 'context-menu-functions #'my-flymake-context-menu 60)

;; Save space by not showing zero warn/error counter in the mode line
(setq flymake-suppress-zero-counters t)

;; Flymake equivalent of flycheck's `flycheck-verify-setup'.
(define-derived-mode my-flymake-diagnostics-mode help-mode "Flymake verification"
  "Major mode to display `my-flymake-diagnostics' results."
  (setq buffer-read-only nil))

(define-button-type 'my-flymake-button
  'follow-link t
  'face 'link
  'action (lambda (button)
            (apply (button-get button 'my-action) (button-get button 'my-data))
            (revert-buffer)))

(defun my-flymake--backends ()
  "Return the backends `flymake-diagnostic-functions' uses in this buffer.
A t entry stands for the global value."
  (let (backends)
    (dolist (b flymake-diagnostic-functions)
      (if (eq b t)
          (dolist (g (default-value 'flymake-diagnostic-functions))
            (push g backends))
        (push b backends)))
    (nreverse (delete-dups backends))))

(defun my-flymake--backend-report (backend)
  "Return a list of (LABEL MESSAGE FACE) describing BACKEND in this buffer."
  (let* ((state (and flymake--state (gethash backend flymake--state)))
         (diags (and state (flymake--state-diags state)))
         (results
          (list (list "function"
                      (if (fboundp backend) "defined" "not defined")
                      (if (fboundp backend) 'success 'error)))))
    (push
     (cond
      ((not state)
       (list "state"
             (if flymake-mode "not started yet" "not started (Flymake Mode is off)")
             'warning))
      ((flymake--state-disabled state)
       (list "state" (format "disabled: %s" (flymake--state-disabled state))
             '(bold error)))
      ((flymake--state-running state) (list "state" "running" 'success))
      ((flymake--state-reported-p state) (list "state" "idle, has reported" 'success))
      (t (list "state" "idle, has not reported" 'warning)))
     results)
    (when (and state (flymake--state-reported-p state)
               (not (flymake--state-disabled state)))
      (let ((counts (list (cons :error 0) (cons :warning 0) (cons :note 0))))
        (dolist (d diags)
          (let* ((sev (flymake--severity (flymake-diagnostic-type d)))
                 (key (cond ((>= sev (warning-numeric-level :error)) :error)
                            ((>= sev (warning-numeric-level :warning)) :warning)
                            (t :note))))
            (cl-incf (alist-get key counts))))
        (push (list "diagnostics"
                    (format "%d (%d errors, %d warnings, %d notes)" (length diags)
                            (alist-get :error counts) (alist-get :warning counts)
                            (alist-get :note counts))
                    nil)
              results)))
    (nreverse results)))

(defun my-flymake--princ-backend (backend buffer)
  "Print the status of BACKEND for BUFFER at point in the current buffer."
  (princ "  ")
  (insert-button (symbol-name backend)
                 'type 'help-function 'help-args (list backend))
  (let ((disabled (with-current-buffer buffer
                    (and flymake--state
                         (when-let* ((s (gethash backend flymake--state)))
                           (flymake--state-disabled s))))))
    (when disabled
      (insert (propertize " (disabled) " 'face '(bold error)))
      (insert-text-button "re-enable" 'type 'my-flymake-button
                          'my-action
                          (lambda (buf be)
                            (with-current-buffer buf
                              (remhash be flymake--state)
                              (when flymake-mode (flymake-start))))
                          'my-data (list buffer backend))))
  (princ "\n")
  (let* ((results (with-current-buffer buffer (my-flymake--backend-report backend)))
         (column (+ 8 (seq-max (mapcar (lambda (r) (length (car r))) results)))))
    (dolist (r results)
      (princ "    - ")
      (princ (car r))
      (princ ": ")
      (princ (make-string (max 0 (- column (current-column))) ?\s))
      (insert (if (nth 2 r) (propertize (nth 1 r) 'face (nth 2 r)) (nth 1 r)))
      (princ "\n")))
  (princ "\n"))

(defun my-flymake-diagnostics ()
  "Show the status of Flymake's backends in this buffer.
List the backends in `flymake-diagnostic-functions', whether each is defined,
running, disabled (and why) or has reported, plus global backends this buffer
does not use."
  (interactive)
  (let* ((buffer (current-buffer))
         (backends (my-flymake--backends))
         (unused (seq-difference (default-value 'flymake-diagnostic-functions)
                                 (cons t backends)))
         (orphans (and flymake--state
                       (seq-difference
                        (let (ks) (maphash (lambda (k _) (push k ks)) flymake--state) ks)
                        backends))))
    (with-help-window "*Flymake backends*"
      (with-current-buffer standard-output
        (my-flymake-diagnostics-mode)
        (princ "Flymake backends for buffer ")
        (insert (propertize (buffer-name buffer) 'face 'bold))
        (princ " in ")
        (let ((mode (buffer-local-value 'major-mode buffer)))
          (insert-button (symbol-name mode) 'type 'help-function 'help-args (list mode)))
        (princ ":\n\n")
        (if backends
            (progn
              (princ "Backends that will run in this buffer:\n\n")
              (dolist (b backends) (my-flymake--princ-backend b buffer)))
          (insert (propertize "No Flymake backends in this buffer.\n\n"
                              'face '(bold error))))
        (when unused
          (princ "Global backends not used here (the buffer-local value of \
						     `flymake-diagnostic-functions' lacks `t'):\n\n")
          (dolist (b unused) (my-flymake--princ-backend b buffer)))
        (when orphans
          (princ "Backends with leftover state that are no longer registered:\n\n")
          (dolist (b orphans) (my-flymake--princ-backend b buffer)))
        (princ "Flymake Mode is ")
        (let ((on (buffer-local-value 'flymake-mode buffer)))
          (insert (propertize (if on "enabled" "disabled")
                              'face (if on 'success '(warning bold)))))
        (princ ".  See the ")
        (insert-text-button "log" 'type 'my-flymake-button
                            'my-action #'flymake-switch-to-log-buffer 'my-data nil)
        (princ " for backend messages, or use C-u M-x flymake-start in the \
  buffer to run disabled backends.\n")
        (princ "\n--------------------\n\n")
        (princ (format "Emacs version:    %s\n" emacs-version))
        (princ (format "System:           %s\n" system-configuration))
        (princ (format "Window system:    %S\n" window-system))
        (setq-local revert-buffer-function
                    (lambda (_ignore-auto _noconfirm)
                      (unless (buffer-live-p buffer)
                        (user-error "The verified buffer is gone"))
                      (with-current-buffer buffer (my-flymake-diagnostics))))))))

;; Configure lightbulbs with corresponding diagnostic colors/faces'
;; And place them in the margin rather than the fringe. Pin the margin
;; to a fixed width of 2 (rather than `flymake-autoresize-margins'
;; auto-sizing it to the icon's own width) and right-justify the icon
;; within it, so it lines up with `my-dape-run-gutter-mode''s arrow.
(setq flymake-indicator-type 'margins)
(setq flymake-autoresize-margins nil)
(setq-default left-margin-width 2)
(setq flymake-margin-indicators-string
      `((error   ,(concat " " (nerd-icons-mdicon "nf-md-lightbulb")) compilation-error)
	(warning ,(concat " " (nerd-icons-mdicon "nf-md-lightbulb")) compilation-warning)
	(note    ,(concat " " (nerd-icons-mdicon "nf-md-lightbulb")) compilation-info)))
;; Note: flymake copies these strings into symbol properties when it loads, so
;; this `setq' must run before anything requires flymake (don't `require' it
;; from modeline.el; declare its functions instead).

;;;; elisp

;; Group `use-package` declarations under their own imenu heading.
;; Also extract all the ;;; sections.
;; Turning on flymake in the startup *scratch* buffer loads flymake and costs ~90 ms before the first
;; frame is shown, so it is deferred to idle time there.
(defun my-flymake-enable-elisp ()
  "Enable `flymake-mode', deferred to idle time in the startup *scratch* buffer."
  (if (and (not buffer-file-name) (string= (buffer-name) "*scratch*"))
      (run-with-idle-timer 0.5 nil
                           (lambda (buf)
                             (when (buffer-live-p buf)
                               (with-current-buffer buf (flymake-mode))))
                           (current-buffer))
    (flymake-mode)))
(add-hook 'emacs-lisp-mode-hook #'my-flymake-enable-elisp)
(add-hook 'emacs-lisp-mode-hook
          (lambda ()
	    (setq-local imenu-depth 2)
            (setq-local imenu-create-index-function 'ilist-plus-elisp-index)))

;;;; sh-mode

;; sh-mode only completes if/while/until/for/then as keywords. So merge in some longer ones.
(defvar my-sh-extra-keywords
  '("function" "elif" "else" "case" "esac" "select" "done" "time" "coproc"))

(defun my-sh-keyword-capf ()
  "Complete sh builtins/commands plus `my-sh-extra-keywords'."
  (when-let* ((base (sh-completion-at-point-function)))
    (pcase-let ((`(,beg ,end ,table . ,props) base))
      `(,beg ,end ,(completion-table-merge table my-sh-extra-keywords) ,@props))))

(add-hook 'sh-mode-hook
          (lambda ()
            (setq-local completion-at-point-functions
                        (cons #'my-sh-keyword-capf
                              (remq #'sh-completion-at-point-function
                                    completion-at-point-functions)))))

(my-profile-mark "SQL")
;;; SQL
;; clutch - database access
(use-package clutch
  :ensure t
  :defer t)

;; sql formatting setup for sqlformat-* functions.
(use-package sqlformat
  :defer t
  :ensure t
  :config (setq sqlformat-command 'pgformatter
                sqlformat-args '("-s2" "-g")))


(my-profile-mark "ilist-plus")
;;; ilist-plus
;; Note: C-\ is bound to smart toggle.
;; Load all of my custom imenu extensions.
(use-package ilist-plus
  ;; For local test/dev when turned on.
  ;;  :load-path "~/dev/ilist-plus/"

  :vc (:url "https://github.com/benleis1/ilist-plus")
  ;; A :load-path copy gets no autoloads, so declare the commands here.
  :commands (ilist-plus-mode ilist-plus-toggle)
  ;; Idle load instead of at startup; saves ~16 ms.
  :defer 1
  :init
  (setopt ilist-plus-focus-after-activation nil)
  :config
  (ilist-plus-mode))

;; Render the *Ilist* mode-line with my-modeline; ilist-plus supplies the label.
(with-eval-after-load 'ilist-plus
  (setq ilist-plus-mode-line-format my-modeline-format)
  (add-to-list 'my-modeline-dedicated-label-functions
               '(ilist-plus-major-mode . ilist-plus-mode-line-label)))

;; Don't save/restore frame colors, alpha blending or window-divider widths;
;; otherwise a restored desktop pins the values from when it was saved and
;; overrides the currently loaded theme/config. Applied on restore too, so
;; already-saved desktop files are fixed as well.
(with-eval-after-load 'frameset
  (dolist (param '(background-color foreground-color background-mode
				    border-color cursor-color mouse-color
				    alpha-background ns-background-blur ns-alpha-elements
				    right-divider-width bottom-divider-width))
    (setf (alist-get param frameset-filter-alist) :never)))

;; Persist only the primary frame in the desktop.  Any frame made while another
;; real frame already exists (tear-offs, C-x 5 2, ...) is marked `desktop-dont-save'.
(defun my-desktop-mark-secondary-frame (frame)
  "Mark a FRAME as secondary."
  (when (seq-some (lambda (f)
                    (and (not (eq f frame))
                         ;; framep is t for TTY and the daemon's initial frame; only GUI frames count.
                         (not (eq (framep f) t))
                         (not (frame-parameter f 'desktop-dont-save))))
                  (frame-list))
    (set-frame-parameter frame 'desktop-dont-save t)))
(add-hook 'after-make-frame-functions #'my-desktop-mark-secondary-frame)

;; Give every top-level GUI frame an explicit name: "main" for the first, "frameN" for the rest.
;; The frame name is the window title, so this is what the macOS Window menu and the Buffers >
;; Frames menu list (an unset `frame-title-format' leaves them blank).  Rename with `set-frame-name'.
(defun my-name-frame (frame)
  "Give FRAME a default name unless it already has an explicit one."
  (when (and (display-graphic-p frame)
             (not (frame-parent frame))
             (not (frame-parameter frame 'explicit-name)))
    (let ((names (mapcar (lambda (f) (frame-parameter f 'name))
                         (delq frame (frame-list))))
          (n 2))
      (with-selected-frame frame
        (set-frame-name
         (if (member "main" names)
             (progn (while (member (format "frame%d" n) names) (setq n (1+ n)))
                    (format "frame%d" n))
           "main"))))))
(add-hook 'after-make-frame-functions #'my-name-frame)
;; The startup frame exists before this file loads, so the hook never sees it.
(mapc #'my-name-frame (frame-list))

;; Desktop files saved before this may hold several frames; restore just the first.
(define-advice desktop-restore-frameset (:before () my-primary-only)
  (when (and desktop-saved-frameset (cdr (frameset-states desktop-saved-frameset)))
    (setf (frameset-states desktop-saved-frameset)
          (list (car (frameset-states desktop-saved-frameset))))))

;; Setup file menu to include load/save desktop
;; Note: lookup-key is the way to find existing entry names
(define-key-after
  (lookup-key global-map [menu-bar file])
  [load-desktop]
  '("Load Saved Desktop" . desktop-read)
  'project-open-file)

(define-key-after
  (lookup-key global-map [menu-bar file])
  [save-desktop]
  '("Save Desktop" . desktop-save)
  'write-file)

;; Auto-save the desktop hourly, but only after one has been loaded via desktop-read.
(defvar my-desktop-autosave-timer nil)

(defun my-desktop-autosave ()
  "Wrapper around `#'desktop-save'."
  (when desktop-dirname
    (let ((inhibit-message t))
      (desktop-save desktop-dirname nil t))))

(defun my-desktop-start-autosave ()
  "Set up a periodic timer that saves the desktop."
  (unless (timerp my-desktop-autosave-timer)
    (setq my-desktop-autosave-timer
          (run-with-timer 3600 3600 #'my-desktop-autosave))))

(add-hook 'desktop-after-read-hook #'my-desktop-start-autosave)

(my-profile-mark "Excorporate setup")
;;; Excorporate setup.

;; I've modified this quite a bit to directly generate org files.

(use-package excorporate
  :after org-agenda
  :ensure t
  :defer t
  :init
  (setq excorporate-update-diary nil)
  (setq excorporate-update-org t)
  ;; Configure excorporate to use the a file which I've linked to agenda for daily meetings
  ;; setq excorporate-org-buffer-name "~/org/daily-meetings.org"
  (setq	excorporate-org-persist-buffer t))

;; Track whether we've turned excorporate on or not
(setq my-calendar-init nil)

;; setup a callback to cleanup the diary buffers for use below
(defun my-diary-cleanup ()
  "Cleanup the excorporate diary."
  (when (get-buffer "diary")
    (kill-buffer "diary"))
  (when (get-buffer "diary-excorporate-transient")
    (kill-buffer "diary-excorporate-transient"))
  (when (get-buffer "diary-excorporate-today")
    (kill-buffer "diary-excorporate-today"))
  (org-agenda-maybe-redo)
  (message "Cleaned up diary buffers"))

;; TODO - advice after exco-diary--fix-percent-signs to redo org agenda?
;; We should probably just ignore the diaries in tab-line because we can't tell
;; the difference between diary direct mode vs org-agenda mode
;; this would frankly be better if we directly added into a org-file and brought to front

;; Advice function to run before org-agenda and download the calendar
;; args are unused
;; excorporate uses the fsm (finite-state-machine) to do most operations aysnc
;; Issues: the initial excorporate setup triggers a diary download without a callback to do cleanup
;; The agenda itself loads the diary buffer - we should probably just leave it off the tab-line?
(defun my-agenda-update-diary (&optional _args)
  "Call excorporate to update the diary for today."

  ;; onetime setup
  (if (not my-calendar-init)
      (progn
	(message "excorporate setup starting")
	;; turn off diarying for this call
	(excorporate)
	(message "excorporate setup done")
	(setq my-calendar-init t))

    ;; skip if the file was updated within the last minute
    (message "my diary update started %s" (current-time-string))
    (let* ((time-list (decode-time (current-time)))
	   (day (nth 3 time-list))
	   (month (nth 4 time-list))
	   (year (nth 5 time-list)))
      (exco-org-show-day month day year))))

;; Disable until oauth2 is settled again.
(my-ignore (advice-add 'org-agenda :before #'my-agenda-update-diary))

(my-profile-mark "ediff")
;;; ediff

;; Setup a command line switch gemacs -diff file1 file2
;; for emacsclient a different strategy is needed
;; a bash macro for emacsclient -c -n --eval "(ediff \"$file1\" \"$file2\")"
(defun command-line-diff (_switch)
  "Do an ediff for the current command line arguments."
  (let ((file1 (pop command-line-args-left))
        (file2 (pop command-line-args-left)))
    (ediff file1 file2)))

(add-to-list 'command-switch-alist '("diff" . command-line-diff))

(with-eval-after-load 'ediff
  (defvar my-ediff-buffers '() "Track the buffers being used")
  (defvar my-ediff-bwin-config nil  "Track the initial window configuration")

  ;; Capture window state and turn off my-modeline
  (defun my-ediff-bsh ()
    "Function to be called before any buffers or window setup for
  ediff."
    (setq my-ediff-buffers '())
    (setq my-ediff-bwin-config (current-window-configuration))
    ;;  (setq my-ediff-linenum-state (bound-and-true-p display-line-number-mode))
    (my-modeline-mode -1))

  ;; Create a mode-line-buffer that prints the filename and contains a
  ;; static hint about the full filename
  (defun simple-mode-line-buffer ()
    (list (propertize
           "%12b"
           'face 'mode-line-buffer-id
           'help-echo
	   (if (buffer-file-name) (buffer-file-name) (buffer-name))
           'mouse-face 'mode-line-highlight
           'local-map mode-line-buffer-identification-keymap)))

  ;; Return buffer state we want to save/restore as a list
  (defun my-get-buffer-state ()
    (list (current-buffer)
	  (bound-and-true-p display-line-numbers-mode)
	  (bound-and-true-p tab-line-mode)))

  ;; Restore back the saved buffer state
  (defun my-restore-buffer-state ( state )
    (let* ((buffer (nth 0 state))
	   (linenums (nth 1 state))
	   (tab-line (nth 2 state)))
      (with-current-buffer buffer
	(progn
	  (message "restoring %s" buffer)
	  (unless linenums (display-line-numbers-mode -1))
	  (if tab-line (tab-line-mode 1))))))

  ;; hook before prep buffers to fixup the mode line hints
  ;; Turn off tab-line, turn on line numbers and record the list of buffers
  (defun my-ediff-prep-buffers ()
    "Function that is called after each buffer to be diff'ed is setup"
    (message "setting mode line %s f: %s" (current-buffer) (buffer-file-name))
    (setq my-ediff-buffers (cons (my-get-buffer-state) my-ediff-buffers))
    (tab-line-mode -1)
    (display-line-numbers-mode 1)
    (setq mode-line-format (simple-mode-line-buffer)))

  ;; Restore back the old states
  (defun my-ediff-qh ()
    "Function to be called when ediff quits."
    (my-modeline-mode 1)
    (dolist (element my-ediff-buffers)
      (my-restore-buffer-state element))
    (when my-ediff-bwin-config
      (set-window-configuration my-ediff-bwin-config)))

  (add-hook 'ediff-before-setup-hook 'my-ediff-bsh)
  (add-hook 'ediff-quit-hook 'my-ediff-qh)
  (add-hook 'ediff-prepare-buffer-hook 'my-ediff-prep-buffers 'append)

  ;; side by side comparison layout
  (setq ediff-split-window-function 'split-window-horizontally)

  ;; Keep the control window in the default frame
  (setq ediff-window-setup-function #'ediff-setup-windows-plain)

  ;; Diff counter + up/down nav buttons prepended before the control
  ;; buffer's help line ("Type ? for help"). ediff centers that line by
  ;; padding it with leading whitespace to (roughly) the window width, so
  ;; inserting our text via before-string just lengthens the line past the
  ;; window width and wraps it, growing the control window by a line. Instead
  ;; we put a 'display overlay over that leading whitespace (the same span
  ;; `ediff-setup-control-buffer' itself skips past via `ediff-whitespace')
  ;; so our text replaces the padding instead of adding to it. Buttons use a
  ;; plain 'keymap' text property (like button.el), not 'local-map' on the
  ;; mode/header line, which needs a [header-line mouse-1]-prefixed binding
  ;; to receive clicks at all.
  ;; Advising ediff-setup-control-buffer and ediff-refresh-mode-lines (rather
  ;; than a fixed list of hooks) keeps the overlay in sync across startup,
  ;; ?-toggled help text, and every diff-position change, without needing to
  ;; enumerate every command that can move ediff-current-difference.
  (with-no-warnings (defvar-local my-ediff-nav-overlay nil))

  (defun my-ediff-nav-button (label command help)
    (propertize label
		'help-echo help
		'mouse-face 'highlight
		'keymap (let ((map (make-sparse-keymap)))
                          (define-key map [mouse-1] command)
                          map)))

  (defun my-ediff-nav-string ()
    (let ((cur ediff-current-difference)
          (total ediff-number-of-differences))
      (concat
       (cond ((< cur 0) (format "_/%d" total))
             ((>= cur total) (format "$/%d" total))
             (t (format "%d/%d" (1+ cur) total)))
       " "
       (my-ediff-nav-button "▲" #'ediff-previous-difference "Previous diff")
       " "
       (my-ediff-nav-button "▼" #'ediff-next-difference "Next diff")
       "  ")))

  (defun my-ediff-install-nav-overlay (&rest _)
    (unless (overlayp my-ediff-nav-overlay)
      (setq my-ediff-nav-overlay (make-overlay (point-min) (point-min))))
    (let ((pad-end (save-excursion
                     (goto-char (point-min))
                     (skip-chars-forward ediff-whitespace)
                     (point))))
      (move-overlay my-ediff-nav-overlay (point-min) pad-end)
      (overlay-put my-ediff-nav-overlay 'display nil)
      (overlay-put my-ediff-nav-overlay 'before-string nil)
      (overlay-put my-ediff-nav-overlay
                   (if (> pad-end (point-min)) 'display 'before-string)
                   (my-ediff-nav-string))))

  (advice-add 'ediff-setup-control-buffer :after #'my-ediff-install-nav-overlay)
  (advice-add 'ediff-refresh-mode-lines :after #'my-ediff-install-nav-overlay)
  )
;; Some GC analytics to see if tuning GC is interesting
;; this is a bit intrusive so I'll turnoff most of the time
(defun gc-notification ()
  "Notification message."
  (message "Garbage Collection occurred"))

(my-ignore (add-hook 'post-gc-hook #'gc-notification))

(my-profile-mark "Completion frameworks")
;;; Completion frameworks.

;; marginalia + vertico + orderless for completions. I'm still deciding about Corfu.
;; this enables a vertical list of completions with context dependent notes in the minibuffer

(use-package vertico
  :ensure t
  :custom
  (vertico-sort-function 'vertico-sort-history-length-alpha)
  :init (vertico-mode 1)
  (setq vertico-preselect 'prompt))

(use-package marginalia
  :ensure t
  :custom
  ;; Pin notes to the window edge; the default `left' puts them after the
  ;; longest candidate, so long buffer names push them off-screen.
  (marginalia-align 'right)
  :init (marginalia-mode 1)
  :config
  ;; elpaca byte-compiles marginalia in a build session where
  ;; `compat--seconds-to-string' transiently looks fboundp, so its compiled
  ;; `compat-call' bakes in a hard call to that name -- but `compat.el'
  ;; deliberately never defines it at runtime on Emacs 31+ (native
  ;; `seconds-to-string' already covers it), so the baked-in call is void.
  ;; MELPA's prebuilt .elc doesn't hit this since it's compiled elsewhere.
  (unless (fboundp 'compat--seconds-to-string)
    (defalias 'compat--seconds-to-string 'seconds-to-string))

  ;; Show whether a ghostel terminal is busy, free, or needs input in place of
  ;; the usual modified/size/mode column.  Busy relies on ghostel's OSC 133
  ;; shell integration; without it every terminal reads as free.
  ;; The file column is truncated from the left, so the label must live in the
  ;; (untruncated) status column.
  (define-advice marginalia--buffer-status (:around (fn buffer) my-ghostel-state)
    (if (eq (buffer-local-value 'major-mode buffer) 'ghostel-mode)
        (let ((state (cond
                      ((buffer-local-value 'my-ghostel-input-needed buffer)
                       '("input needed" . error))
                      ((buffer-local-value 'ghostel--command-running buffer)
                       '("busy" . warning))
                      (t '("free" . success)))))
          (propertize (format "%-12s" (car state)) 'face (cdr state)))
      (funcall fn buffer))))

;; Trying out orderless completion
(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))


;; Turned off while I try out the built in completion framework in emacs 31
(my-ignore (use-package corfu
	     :ensure t
	     ;; `global-corfu-mode' is commented out below, so nothing currently
	     ;; activates corfu and it can be deferred.
	     :defer t
	     :init
	     (global-corfu-mode)
	     ))

(my-profile-mark "Font name completion for customize buffers")
;;; Font name widget in customize face

;; Inline "Set Font..." button next to the Font Family field in
;; customize-face buffers, on the same line like the Value Menu buttons
;; next to Weight/Slant/etc.
;; Uses x-select-font directly (the same dialog menu-set-font uses under the
;; hood)
(declare-function font-face-attributes "font")
(defun my-select-font ()
  "Read a font from the user without changing any frame's font.
Uses the native font dialog via `x-select-font' when available,
  falling back to `mouse-select-font'."
  (if (fboundp 'x-select-font)
      (x-select-font)
    (mouse-select-font)))

(defun my-widget-find-ancestor (widget type)
  "Walk up WIDGET's :parent chain and return the nearest ancestor of TYPE."
  (while (and widget (not (eq (widget-type widget) type)))
    (setq widget (widget-get widget :parent)))
  widget)

(defun my-customize-face-set-font (button &rest _)
  "Customize the font UX in the customize buffers with BUTTON.
Pick a font with `my-select-font' and fill its family, height, weight,
and slant into the enclosing `custom-face-edit' widget's attributes."
  (unless (display-graphic-p)
    (user-error "Selecting a font requires a graphical frame"))
  (let ((edit-widget (my-widget-find-ancestor button 'custom-face-edit)))
    (unless edit-widget
      (user-error "Could not find the face attribute editor"))
    (let ((font (my-select-font)))
      (unless font
        (user-error "No font selected"))
      (let ((attrs (font-face-attributes font))
            (value (copy-sequence (widget-value edit-widget))))
        (dolist (key '(:family :height :weight :slant))
          (when (plist-member attrs key)
            (setq value (plist-put value key (plist-get attrs key)))))
        (widget-value-set edit-widget value)
        (widget-setup)))))

(defun my-face-family-value-create (widget)
  "Render an inline \"Set Font...\" button inside the WIDGET.
Located to the right after the Font Family tag, followed by the normal
editable field."
  (let ((buttons (widget-get widget :buttons)))
    (push (widget-create-child-and-convert
           widget 'push-button
           :tag " Set Font... "
           :help-echo "Pick a font from the system font panel and fill in family/height/weight/slant."
           :action #'my-customize-face-set-font)
          buttons)
    (widget-put widget :buttons buttons))
  (widget-insert " ")
  (widget-field-value-create widget))

;; custom-face-edit's :args is computed once, at cus-edit.el load time, by
;; mapping over custom-face-attributes -- and it embeds the very same list
;; object as each attribute's widget spec (not a copy). So replacing the
;; :family entry's spec (e.g. via setcar) would only repoint
;; custom-face-attributes's own slot, leaving custom-face-edit's
;; already-frozen :args pointing at the old list. Extending that shared
;; list object in place with nconc reaches both.
(let ((spec (cadr (assq :family custom-face-attributes))))
  (when (and spec (not (plist-member spec :value-create)))
    (nconc spec (list :value-create #'my-face-family-value-create))))

(my-profile-mark "Snippets")
;;; Snippets

;; This is currently used in org and markdown mode but I only have it on by
;; default for markdown.
(use-package yasnippet
  :ensure t
  :defer t
  :init
  (add-hook 'markdown-mode-hook #'yas-minor-mode))

;; No key binding for now.
(use-package consult-yasnippet
  :ensure t
  :defer t)

(my-profile-mark "Wikimode")
;;; Wikimode
(use-package wikimode
  :vc (:url "https://github.com/benleis1/wikimode")
  ;; Deferred but wikimode-project-tags is used independently so it's listed
  ;; explicitly here to get an autoload stub too.
  :commands (wikimode-toggle wikimode-project-tags)
  :defer t)

(my-profile-mark "Consult navigation package")
;;;  Consult navigation package

(use-package consult
  :ensure t
  ;; Replace switch-buffers with consult-buffer.  Binding through :bind autoloads consult on first use instead of
  ;; loading it (~10 ms) at startup.
  :bind ("C-x b" . consult-buffer)
  :init
  ;; Route xref (e.g. eglot's jump-to-definition/references in Java) through
  ;; consult's UI instead of the default *xref* buffer.
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :config
  ;; live preview when M-. is pressed rather than automatically since it easily
  ;; splits the window
  (setq consult-preview-key "M-.")

  ;; Ghostel terminals get their own section in `consult-buffer' (narrow with
  ;; "t SPC") instead of mixing with ordinary buffers.  The main buffer source
  ;; hides them via `consult-buffer-filter'; this source opts out of that
  ;; filter with :filter nil.
  (add-to-list 'consult-buffer-filter "\\`\\*ghostel")
  (defvar my-consult-source-ghostel
    `(:name "Terminal"
	    :narrow ?t
	    :category buffer
	    :face consult-buffer
	    :history buffer-name-history
	    :state ,#'consult--buffer-state
	    :items ,(lambda ()
                      (consult--buffer-query :mode 'ghostel-mode :filter nil
					     :sort 'visibility :as #'consult--buffer-pair))))
  (unless (memq 'my-consult-source-ghostel consult-buffer-sources)
    (setq consult-buffer-sources
          (cl-loop for src in consult-buffer-sources
                   collect src
                   when (eq src 'consult-source-buffer)
                   collect 'my-consult-source-ghostel))))

(my-profile-mark "temptemp - try out new builtin completion")
;;; Configure builtin completion code in emacs 31.

(when (> emacs-major-version 30)
  (use-package completion-preview
    :ensure nil
    ;; Idle load instead of :demand; saves ~10 ms of startup.
    :defer 1
    :bind
    ( :map completion-preview-active-mode-map
      ("M-i" . completion-preview-insert-word)
      ("M-n" . completion-preview-next-candidate)
      ("M-p" . completion-preview-prev-candidate)
      ("M-RET" . completion-preview-insert)
      ;; With TAB we effectively defer to the *Completions* buffer to
      ;; show more completion candidates at once.
      ("<tab>" . completion-preview-complete))
    :config
    (setq completion-preview-minimum-symbol-length 4)
    (with-eval-after-load 'org
      (add-to-list 'completion-preview-commands #'org-self-insert-command))
    (global-completion-preview-mode 1)))

;;; ERC
(defun my-erc-return ()
  "Jump to the input line if point is above it, else send the line."
  (interactive)
  (if (< (point) (marker-position erc-input-marker))
      (progn (goto-char (point-max))
             (recenter -1))
    (erc-send-current-line)))

(use-package erc
  :ensure nil
  :defer t
  :bind ( :map erc-mode-map
          ("RET" . my-erc-return))
  :config

  ;; Suppressed message types.
  (setq erc-track-exclude-types '("JOIN" "PART" "QUIT" "NICK" "MODE"))
  (setq erc-hide-list '("JOIN" "PART" "QUIT")))

(my-profile-mark "config diagnostics")
;;; Config diagnostics
;; These are separate from here to make them easier to call independently.
(require 'config-diagnostics)

(my-profile-mark "menu config")
;;; Menu bar reorganization
;; Deferred until elpaca has activated every queued package, so optional packages (consult,
;; ghostel) are `fboundp' when `my-menu-config' checks for them.
(require 'menu-config)
(add-hook 'elpaca-after-init-hook #'my-menu-config)

;; Layer turbo-menus on of that.
(defun my-menu-open ()
  "Popup the menu."
  (interactive)
  (require 'turbo-menus)
  (turbo-menus-open))

(global-set-key (kbd "C-c m") 'my-menu-open)

(my-profile-mark "figlet")
;;; Figlet
(defun my-figlet-fonts ()
  "Return a list of installed FIGlet font names."
  (let* ((font-dir (string-trim (shell-command-to-string "figlet -I2")))
         (files (when (file-directory-p font-dir)
                  (directory-files font-dir nil "\\.flf\\'"))))
    (mapcar #'file-name-sans-extension files)))

(defun my-figlet-insert (text font)
  "Insert TEXT rendered with FIGlet using FONT."
  (interactive
   (list (read-string "FIGlet text: ")
         (completing-read "FIGlet font: " (my-figlet-fonts) nil t)))
  (let ((args (if (string-empty-p font)
                  (list text)
                (list "-f" font text))))
    (apply #'call-process "figlet" nil (current-buffer) nil args)))

;;; weather dashboard
(use-package weather-dash
  :ensure nil
  :commands my-weather
  :init
  (define-key-after (lookup-key global-map [menu-bar tools]) [my-weather]
    '(menu-item "Weather Dashboard" my-weather
                :help "Current conditions and weather history")
    t))

(my-profile-mark "Local.el loading")
;;; Local.el loading
(when (file-exists-p (locate-user-emacs-file "lisp/local.el"))
  (load "local"))

(my-profile-mark "GC tuning")
;;; GC tuning

;; Adaptive GC pacing: keep `gc-cons-threshold' high while editing and only
;; collect when Emacs goes idle, instead of paying GC pauses during normal
;; typing. Picks up where early-init.el's startup-only threshold bump leaves
;; off.
(use-package gcmh
  :ensure t
  :init
  (setq gcmh-high-cons-threshold (* 32 1024 1024))
  (gcmh-mode 1))

;; Make sure every package above has finished installing/activating before
;; init is considered done, rather than leaving elpaca's queue to finish in
;; the background after the first frame appears. This makes the behavior
;; deterministic after init completes.
(my-profile-mark "elpaca-wait 3 (rest of init)")
(elpaca-wait)

(provide 'init)
;;; init.el ends here
