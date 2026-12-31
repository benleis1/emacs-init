;;; menu-config.el --- Menu bar reorganization, adapted from anju -*- lexical-binding: t -*-

;; ```
;;                                                    __ _
;;  _ __ ___   ___ _ __  _   _        ___ ___  _ __  / _(_) __ _
;; | '_ ` _ \ / _ \ '_ \| | | |_____ / __/ _ \| '_ \| |_| |/ _` |
;; | | | | | |  __/ | | | |_| |_____| (_| (_) | | | |  _| | (_| |
;; |_| |_| |_|\___|_| |_|\__,_|      \___\___/|_| |_|_| |_|\__, |
;;                                                         |___/
;; ```

;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Reorganizes seven parts of the menu bar, motivated by the principles from kickingvegas/anju:
;;
;; * File: drops Visit New File, Insert File and Recover Crashed Session, makes Open File… (always
;;   the minibuffer, never the GUI dialog) the top entry, and replaces the recentf Open Recent
;;   submenu with a consult-recent-file entry.
;; * Windows: renames Buffers to Windows and orders it windows, buffers, frames, text size, taking
;;   the window and frame commands out of File, dropping the tab commands and the buffer list, and
;;   using consult-buffer for Switch to Buffer.
;; * Help: replaced wholesale with a short menu (manual in a new frame, documentation search,
;;   describe commands, tutorial, bug report) rather than patched entry by entry.
;; * Edit: adds Duplicate, Select and Delete submenus and Word Count, drops Execute Command, and
;;   points file search at consult-ripgrep.
;; * Transform: a new menu after Edit that groups Rectangle, Transpose, Whitespace, Lines and Case
;;   submenus with Align Regexp, Indent Region and Comment/Uncomment.  Unlike Text, which exists
;;   only in `text-mode' buffers, it is global, so these commands stay available when editing code.
;; * Text: replaces the flat centering items with Center and Fill submenus (`text-mode' buffers only).
;; * Tools: removes Games, mail, news, web browsing, encryption, spell checking, EDE and Semantic
;;   entries, replaces Grep and project search with consult-ripgrep, and adds Find All
;;   Occurrences (consult-line, or occur without it), a Registers submenu and a ghostel terminal
;;   entry.
;;
;; # Screenshots
;;
;; <table>
;; <tr>
;; <td valign="top">
;; <img src="../images/filemenu.png" width="100%" />
;; </td>
;; <td valign="top">
;; <img src="../images/editmenu.png" width="100%" />
;; </td>
;; <td valign="top">
;; <img src="../images/transformmenu.png" width="100%" />
;; </td>
;; <td valign="top">
;; <img src="../images/windowsmenu.png" width="100%" />
;; </td>
;; <td valign="top">
;; <img src="../images/toolsmenu.png" width="100%" />
;; </td>
;; <td valign="top">
;; <img src="../images/helpmenu.png" width="100%" />
;; </td>
;; </tr>
;; </table>
;;
;; # Requirements
;; Requires Emacs 29.1 or later (`duplicate-dwim', `undelete-frame-mode', `project-list-buffers').
;; Developed and tested on Emacs 31; the stock menu keys it edits are checked by
;; menu-config-tests.el.
;;
;; consult and ghostel are optional.  Each replacement is applied only if its command is `fboundp'
;; when `my-menu-config' runs (so load them first), and otherwise the stock entry is left alone:
;;
;; * `consult-recent-file' missing: the stock Open Recent submenu stays.
;; * `consult-buffer' missing: Switch to Buffer uses `switch-to-buffer'.
;; * `consult-ripgrep' missing: Search in Files, Grep and project search stay stock.
;; * `consult-info' missing: the Help menu's manual search entry is hidden.
;; * `ghostel' missing: no terminal entry is added (the stock Shell Commands submenu remains).
;;
;; Each piece is a separate function so it can be disabled by not calling it.  `my-menu-config'
;; applies all of them and is called once from init.el.

;;; Code:

(require 'easymenu)
(require 'text-mode)

(defun my-menu--command-in-new-frame (command &optional arg)
  "Run COMMAND in a newly created frame.
If ARG is non-nil, call COMMAND with ARG as its single argument;
otherwise call it interactively."
  (select-frame-set-input-focus (make-frame))
  (if arg
      (funcall command arg)
    (call-interactively command)))

(defun my-menu-emacs-manual-in-new-frame ()
  "Show the Emacs manual in a new frame."
  (interactive)
  (my-menu--command-in-new-frame #'info-display-manual "emacs")
  (tab-line-mode -1))

;;; Help

(defvar consult-preview-key)
(declare-function consult-info "consult-info")

(defun my-menu-consult-info-emacs-elisp ()
  "Search the Emacs and Elisp manuals with live previews."
  (interactive)
  ;; Load first, or consult's deferred config resets the key mid-command.
  (require 'consult)
  (let ((consult-preview-key 'any))
    (consult-info "emacs" "elisp")))

(easy-menu-define my-help-menu nil
  "Replacement for the stock Help menu."
  '("Help"
    ["Open the Emacs Manual" my-menu-emacs-manual-in-new-frame
     :help "Show the Emacs manual in a new frame"]
    ["Search Emacs and Elisp Manuals…" my-menu-consult-info-emacs-elisp
     :visible (fboundp 'consult-info)
     :help "Full text search of both manuals with live previews"]
    ("Extended Search"
     ["Emacs Terminology" search-emacs-glossary
      :help "Display the Glossary section of the Emacs manual"]
     ["Look Up Subject in User Manual…" emacs-index-search
      :help "Find description of a subject in Emacs User manual"]
     ["Look Up Subject in Elisp Manual…" elisp-index-search
      :help "Find description of a subject in Emacs Lisp manual"]
     ["Look Up Key in User Manual…" Info-goto-emacs-key-command-node
      :help "Display manual section that describes a key"]
     ["Look Up Command in User Manual…" Info-goto-emacs-command-node
      :help "Display manual section that describes a command"]
     ["Look Up Symbol in Manual…" info-lookup-symbol
      :help "Display manual section that describes a symbol"]
     "--"
     ["Find Commands by Name…" apropos-command
      :help "Find commands whose names match a regexp"]
     ["Find Options by Name…" apropos-user-option
      :help "Find user options whose names match a regexp"]
     ["Find Options by Value…" apropos-value
      :help "Find variables whose values match a regexp"]
     ["Find Any Object by Name…" apropos
      :help "Find symbols of any kind whose names match a regexp"]
     ["Search Documentation Strings…" apropos-documentation
      :help "Find functions and variables whose doc strings match a regexp"])
    ("Describe"
     ["Describe Buffer Modes" describe-mode
      :help "Describe this buffer's major and minor mode"]
     ["Describe Key or Mouse Operation…" describe-key
      :help "Display documentation of command bound to a key, a click, or a menu item"]
     ["Function Group Overview…" shortdoc-display-group
      :help "Display a function overview for a specific topic"]
     ["Describe Command…" describe-command :help "Display documentation of command"]
     ["Describe Function…" describe-function :help "Display documentation of function/command"]
     ["Describe Variable…" describe-variable :help "Display documentation of variable/option"]
     ["Describe Face…" describe-face :help "Display the properties of a face"]
     ["Describe Package…" describe-package :help "Display documentation of a Lisp package"]
     ["Describe Display Table" describe-current-display-table
      :help "Describe the current display table"]
     ["Show Recent Inputs" view-lossage
      :help "Display last few input events and the commands they ran"]
     ["List Key Bindings" describe-bindings
      :help "Display all current key bindings (keyboard shortcuts)"]
     "--"
     ["Describe Language Environment…" describe-language-environment
      :help "Describe a language environment"]
     ["Describe Input Method…" describe-input-method
      :help "Keyboard layout for specific input method"]
     ["Describe Coding System…" describe-coding-system]
     ["Describe Coding System (Briefly)" describe-current-coding-system-briefly]
     ["Show All of Mule Status" mule-diag
      :help "Display multilingual environment settings"])
    ["Search Built-in Packages" finder-by-keyword
     :help "Find built-in packages and features by keyword"]
    "--"
    ("More Info"
     ["Emacs FAQ" view-emacs-FAQ :help "View the Emacs FAQ"]
     ["Emacs News" view-emacs-news :help "View news about this Emacs release"]
     ["Emacs Known Problems" view-emacs-problems :help "View known problems of this Emacs"]
     ["Library Commentary…" finder-commentary
      :help "Show the commentary of an Emacs Lisp library"])
    ["Emacs Tutorial" help-with-tutorial :help "Learn how to use Emacs"]
    ["Send Bug Report…" report-emacs-bug :help "Send an Emacs bug report"]
    "--"
    ["About Emacs" about-emacs
     :help "Display version number, copyright info, and basic help"]))

(defun my-menu-reconfigure-help ()
  "Replace the contents of the stock Help menu with `'#my-help-menu'.
The keymap `menu-bar-help-menu' is modified in place, so packages that
add entries to it still reach the visible menu."
  (setcdr menu-bar-help-menu (cdr my-help-menu)))

;;; Edit

(easy-menu-define my-rectangle-menu nil
  "Rectangle submenu of the Transform menu."
  '("Rectangle"
    ["Cut" kill-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Kill the rectangle"]
    ["Copy" copy-rectangle-as-kill :enable (use-region-p)
     :help "Copy the rectangle to the kill ring"]
    ["Paste" yank-rectangle :enable (not buffer-read-only)
     :help "Yank the last killed rectangle at point"]
    ["Delete" delete-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Delete the rectangle without saving it"]
    "--"
    ["Replace…" string-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Replace each line of the rectangle with a string"]
    ["Insert…" string-insert-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Insert a string on each line of the rectangle"]
    ["Number" rectangle-number-lines :enable (and (use-region-p) (not buffer-read-only))
     :help "Number the lines of the rectangle"]
    ["Fill with Spaces" clear-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Replace the rectangle with spaces"]
    ["Insert Blank Space" open-rectangle :enable (and (use-region-p) (not buffer-read-only))
     :help "Blank the rectangle, shifting text right"]
    ["Delete Leading Spaces" delete-whitespace-rectangle
     :enable (and (use-region-p) (not buffer-read-only))
     :help "Delete whitespace in each line of the rectangle"]))

(easy-menu-define my-edit-copy-register-menu nil
  "Copy to Register submenu of the Edit menu."
  '("Copy to Register"
    ["Copy Region…" copy-to-register :enable (use-region-p)
     :help "Save the region in a register"]
    ["Append Region…" append-to-register :enable (use-region-p)
     :help "Append the region to the text in a register"]
    ["Prepend Region…" prepend-to-register :enable (use-region-p)
     :help "Prepend the region to the text in a register"]
    ["Copy Rectangle…" copy-rectangle-to-register :enable (use-region-p)
     :help "Save the rectangle in a register"]))

(easy-menu-define my-registers-menu nil
  "Registers submenu of the Tools menu."
  '("Registers"
    ["Store Number in Register…" number-to-register :help "Store a number in a register"]
    ["Increment Register…" increment-register
     :help "Add a number to the number in a register, or append the region to its text"]
    "--"
    ["View Register…" view-register :help "Display the contents of a register"]
    ["List Registers" list-registers :help "Display a list of all nonempty registers"]))

(easy-menu-define my-transpose-menu nil
  "Transpose submenu of the Transform menu."
  '("Transpose"
    :visible (not buffer-read-only)
    ["Characters" transpose-chars :help "Swap the characters around point"]
    ["Words" transpose-words :help "Swap the words around point"]
    ["Lines" transpose-lines :help "Swap the current line with the previous one"]
    ["Sentences" transpose-sentences :help "Swap the sentences around point"]
    ["Paragraphs" transpose-paragraphs :help "Swap the paragraphs around point"]
    ["Regions" transpose-regions :help "Swap two regions of text"]
    ["Balanced Expressions" transpose-sexps :help "Swap the balanced expressions around point"]))

(easy-menu-define my-whitespace-menu nil
  "Whitespace submenu of the Transform menu."
  '("Whitespace"
    :visible (not buffer-read-only)
    ["Join Line" join-line :help "Join this line to the previous one"]
    ["Just One Space" just-one-space :help "Reduce surrounding whitespace to one space"]
    ["Horizontal Space" delete-horizontal-space :help "Delete spaces and tabs around point"]
    "--"
    ["Blank Lines" delete-blank-lines :help "Delete blank lines around point"]
    ["Trailing Whitespace" delete-trailing-whitespace
     :help "Delete trailing whitespace in the buffer or region"]
    ["Whitespace Cleanup" whitespace-cleanup :help "Clean up whitespace problems in the buffer"]))

(easy-menu-define my-lines-menu nil
  "Lines submenu of the Transform menu."
  '("Lines"
    :visible (not buffer-read-only)
    ["Flush Lines…" flush-lines :help "Delete lines containing matches for a regexp"]
    ["Keep Lines…" keep-lines
     :help "Delete all lines except those containing matches for a regexp"]
    ["Delete Duplicate Lines" delete-duplicate-lines :enable (use-region-p)
     :help "Delete duplicate lines in the region"]
    "--"
    ["Sort Lines" sort-lines :enable (use-region-p) :help "Sort the lines in the region"]
    ["Sort Paragraphs" sort-paragraphs :enable (use-region-p)
     :help "Sort the paragraphs in the region"]
    ["Reverse Lines" reverse-region :enable (use-region-p)
     :help "Reverse the order of the lines in the region"]))

(easy-menu-define my-select-menu nil
  "Select submenu of the Edit menu."
  '("Select"
    ["Word" mark-word :help "Mark the word at point"]
    ["Paragraph" mark-paragraph :help "Mark the paragraph at point"]))

(easy-menu-define my-delete-menu nil
  "Delete submenu of the Edit menu."
  '("Delete"
    :visible (not buffer-read-only)
    ["Pair" delete-pair :help "Delete a balanced pair of delimiters following point"]
    ["Zap up to…" zap-up-to-char
     :help "Kill up to, but not including, the next occurrence of a character"]
    ["Zap to…" zap-to-char :help "Kill up to and including the next occurrence of a character"]))

(easy-menu-define my-case-menu nil
  "Case submenu of the Transform menu."
  '("Case"
    :visible (not buffer-read-only)
    ["Make Upper Case" upcase-region :enable (use-region-p)]
    ["Make Lower Case" downcase-region :enable (use-region-p)]
    ["Capitalize" capitalize-region :enable (use-region-p)]))

(defun my-menu-reconfigure-edit ()
  "Add Duplicate, Select, Delete and Word Count to Edit; drop Execute Command.
Fill moves to Transform.  Search holds the incremental search entries
followed by the file and tags searches; the non-incremental ones go.
Search in Files uses `consult-ripgrep' if available."
  (easy-menu-add-item global-map '(menu-bar edit)
                      [duplicate-dwim duplicate-dwim
                                      :label "Duplicate"
                                      :help "Duplicate the current line or region"
                                      :visible (not buffer-read-only)]
                      'mark-whole-buffer)
  (easy-menu-add-item global-map '(menu-bar edit) my-edit-copy-register-menu 'duplicate-dwim)
  (easy-menu-add-item global-map '(menu-bar edit)
                      [insert-register insert-register
                                       :label "Paste Register…"
                                       :enable (not buffer-read-only)
                                       :help "Insert the contents of a register at point"]
                      'duplicate-dwim)
  (easy-menu-add-item global-map '(menu-bar edit)
                      ["Save Point to Register…" point-to-register
                       :help "Save point in a register"]
                      'separator-bookmark)
  (easy-menu-add-item global-map '(menu-bar edit)
                      ["Jump to Register…" jump-to-register
                       :help "Go to the position, window configuration or frame set in a register"]
                      'separator-bookmark)
  (easy-menu-add-item global-map '(menu-bar edit) my-select-menu 'separator-search)
  (easy-menu-add-item global-map '(menu-bar edit) my-delete-menu 'separator-search)
  (when (fboundp 'consult-ripgrep)
    (define-key global-map [menu-bar edit search project-search]
                '(menu-item "Search in Files…" consult-ripgrep
                            :help "Search files in the project or current directory with ripgrep")))
  (easy-menu-add-item global-map '(menu-bar edit)
                      [count-words count-words
                                   :label "Word Count"
                                   :help "Count the words in the region, or in the buffer if no region is active"]
                      'execute-extended-command)
  (dolist (key '(search-forward search-backward re-search-forward re-search-backward
                                separator-repeat-search repeat-search-fwd repeat-search-back))
    (define-key global-map (vector 'menu-bar 'edit 'search key) nil t))
  ;; Later definitions land higher in the menu, so add in reverse to keep the stock order.
  (let ((isearch-map (lookup-key global-map [menu-bar edit i-search])))
    (dolist (key (reverse '(isearch-forward isearch-backward isearch-forward-regexp
                                            isearch-backward-regexp isearch-forward-word
                                            isearch-forward-symbol
                                            isearch-forward-symbol-at-point)))
      (define-key global-map (vector 'menu-bar 'edit 'search key)
                  (cdr (assq key isearch-map)))))
  (define-key global-map [menu-bar edit i-search] nil t)
  (define-key global-map [menu-bar edit execute-extended-command] nil t)
  (define-key global-map [menu-bar edit fill] nil t))

;;; Transform

(defun my-menu-reconfigure-transform ()
  "Add a Transform menu after Edit.
Unlike the Text menu, which only exists in `text-mode' buffers, it is
global, so these commands stay available when editing code."
  (let ((map (make-sparse-keymap "Transform")))
    (define-key-after global-map [menu-bar transform]
      `(menu-item "Transform" ,map) 'edit)
    (dolist (item (list my-rectangle-menu
                        "--"
                        my-transpose-menu
                        my-whitespace-menu
                        my-lines-menu
                        my-case-menu
                        [fill fill-region
                              :label "Fill"
                              :enable (and mark-active (not buffer-read-only))
                              :visible (not (derived-mode-p 'text-mode))
                              :help "Fill text in region to fit between left and right margin"]
                        "--"
                        [align-regexp align-regexp
                                      :label "Align Regexp…"
                                      :help "Align the region using a rule read from the minibuffer"
                                      :enable (use-region-p)
                                      :visible (not buffer-read-only)]
                        [indent-region indent-region
                                       :label "Indent Region"
                                       :help "Indent each nonblank line in the region"
                                       :enable (use-region-p)
                                       :visible (not buffer-read-only)]
                        [comment-dwim comment-dwim
                                      :label "Comment/Uncomment"
                                      :help "Comment or uncomment the region or the current line"
                                      :visible (not buffer-read-only)]))
      (easy-menu-add-item global-map '(menu-bar transform) item))))

;;; Text

(easy-menu-define my-center-text-menu nil
  "Center submenu of the Text menu."
  '("Center"
    ["Line" center-line]
    ["Region" center-region :enable (use-region-p)]
    ["Paragraph" center-paragraph]))

(defun my-toggle-auto-fill-exclusive ()
  "Toggle `auto-fill-mode', turning off `refill-mode' first."
  (interactive)
  (when (and (not auto-fill-function) (bound-and-true-p refill-mode))
    (refill-mode -1))
  (auto-fill-mode 'toggle))

(defvar refill-mode)
(defun my-toggle-refill-exclusive ()
  "Toggle `refill-mode', turning off `auto-fill-mode' first."
  (interactive)
  (require 'refill)
  (when (and (not refill-mode) auto-fill-function)
    (auto-fill-mode -1))
  (refill-mode 'toggle))

(defconst my-auto-fill-toggle-item
  ["Auto Fill Mode" my-toggle-auto-fill-exclusive
   :style toggle :selected auto-fill-function
   :help "Toggle Auto Fill mode (turns off Refill mode)"]
  "Text menu entry replacing the stock Auto Fill toggle.")

(defconst my-refill-toggle-item
  ["Refill Mode" my-toggle-refill-exclusive
   :style toggle :selected (bound-and-true-p refill-mode)
   :help "Toggle Refill mode (turns off Auto Fill mode)"]
  "Text menu entry toggling `refill-mode'.")

(easy-menu-define my-fill-text-menu nil
  "Fill submenu of the Text menu."
  '("Fill"
    ["Paragraph" fill-paragraph]
    ["Paragraph ⤶" fill-paragraph-semlf :visible (fboundp 'fill-paragraph-semlf)]
    ["Unfill Paragraph" unfill-paragraph :visible (fboundp 'unfill-paragraph)]
    "--"
    ["Region" fill-region :enable (use-region-p)]
    ["Region as Paragraph" fill-region-as-paragraph :enable (use-region-p)]
    ["Region as Paragraph ⤶" fill-region-as-paragraph-semlf
     :enable (use-region-p) :visible (fboundp 'fill-region-as-paragraph-semlf)]
    "--"
    ["Individual Paragraphs" fill-individual-paragraphs :enable (use-region-p)]
    ["Non-uniform Paragraphs" fill-nonuniform-paragraphs :enable (use-region-p)]))

(defun my-menu-reconfigure-text ()
  "Replace the flat centering items of the Text menu with submenus."
  (dolist (label '("Center Line" "Center Region" "Center Paragraph" "Paragraph Indent"))
    (easy-menu-remove-item text-mode-menu nil label))
  ;; Separators are stored under a nil key, which `easy-menu-remove-item' cannot match.  The stock
  ;; one only separated the removed entries, so drop it and add one above Auto Fill.
  (setcdr text-mode-menu (assq-delete-all nil (cdr text-mode-menu)))
  (dolist (item (list my-center-text-menu my-fill-text-menu "--"
                      my-auto-fill-toggle-item my-refill-toggle-item))
    (easy-menu-add-item text-mode-menu nil item "Auto Fill"))
  (easy-menu-remove-item text-mode-menu nil "Auto Fill"))

;;; Tools

(defun my-menu-reconfigure-tools ()
  "Remove mail, news, encryption, EDE, Semantic, Spell and Games from Tools.
Add a Registers submenu.  Use `consult-ripgrep' for Grep and project
search, add Find All Occurrences (`consult-line' or `occur'), and add
a terminal entry, if available."
  (dolist (key '(games separator-games gnus rmail compose-mail directory-search
                       browse-web separator-net encryption-decryption
                       separator-encryption-decryption ede semantic calendar simple-calculator shell-commands spell separator-spell))
    (define-key global-map (vector 'menu-bar 'tools key) nil t))
  (when (fboundp 'consult-ripgrep)
    (define-key global-map [menu-bar tools rgrep] nil t)
    (define-key global-map [menu-bar tools grep]
                '(menu-item "Search Files (Ripgrep)..." consult-ripgrep
                            :help "Search files under a directory with ripgrep"))
    (define-key global-map [menu-bar tools project project-or-external-find-regexp] nil t)
    (define-key global-map [menu-bar tools project project-find-regexp]
                '(menu-item "Search Project (Ripgrep)…" consult-ripgrep
                            :help "Search files in the current project with ripgrep")))
  (easy-menu-add-item global-map '(menu-bar tools)
                      (vector 'my-search-occurrences
                              (if (fboundp 'consult-line) 'consult-line 'occur)
                              :label "Find All Occurrences"
                              :help "List all matches of a pattern in the current buffer")
                      'compile)
  (when (fboundp 'ghostel)
    (easy-menu-add-item global-map '(menu-bar tools)
                        [ghostel ghostel
                                 :label "Terminal (Ghostel)"
                                 :help "Start a ghostel terminal"]
                        'compile)
    (easy-menu-add-item global-map '(menu-bar tools)
			[erc-tls erc-tls :label "IRC (erc)"
				 :help "Start an IRC session"]
			'calc))
  (easy-menu-add-item global-map '(menu-bar tools) my-registers-menu)
  (easy-menu-add-item global-map '(menu-bar tools)
                      [my-dired my-menu-dired-here
                                :label "Dired (Current Directory)"
                                :help "Open Dired in the current directory"])
  (easy-menu-add-item global-map '(menu-bar tools)
                      [my-speedbar speedbar
                                   :label "Speedbar"
                                   :help "Show or hide the speedbar frame"])
  ;; Last, because entries above are positioned relative to `compile'.
  (dolist (key '(compile gdb))
    (define-key global-map (vector 'menu-bar 'tools key) nil t)))

(defun my-menu-dired-here ()
  "Open Dired in the current buffer's directory."
  (interactive)
  (dired default-directory))

;;; File

(defun my-menu-reconfigure-file ()
  "Reconfig the File menu.
Drop Visit New File, Insert File and Recover Crashed Session; put Open
File on top. If `consult-recent-file' is available, replace the recentf
Open Recent submenu with a minibuffer Open Recent entry; otherwise the
stock submenu stays."
  (dolist (key '(new-file insert-file recover-session open-directory project-dired))
    (define-key global-map (vector 'menu-bar 'file key) nil t))
  (when (fboundp 'consult-recent-file)
    (define-key global-map [menu-bar file Open\ Recent] nil t)
    (easy-menu-add-item global-map '(menu-bar file)
                        [open-recent consult-recent-file
                                     :label "Open Recent…"
                                     :help "Pick a recently opened file"]
                        'project-open-file))
  (define-key global-map [menu-bar file open-file]
              '(menu-item "Open File" find-file
                          :help "Read an existing file or create a new one into an Emacs buffer"))
  (let* ((file-map (lookup-key global-map [menu-bar file]))
         (entry (assq 'open-file file-map))
         (head (if (stringp (cadr file-map)) (cdr file-map) file-map)))
    (when entry
      (setcdr file-map (delq entry (cdr file-map)))
      (setcdr head (cons entry (cdr head)))))
  (dolist (key '(separator-window separator-tab separator-frame))
    (define-key global-map (vector 'menu-bar 'file key) nil t))
  (my-menu--move-close-and-bookmarks)
  (my-menu--move-options-to-file))

(defun my-menu--move-close-and-bookmarks ()
  "Put Close first in the Save group; move Bookmarks from Edit after it.
Bookmarks gets its own section between the Save and Print groups."
  (let* ((file-map (lookup-key global-map [menu-bar file]))
         (close (assq 'kill-buffer (cdr file-map)))
         (bookmarks (assq 'bookmark (cdr (lookup-key global-map [menu-bar edit])))))
    (when close
      (define-key global-map [menu-bar file kill-buffer] nil t)
      (define-key-after file-map [kill-buffer] (cdr close) 'separator-save))
    (when bookmarks
      (define-key global-map [menu-bar edit bookmark] nil t)
      (define-key-after file-map [separator-bookmark] '(menu-item "--") 'revert-buffer)
      (define-key-after file-map [bookmark] (cdr bookmarks) 'separator-bookmark))))

(defun my-menu--move-options-to-file ()
  "Move the whole Options menu into a submenu of File, above Quit.
The Options keymap is shared, so packages that add entries to it still
reach the visible submenu."
  (let ((options (lookup-key global-map [menu-bar options]))
        (file-map (lookup-key global-map [menu-bar file])))
    (when (keymapp options)
      (define-key options [load-theme]
                  '(menu-item "Load Theme…" load-theme
                              :help "Disable the current theme and load another"))
      (define-key-after options [separator-load-theme] '(menu-item "--") 'load-theme)
      (define-key global-map [menu-bar options] nil t)
      (define-key-after file-map [separator-options] '(menu-item "--") 'print)
      (define-key-after file-map [options]
        `(menu-item "Settings" ,options :help "Customize Emacs options")
        'separator-options))))

;;; Windows

(defvar my-menu--windows-groups nil
  "Window and frame entries lifted out of the File menu.
Stored as an alist of (GROUP . ENTRIES).")

(defun my-menu--windows-buffer-entries ()
  "Return the buffer entries of the Windows menu.
Switch to Buffer uses `consult-buffer' if available, else `switch-to-buffer'."
  `((select-named-buffer menu-item "Switch to Buffer…"
                         ,(if (fboundp 'consult-buffer) 'consult-buffer 'switch-to-buffer)
                         :help "Pick another buffer to make current")
    (select-buffer-in-project menu-item "Select Buffer In Project…" project-switch-to-buffer
                              :help "Switch to a buffer belonging to the current project")
    (list-all-buffers menu-item "List All Buffers" list-buffers
                      :help "Pop up a window listing all Emacs buffers")
    (list-buffers-in-project menu-item "List Buffers In Project…" project-list-buffers
                             :help "Pop up a window listing the current project's buffers")))

(defconst my-menu--windows-text-size-entries
  '((zoom-in menu-item "Increase Text Size" text-scale-increase
             :help "Increase the font size of the text in this buffer")
    (zoom-out menu-item "Decrease Text Size" text-scale-decrease
              :help "Decrease the font size of the text in this buffer"))
  "Text size entries of the Windows menu.")

(defconst my-menu--windows-register-entries
  '((jump-to-register menu-item "Jump to Register…" jump-to-register
                      :help "Go to the position, window configuration or frame set in a register"))
  "Register entries of the Windows menu.")

(defconst my-menu--windows-extra-entries
  '((delete-window menu-item "Close Window" delete-window
                   :help "Delete the selected window")
    (other-window menu-item "Other Window" other-window
                  :help "Select the next window")
    (window-configuration-to-register menu-item "Save Windows to Register…"
                                      window-configuration-to-register
                                      :help "Save the current window configuration in a register"))
  "Window entries added to the Windows menu after those taken from File.")

(defconst my-menu--windows-frame-extra-entries
  '((toggle-frame-maximized menu-item "Toggle Maximized Frame" toggle-frame-maximized
                            :help "Maximize or restore the selected frame")
    (frameset-to-register menu-item "Save Frames to Register…" frameset-to-register
                          :help "Save the state of all frames in a register"))
  "Frame entries added to the Windows menu after those taken from File.")

(defun my-menu--take-file-entries (keys)
  "Remove the File menu entries named by KEYS and return them in that order."
  (let ((file-map (lookup-key global-map [menu-bar file])))
    (delq nil (mapcar (lambda (key)
                        (prog1 (assq key (cdr file-map))
                          (define-key global-map (vector 'menu-bar 'file key) nil t)))
                      keys))))

(defun my-menu-new-frame (name)
  "Create a new frame called NAME; an empty NAME keeps the default name."
  (interactive "sFrame name: ")
  (select-frame-set-input-focus
   (make-frame (and (not (string-empty-p name)) `((name . ,name))))))

(defun my-menu--use-named-new-frame (entries)
  "Return ENTRIES with the New Frame command replaced by `my-menu-new-frame'."
  (mapcar (lambda (entry)
            (if (eq (car entry) 'make-frame)
                (let ((copy (copy-sequence entry)))
                  (setcar (nthcdr 3 copy) 'my-menu-new-frame)
                  copy)
              entry))
          entries))

(defun my-menu--select-frame-submenu ()
  "Return a Frames menu entry for the live top-level GUI frames.
This only returns entries if there are more than 1 frames.
Emacs's own submenu also lists child frames (turbo-menus levels,
posframes), which have blank names and may be deleted by the time they
are picked."
  (let ((frames (seq-filter (lambda (f)
                              (and (frame-live-p f) (not (frame-parent f))
                                   (not (and (fboundp 'frame-initial-p)
                                             (frame-initial-p f)))))
                            (frame-list))))
    (when (cdr frames)
      `(frames menu-item "Frames"
               (keymap "Select Frame"
                       ,@(let ((n 0))
                           (mapcar (lambda (frame)
                                     (cons (intern (format "my-frame-%d" (setq n (1+ n))))
                                           (cons (frame-parameter frame 'name)
                                                 (lambda ()
                                                   (interactive)
                                                   (when (frame-live-p frame)
                                                     (menu-bar-select-frame frame))))))
                                   frames)))))))

(defun my-menu--rebuild-windows-menu (&rest _)
  "Lay out the Windows menu.
Section include: windows, buffers, frames, registers, then text size."
  (let* ((frames (my-menu--select-frame-submenu))
         (groups (list (append (cdr (assq 'windows my-menu--windows-groups))
                               my-menu--windows-extra-entries)
                       (my-menu--windows-buffer-entries)
                       (append (cdr (assq 'frames my-menu--windows-groups))
                               (and frames (list frames)))
                       my-menu--windows-register-entries
                       my-menu--windows-text-size-entries))
         (entries nil)
         (n 0))
    (dolist (group groups)
      (when group
        (when entries
          (setq n (1+ n))
          (setq entries (append entries
                                (list (list (intern (format "my-windows-separator-%d" n)) "--")))))
        (setq entries (append entries group))))
    (setcdr global-buffers-menu-map (cons "Windows" entries))))

(defun my-menu-reconfigure-windows ()
  "Rename the Buffers menu to Windows.
Place window, tab and frame commands there."
  (setq my-menu--windows-groups
        (list (cons 'windows (my-menu--take-file-entries
                              '(new-window-below new-window-on-right one-window)))
              (cons 'frames (append
                             (my-menu--use-named-new-frame
                              (my-menu--take-file-entries
                               '(make-frame delete-this-frame
                                            undelete-last-deleted-frame undelete-frame-mode)))
                             my-menu--windows-frame-extra-entries))))
  (my-menu--take-file-entries '(make-frame-on-monitor make-frame-on-display make-tab close-tab))
  (define-key global-map [menu-bar buffer] (cons "Windows" global-buffers-menu-map))
  (advice-add 'menu-bar-update-buffers :after #'my-menu--rebuild-windows-menu)
  (menu-bar-update-buffers t))

;;;###autoload
(defun my-menu-config ()
  "Apply every menu bar reorganization in this file."
  (my-menu-reconfigure-file)
  (my-menu-reconfigure-windows)
  (my-menu-reconfigure-help)
  (my-menu-reconfigure-edit)
  (my-menu-reconfigure-transform)
  (my-menu-reconfigure-text)
  (my-menu-reconfigure-tools))

(provide 'menu-config)
;;; menu-config.el ends here
