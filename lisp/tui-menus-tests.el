;; -*- lexical-binding: t; -*-
;; ERT tests for the pure pieces of tui-menus.el: keymap -> item parsing, drop-down text layout and
;; bar hotkey assignment.  Anything that creates child frames or reads the mouse is out of scope.
;; Run standalone with e.g.
;; `emacs -Q --batch -l ert -l tui-menus-tests.el -f ert-run-tests-batch-and-exit'.
(require 'ert)
(require 'cl-lib)

(eval-and-compile
  (unless (fboundp 'tui-menus--parse)
    (require 'tui-menus (expand-file-name "tui-menus.el"
                                          (file-name-directory
                                           (or load-file-name buffer-file-name default-directory))))))

(defvar tui-menus-spare-columns)
(defvar tui-menus--keys-cache)

(defun tui-menus-tests--item (&rest props)
  "Return an item plist with PROPS over enabled-command defaults."
  (append props (list :label "Item" :enabled t :command #'ignore)))

;;; `tui-menus--parse'

(ert-deftest tui-menus-test/parse-old-style-item ()
  (let ((item (tui-menus--parse 'open '("Open" . find-file))))
    (should (equal (plist-get item :label) "Open"))
    (should (eq (plist-get item :command) 'find-file))
    (should (plist-get item :enabled))
    (should-not (plist-get item :submenu))
    (should-not (plist-get item :separator))))

(ert-deftest tui-menus-test/parse-old-style-item-with-help-string ()
  (let ((item (tui-menus--parse 'open '("Open" "Open a file" . find-file))))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest tui-menus-test/parse-menu-item ()
  (let ((item (tui-menus--parse 'open '(menu-item "Open" find-file))))
    (should (equal (plist-get item :label) "Open"))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest tui-menus-test/parse-label-form-is-evaluated ()
  (let ((item (tui-menus--parse 'x '(menu-item (concat "A" "B") ignore))))
    (should (equal (plist-get item :label) "AB"))))

(ert-deftest tui-menus-test/parse-label-whitespace-is-flattened ()
  (let ((item (tui-menus--parse 'x '("One\n\tTwo" . ignore))))
    (should (equal (plist-get item :label) "One Two"))))

(ert-deftest tui-menus-test/parse-separator ()
  (let ((item (tui-menus--parse 'sep '("--" . nil))))
    (should (plist-get item :separator))
    (should-not (plist-get item :enabled))
    (should-not (tui-menus--selectable-p item))))

(ert-deftest tui-menus-test/parse-submenu-from-keymap ()
  (let* ((sub (make-sparse-keymap "Sub"))
         (item (tui-menus--parse 'sub sub)))
    (should (equal (plist-get item :label) "Sub"))
    (should (eq (plist-get item :submenu) sub))
    (should-not (plist-get item :command))
    (should-not (plist-get item :keys))))

(ert-deftest tui-menus-test/parse-submenu-from-menu-item ()
  (let* ((sub (make-sparse-keymap))
         (item (tui-menus--parse 'sub `(menu-item "More" ,sub))))
    (should (eq (plist-get item :submenu) sub))))

(ert-deftest tui-menus-test/parse-enable-false-disables ()
  (let ((item (tui-menus--parse 'x '(menu-item "Off" ignore :enable nil))))
    (should-not (plist-get item :enabled))
    (should-not (tui-menus--selectable-p item))))

(ert-deftest tui-menus-test/parse-enable-form-is-evaluated ()
  (let ((item (tui-menus--parse 'x '(menu-item "On" ignore :enable (= 1 1)))))
    (should (plist-get item :enabled))))

(ert-deftest tui-menus-test/parse-visible-false-skips-item ()
  (should-not (tui-menus--parse 'x '(menu-item "Hidden" ignore :visible nil))))

(ert-deftest tui-menus-test/parse-nil-binding-is-disabled ()
  (should-not (plist-get (tui-menus--parse 'x '("Nothing" . nil)) :enabled)))

(ert-deftest tui-menus-test/parse-menu-enable-symbol-property ()
  (let ((cmd (make-symbol "tui-menus-tests--cmd")))
    (put cmd 'menu-enable '(not t))
    (should-not (plist-get (tui-menus--parse 'x (cons "Cmd" cmd)) :enabled))
    (put cmd 'menu-enable '(not nil))
    (should (plist-get (tui-menus--parse 'x (cons "Cmd" cmd)) :enabled))))

(ert-deftest tui-menus-test/parse-filter-rewrites-binding ()
  (let ((item (tui-menus--parse 'x '(menu-item "F" ignore :filter (lambda (_) 'find-file)))))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest tui-menus-test/parse-button-radio-and-toggle ()
  (let ((on (tui-menus--parse 'x '(menu-item "R" ignore :button (:radio . t))))
        (off (tui-menus--parse 'x '(menu-item "T" ignore :button (:toggle . nil)))))
    (should (equal (plist-get on :button) '(:type :radio :on t)))
    (should (equal (plist-get off :button) '(:type :toggle :on nil)))))

(ert-deftest tui-menus-test/parse-non-menu-entry-is-skipped ()
  (should-not (tui-menus--parse 'x 'just-a-symbol))
  (should-not (tui-menus--parse 'x nil)))

(ert-deftest tui-menus-test/parse-explicit-keys-win ()
  (let ((item (tui-menus--parse 'x '(menu-item "K" ignore :keys "C-c k"))))
    (should (equal (plist-get item :keys) "C-c k"))))

;;; `tui-menus--explicit-keys' / `tui-menus--ascii-sequence-p'

(ert-deftest tui-menus-test/explicit-keys-accepts-string-function-and-form ()
  (should (equal (tui-menus--explicit-keys "C-x") "C-x"))
  (should (equal (tui-menus--explicit-keys (lambda () "C-y")) "C-y"))
  (should (equal (tui-menus--explicit-keys '(concat "C-" "z")) "C-z")))

(ert-deftest tui-menus-test/explicit-keys-rejects-non-strings-and-errors ()
  (should-not (tui-menus--explicit-keys nil))
  (should-not (tui-menus--explicit-keys (lambda () (error "boom"))))
  (should-not (tui-menus--explicit-keys '(+ 1 2))))

(ert-deftest tui-menus-test/ascii-sequence-allows-meta-but-not-symbols ()
  (should (tui-menus--ascii-sequence-p [?a ?b]))
  (should (tui-menus--ascii-sequence-p (vector (+ ?x #x8000000))))
  (should-not (tui-menus--ascii-sequence-p [f5]))
  (should-not (tui-menus--ascii-sequence-p [?é])))

;;; `tui-menus--where-is'

(ert-deftest tui-menus-test/where-is-non-symbol-is-nil ()
  (should-not (tui-menus--where-is nil))
  (should-not (tui-menus--where-is (lambda ()))))

(ert-deftest tui-menus-test/where-is-prefers-ascii-binding ()
  (should (equal (tui-menus--where-is 'forward-char) "C-f")))

(ert-deftest tui-menus-test/where-is-uses-and-fills-cache ()
  (let ((tui-menus--keys-cache (make-hash-table :test 'eq)))
    (should (equal (tui-menus--where-is 'forward-char) "C-f"))
    (should (equal (gethash 'forward-char tui-menus--keys-cache) "C-f"))
    (puthash 'forward-char "cached" tui-menus--keys-cache)
    (should (equal (tui-menus--where-is 'forward-char) "cached"))))

;;; `tui-menus--items-of' / `tui-menus--top-items'

(ert-deftest tui-menus-test/items-of-follows-map-keymap-order ()
  (let ((km (make-sparse-keymap)))
    (define-key km [a] '("Alpha" . ignore))
    (define-key km [b] '("Beta" . ignore))
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (tui-menus--items-of km))
                   '("Beta" "Alpha")))))

(ert-deftest tui-menus-test/items-of-skips-unparseable-and-shadowed-entries ()
  (let ((km (make-sparse-keymap)))
    (define-key km [a] '("Alpha" . ignore))
    (define-key km [junk] 'not-a-menu-item)
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (tui-menus--items-of km))
                   '("Alpha")))))

(ert-deftest tui-menus-test/top-items-puts-final-items-last ()
  (let ((km (make-sparse-keymap))
        (menu-bar-final-items '(help-menu)))
    (define-key km [help-menu] '("Help" . ignore))
    (define-key km [file] '("File" . ignore))
    (define-key km [edit] '("Edit" . ignore))
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (tui-menus--top-items km))
                   '("Edit" "File" "Help")))))

;;; `tui-menus--selectable-p'

(ert-deftest tui-menus-test/selectable-requires-enabled-non-separator ()
  (should (tui-menus--selectable-p (list :enabled t)))
  (should-not (tui-menus--selectable-p (list :enabled nil)))
  (should-not (tui-menus--selectable-p (list :enabled t :separator t)))
  (should-not (tui-menus--selectable-p nil)))

;;; `tui-menus--format-items'

(ert-deftest tui-menus-test/format-items-box-has-uniform-width ()
  (let* ((tui-menus-spare-columns 1)
         (lines (tui-menus--format-items
                 (list (list :label "Open" :enabled t :command 'a :keys "C-x C-f")
                       (list :label "Quit the whole thing" :enabled t :command 'b)))))
    (should (= (length lines) 4))
    (should (= (length (delete-dups (mapcar #'string-width lines))) 1))
    (should (string-prefix-p "┌" (car lines)))
    (should (string-prefix-p "└" (car (last lines))))))

(ert-deftest tui-menus-test/format-items-spare-columns-widen-lines ()
  (let ((one (let ((tui-menus-spare-columns 1))
               (string-width (car (tui-menus--format-items (list (tui-menus-tests--item)))))))
        (three (let ((tui-menus-spare-columns 3))
                 (string-width (car (tui-menus--format-items (list (tui-menus-tests--item))))))))
    (should (= (- three one) 2))))

(ert-deftest tui-menus-test/format-items-separator-is-a-rule ()
  (let* ((lines (tui-menus--format-items
                 (list (list :label "One" :enabled t :command 'a)
                       (list :label "--" :separator t)
                       (list :label "Two" :enabled t :command 'b)))))
    (should (= (length lines) 5))
    (should (string-prefix-p "├" (nth 2 lines)))))

(ert-deftest tui-menus-test/format-items-submenu-gets-arrow ()
  (let ((lines (tui-menus--format-items
                (list (list :label "Sub" :enabled t :submenu (make-sparse-keymap))
                      (list :label "Cmd" :enabled t :command 'a)))))
    (should (string-match-p "►" (nth 1 lines)))
    (should-not (string-match-p "►" (nth 2 lines)))))

(ert-deftest tui-menus-test/format-items-hotkey-only-on-enabled-items ()
  (let ((lines (tui-menus--format-items
                (list (list :label "On" :enabled t :command 'a)
                      (list :label "Off" :enabled nil)))))
    (should (eq (get-text-property (string-match "O" (nth 1 lines)) 'face (nth 1 lines))
                'tui-menus-hotkey))
    (should (eq (get-text-property 1 'face (nth 2 lines)) 'tui-menus-disabled))))

(ert-deftest tui-menus-test/format-items-button-marks ()
  (let ((lines (tui-menus--format-items
                (list (list :label "A" :enabled t :command 'a :button '(:type :radio :on t))
                      (list :label "B" :enabled t :command 'b :button '(:type :toggle :on t))
                      (list :label "C" :enabled t :command 'c :button '(:type :toggle :on nil))))))
    (should (string-match-p "•" (nth 1 lines)))
    (should (string-match-p "√" (nth 2 lines)))
    (should-not (string-match-p "[•√]" (nth 3 lines)))))

(ert-deftest tui-menus-test/format-items-shows-key-descriptions ()
  (let ((lines (tui-menus--format-items
                (list (list :label "Open" :enabled t :command 'a :keys "C-x C-f")))))
    (should (string-match-p "C-x C-f" (nth 1 lines)))))

;;; `tui-menus--mark-border'

(ert-deftest tui-menus-test/mark-border-replaces-one-middle-char ()
  (let* ((tui-menus-spare-columns 1)
         (border (car (tui-menus--format-items (list (tui-menus-tests--item)))))
         (marked (tui-menus--mark-border border "▲")))
    (should (= (length marked) (length border)))
    (should (= (cl-count ?▲ marked) 1))
    (should (string-prefix-p "┌" marked))
    (should (string-match-p "┐" marked))))

;;; `tui-menus--bar-hotkeys'

(ert-deftest tui-menus-test/bar-hotkeys-use-first-letters-when-unique ()
  (should (equal (tui-menus--bar-hotkeys
                  (list (list :label "File") (list :label "Edit") (list :label "Help")))
                 '(0 0 0))))

(ert-deftest tui-menus-test/bar-hotkeys-fall-back-to-later-letters ()
  (should (equal (tui-menus--bar-hotkeys
                  (list (list :label "File") (list :label "Find") (list :label "Fold")))
                 '(0 1 1))))

(ert-deftest tui-menus-test/bar-hotkeys-are-case-insensitive ()
  (should (equal (tui-menus--bar-hotkeys (list (list :label "Tools") (list :label "tabs")))
                 '(0 1))))

(ert-deftest tui-menus-test/bar-hotkeys-nil-when-no-letter-is-free ()
  (should (equal (tui-menus--bar-hotkeys (list (list :label "A") (list :label "a")))
                 '(0 nil))))

(ert-deftest tui-menus-test/bar-hotkeys-skip-non-alphanumerics ()
  (should (equal (tui-menus--bar-hotkeys (list (list :label "--x")))
                 '(2))))

(provide 'tui-menus-tests)
