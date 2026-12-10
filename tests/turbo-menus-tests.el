;; -*- lexical-binding: t; -*-
;; ERT tests for the pure pieces of tui-menus.el: keymap -> item parsing, drop-down text layout and
;; bar hotkey assignment.  Anything that creates child frames or reads the mouse is out of scope.
;; Run standalone with e.g.
;; `emacs -Q --batch -l ert -l turbo-menus-tests.el -f ert-run-tests-batch-and-exit'.
(require 'ert)
(require 'cl-lib)

(eval-and-compile
  (unless (fboundp 'turbo-menus--parse)
    (require 'turbo-menus (expand-file-name "../lisp/turbo-menus.el"
                                            (file-name-directory
                                             (or load-file-name buffer-file-name default-directory))))))

(defvar turbo-menus-border)
(defvar turbo-menus-spare-columns)
(defvar turbo-menus--keys-cache)

(defun turbo-menus-tests--item (&rest props)
  "Return an item plist with PROPS over enabled-command defaults."
  (append props (list :label "Item" :enabled t :command #'ignore)))

;;; `turbo-menus--parse'

(ert-deftest turbo-menus-test/parse-old-style-item ()
  (let ((item (turbo-menus--parse 'open '("Open" . find-file))))
    (should (equal (plist-get item :label) "Open"))
    (should (eq (plist-get item :command) 'find-file))
    (should (plist-get item :enabled))
    (should-not (plist-get item :submenu))
    (should-not (plist-get item :separator))))

(ert-deftest turbo-menus-test/parse-old-style-item-with-help-string ()
  (let ((item (turbo-menus--parse 'open '("Open" "Open a file" . find-file))))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest turbo-menus-test/parse-menu-item ()
  (let ((item (turbo-menus--parse 'open '(menu-item "Open" find-file))))
    (should (equal (plist-get item :label) "Open"))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest turbo-menus-test/parse-label-form-is-evaluated ()
  (let ((item (turbo-menus--parse 'x '(menu-item (concat "A" "B") ignore))))
    (should (equal (plist-get item :label) "AB"))))

(ert-deftest turbo-menus-test/parse-label-whitespace-is-flattened ()
  (let ((item (turbo-menus--parse 'x '("One\n\tTwo" . ignore))))
    (should (equal (plist-get item :label) "One Two"))))

(ert-deftest turbo-menus-test/parse-separator ()
  (let ((item (turbo-menus--parse 'sep '("--" . nil))))
    (should (plist-get item :separator))
    (should-not (plist-get item :enabled))
    (should-not (turbo-menus--selectable-p item))))

(ert-deftest turbo-menus-test/parse-submenu-from-keymap ()
  (let* ((sub (make-sparse-keymap "Sub"))
         (item (turbo-menus--parse 'sub sub)))
    (should (equal (plist-get item :label) "Sub"))
    (should (eq (plist-get item :submenu) sub))
    (should-not (plist-get item :command))
    (should-not (plist-get item :keys))))

(ert-deftest turbo-menus-test/parse-submenu-from-menu-item ()
  (let* ((sub (make-sparse-keymap))
         (item (turbo-menus--parse 'sub `(menu-item "More" ,sub))))
    (should (eq (plist-get item :submenu) sub))))

(ert-deftest turbo-menus-test/parse-enable-false-disables ()
  (let ((item (turbo-menus--parse 'x '(menu-item "Off" ignore :enable nil))))
    (should-not (plist-get item :enabled))
    (should-not (turbo-menus--selectable-p item))))

(ert-deftest turbo-menus-test/parse-enable-form-is-evaluated ()
  (let ((item (turbo-menus--parse 'x '(menu-item "On" ignore :enable (= 1 1)))))
    (should (plist-get item :enabled))))

(ert-deftest turbo-menus-test/parse-visible-false-skips-item ()
  (should-not (turbo-menus--parse 'x '(menu-item "Hidden" ignore :visible nil))))

(ert-deftest turbo-menus-test/parse-nil-binding-is-disabled ()
  (should-not (plist-get (turbo-menus--parse 'x '("Nothing" . nil)) :enabled)))

(ert-deftest turbo-menus-test/parse-menu-enable-symbol-property ()
  (let ((cmd (make-symbol "turbo-menus-tests--cmd")))
    (put cmd 'menu-enable '(not t))
    (should-not (plist-get (turbo-menus--parse 'x (cons "Cmd" cmd)) :enabled))
    (put cmd 'menu-enable '(not nil))
    (should (plist-get (turbo-menus--parse 'x (cons "Cmd" cmd)) :enabled))))

(ert-deftest turbo-menus-test/parse-filter-rewrites-binding ()
  (let ((item (turbo-menus--parse 'x '(menu-item "F" ignore :filter (lambda (_) 'find-file)))))
    (should (eq (plist-get item :command) 'find-file))))

(ert-deftest turbo-menus-test/parse-button-radio-and-toggle ()
  (let ((on (turbo-menus--parse 'x '(menu-item "R" ignore :button (:radio . t))))
        (off (turbo-menus--parse 'x '(menu-item "T" ignore :button (:toggle . nil)))))
    (should (equal (plist-get on :button) '(:type :radio :form t :on t)))
    (should (equal (plist-get off :button) '(:type :toggle :form nil :on nil)))))

(ert-deftest turbo-menus-test/tab-steps-bar ()
  (let (steps)
    (cl-letf (((symbol-function 'turbo-menus--bar-step) (lambda (d) (push d steps)))
              ((symbol-function 'turbo-menus--current) (lambda () nil)))
      (turbo-menus--key 'tab)
      (turbo-menus--key ?\t)
      (turbo-menus--key 'backtab)
      (turbo-menus--key 'S-iso-lefttab))
    (should (equal (nreverse steps) '(1 1 -1 -1)))))

(ert-deftest turbo-menus-test/parse-non-menu-entry-is-skipped ()
  (should-not (turbo-menus--parse 'x 'just-a-symbol))
  (should-not (turbo-menus--parse 'x nil)))

(ert-deftest turbo-menus-test/parse-explicit-keys-win ()
  (let ((item (turbo-menus--parse 'x '(menu-item "K" ignore :keys "C-c k"))))
    (should (equal (plist-get item :keys) "C-c k"))))

;;; `turbo-menus--explicit-keys' / `turbo-menus--ascii-sequence-p'

(ert-deftest turbo-menus-test/explicit-keys-accepts-string-function-and-form ()
  (should (equal (turbo-menus--explicit-keys "C-x") "C-x"))
  (should (equal (turbo-menus--explicit-keys (lambda () "C-y")) "C-y"))
  (should (equal (turbo-menus--explicit-keys '(concat "C-" "z")) "C-z")))

(ert-deftest turbo-menus-test/explicit-keys-rejects-non-strings-and-errors ()
  (should-not (turbo-menus--explicit-keys nil))
  (should-not (turbo-menus--explicit-keys (lambda () (error "boom"))))
  (should-not (turbo-menus--explicit-keys '(+ 1 2))))

(ert-deftest turbo-menus-test/ascii-sequence-allows-meta-but-not-symbols ()
  (should (turbo-menus--ascii-sequence-p [?a ?b]))
  (should (turbo-menus--ascii-sequence-p (vector (+ ?x #x8000000))))
  (should-not (turbo-menus--ascii-sequence-p [f5]))
  (should-not (turbo-menus--ascii-sequence-p [?é])))

;;; `turbo-menus--where-is'

(ert-deftest turbo-menus-test/where-is-non-symbol-is-nil ()
  (should-not (turbo-menus--where-is nil))
  (should-not (turbo-menus--where-is (lambda ()))))

;; A buffer-local map keeps these independent of the user's global bindings.
(defmacro turbo-menus-test--with-bound-command (&rest body)
  "Run BODY with `turbo-menus-test-cmd' bound to [right] and C-f locally."
  `(with-temp-buffer
     (use-local-map (let ((m (make-sparse-keymap)))
                      (define-key m [right] 'turbo-menus-test-cmd)
                      (define-key m (kbd "C-f") 'turbo-menus-test-cmd)
                      m))
     ,@body))

(ert-deftest turbo-menus-test/where-is-prefers-ascii-binding ()
  (turbo-menus-test--with-bound-command
   (should (equal (turbo-menus--where-is 'turbo-menus-test-cmd) "C-f"))))

(ert-deftest turbo-menus-test/where-is-uses-and-fills-cache ()
  (turbo-menus-test--with-bound-command
   (let ((turbo-menus--keys-cache (make-hash-table :test 'eq)))
     (should (equal (turbo-menus--where-is 'turbo-menus-test-cmd) "C-f"))
     (should (equal (gethash 'turbo-menus-test-cmd turbo-menus--keys-cache) "C-f"))
     (puthash 'turbo-menus-test-cmd "cached" turbo-menus--keys-cache)
     (should (equal (turbo-menus--where-is 'turbo-menus-test-cmd) "cached")))))

;;; `turbo-menus--items-of' / `turbo-menus--top-items'

(ert-deftest turbo-menus-test/items-of-follows-map-keymap-order ()
  (let ((km (make-sparse-keymap)))
    (define-key km [a] '("Alpha" . ignore))
    (define-key km [b] '("Beta" . ignore))
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (turbo-menus--items-of km))
                   '("Beta" "Alpha")))))

(ert-deftest turbo-menus-test/items-of-skips-unparseable-and-shadowed-entries ()
  (let ((km (make-sparse-keymap)))
    (define-key km [a] '("Alpha" . ignore))
    (define-key km [junk] 'not-a-menu-item)
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (turbo-menus--items-of km))
                   '("Alpha")))))

(ert-deftest turbo-menus-test/top-items-puts-final-items-last ()
  (let ((km (make-sparse-keymap))
        (menu-bar-final-items '(help-menu)))
    (define-key km [help-menu] '("Help" . ignore))
    (define-key km [file] '("File" . ignore))
    (define-key km [edit] '("Edit" . ignore))
    (should (equal (mapcar (lambda (it) (plist-get it :label)) (turbo-menus--top-items km))
                   '("Edit" "File" "Help")))))

;;; `turbo-menus--selectable-p'

(ert-deftest turbo-menus-test/selectable-requires-enabled-non-separator ()
  (should (turbo-menus--selectable-p (list :enabled t)))
  (should-not (turbo-menus--selectable-p (list :enabled nil)))
  (should-not (turbo-menus--selectable-p (list :enabled t :separator t)))
  (should-not (turbo-menus--selectable-p nil)))

;;; `turbo-menus--format-items'

(ert-deftest turbo-menus-test/format-items-box-has-uniform-width ()
  (let* ((turbo-menus-border t)
         (turbo-menus-spare-columns 1)
         (lines (turbo-menus--format-items
                 (list (list :label "Open" :enabled t :command 'a :keys "C-x C-f")
                       (list :label "Quit the whole thing" :enabled t :command 'b)))))
    (should (= (length lines) 4))
    (should (= (length (delete-dups (mapcar #'string-width lines))) 1))
    (should (string-prefix-p "┌" (car lines)))
    (should (string-prefix-p "└" (car (last lines))))))

(ert-deftest turbo-menus-test/format-items-spare-columns-widen-lines ()
  (let ((one (let ((turbo-menus-spare-columns 1))
               (string-width (car (turbo-menus--format-items (list (turbo-menus-tests--item)))))))
        (three (let ((turbo-menus-spare-columns 3))
                 (string-width (car (turbo-menus--format-items (list (turbo-menus-tests--item))))))))
    (should (= (- three one) 2))))

(ert-deftest turbo-menus-test/format-items-separator-is-a-rule ()
  (let* ((turbo-menus-border t)
         (lines (turbo-menus--format-items
                 (list (list :label "One" :enabled t :command 'a)
                       (list :label "--" :separator t)
                       (list :label "Two" :enabled t :command 'b)))))
    (should (= (length lines) 5))
    (should (string-prefix-p "├" (nth 2 lines)))))

(ert-deftest turbo-menus-test/format-items-submenu-gets-arrow ()
  (let ((lines (turbo-menus--format-items
                (list (list :label "Sub" :enabled t :submenu (make-sparse-keymap))
                      (list :label "Cmd" :enabled t :command 'a)))))
    (should (string-match-p "▸" (nth 1 lines)))
    (should-not (string-match-p "▸" (nth 2 lines)))))

(ert-deftest turbo-menus-test/format-items-hotkey-only-on-enabled-items ()
  (let ((lines (turbo-menus--format-items
                (list (list :label "On" :enabled t :command 'a)
                      (list :label "Off" :enabled nil)))))
    (should (eq (get-text-property (string-match "O" (nth 1 lines)) 'face (nth 1 lines))
                'turbo-menus-hotkey))
    (should (eq (get-text-property 1 'face (nth 2 lines)) 'turbo-menus-disabled))))

(ert-deftest turbo-menus-test/format-items-button-marks ()
  (let ((lines (turbo-menus--format-items
                (list (list :label "A" :enabled t :command 'a :button '(:type :radio :on t))
                      (list :label "B" :enabled t :command 'b :button '(:type :toggle :on t))
                      (list :label "C" :enabled t :command 'c :button '(:type :toggle :on nil))))))
    (should (string-match-p "●" (nth 1 lines)))
    (should (string-match-p "✓" (nth 2 lines)))
    (should-not (string-match-p "[●✓]" (nth 3 lines)))))

(ert-deftest turbo-menus-test/format-items-shows-key-descriptions ()
  (let ((lines (turbo-menus--format-items
                (list (list :label "Open" :enabled t :command 'a :keys "C-x C-f")))))
    (should (string-match-p "C-x C-f" (nth 1 lines)))))

;;; `turbo-menus--mark-border'

(ert-deftest turbo-menus-test/mark-border-replaces-one-middle-char ()
  (let* ((turbo-menus-border t)
         (turbo-menus-spare-columns 1)
         (border (car (turbo-menus--format-items (list (turbo-menus-tests--item)))))
         (marked (turbo-menus--mark-border border "▲")))
    (should (= (length marked) (length border)))
    (should (= (cl-count ?▲ marked) 1))
    (should (string-prefix-p "┌" marked))
    (should (string-match-p "┐" marked))))

;;; `turbo-menus--bar-hotkeys'

(ert-deftest turbo-menus-test/bar-hotkeys-use-first-letters-when-unique ()
  (should (equal (turbo-menus--bar-hotkeys
                  (list (list :label "File") (list :label "Edit") (list :label "Help")))
                 '(0 0 0))))

(ert-deftest turbo-menus-test/bar-hotkeys-fall-back-to-later-letters ()
  (should (equal (turbo-menus--bar-hotkeys
                  (list (list :label "File") (list :label "Find") (list :label "Fold")))
                 '(0 1 1))))

(ert-deftest turbo-menus-test/bar-hotkeys-are-case-insensitive ()
  (should (equal (turbo-menus--bar-hotkeys (list (list :label "Tools") (list :label "tabs")))
                 '(0 1))))

(ert-deftest turbo-menus-test/bar-hotkeys-nil-when-no-letter-is-free ()
  (should (equal (turbo-menus--bar-hotkeys (list (list :label "A") (list :label "a")))
                 '(0 nil))))

(ert-deftest turbo-menus-test/bar-hotkeys-skip-non-alphanumerics ()
  (should (equal (turbo-menus--bar-hotkeys (list (list :label "--x")))
                 '(2))))

(provide 'turbo-menus-tests)

(ert-deftest turbo-menus-test/activate-button-keeps-menu-open ()
  (let* ((item (turbo-menus-tests--item :button '(:type :toggle :on nil)))
         (level (turbo-menus--level-create :kind 'menu :items (list item)))
         toggled)
    (cl-letf (((symbol-function 'turbo-menus--toggle) (lambda (_l i) (setq toggled i))))
      (should-not (turbo-menus--activate level 0))
      (should (eql toggled 0)))))
