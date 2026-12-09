;; -*- lexical-binding: t; -*-
;; ERT tests for the pure/deterministic pieces of modeline.el: the
;; zoom-slider math and the mode-line/header-line "dualizing" helpers.
;; Anything that renders the actual mode-line, reads `vc-mode' state,
;; or drives real mouse-drag events is out of scope here.
(require 'ert)

;; In the normal CI flow (see .github/workflows/test.yml) `init.el' is
;; loaded first, which loads `modeline.el' itself -- so the functions
;; under test are already defined by the time this file loads. This
;; fallback just makes the file independently runnable too (e.g.
;; `emacs -Q --batch -l ert -l modeline-tests.el -f
;; ert-run-tests-batch-and-exit'), without requiring `nerd-icons' --
;; none of the functions exercised below call into it.
(unless (fboundp 'my-modeline--zoom-frac)
  (require 'modeline (expand-file-name "../lisp/modeline.el"
                                        (file-name-directory
                                         (or load-file-name buffer-file-name default-directory)))))

;;; `my-modeline--zoom-frac'

(ert-deftest modeline-test/zoom-frac-at-min-is-zero ()
  (should (= (my-modeline--zoom-frac my-modeline-zoom-min) 0.0)))

(ert-deftest modeline-test/zoom-frac-at-max-is-one ()
  (should (= (my-modeline--zoom-frac my-modeline-zoom-max) 1.0)))

(ert-deftest modeline-test/zoom-frac-clamps-below-min ()
  (should (= (my-modeline--zoom-frac (1- my-modeline-zoom-min)) 0.0)))

(ert-deftest modeline-test/zoom-frac-clamps-above-max ()
  (should (= (my-modeline--zoom-frac (1+ my-modeline-zoom-max)) 1.0)))

;;; `my-modeline--zoom-amount-at-x'

(ert-deftest modeline-test/zoom-amount-at-left-edge-is-min ()
  (should (eql (my-modeline--zoom-amount-at-x 0) my-modeline-zoom-min)))

(ert-deftest modeline-test/zoom-amount-at-right-edge-is-max ()
  (should (eql (my-modeline--zoom-amount-at-x my-modeline-zoom-track-width)
                my-modeline-zoom-max)))

(ert-deftest modeline-test/zoom-amount-clamps-past-right-edge ()
  (should (eql (my-modeline--zoom-amount-at-x (* 10 my-modeline-zoom-track-width))
                my-modeline-zoom-max)))

(ert-deftest modeline-test/zoom-amount-clamps-before-left-edge ()
  (should (eql (my-modeline--zoom-amount-at-x -50) my-modeline-zoom-min)))

;;; `my-modeline--first-property'

(ert-deftest modeline-test/first-property-finds-value-mid-string ()
  (let ((s (concat "ab" (propertize "cd" 'my-prop 'found) "ef")))
    (should (eq (my-modeline--first-property s 'my-prop) 'found))))

(ert-deftest modeline-test/first-property-nil-when-absent ()
  (should (null (my-modeline--first-property "plain string" 'my-prop))))

(ert-deftest modeline-test/first-property-nil-on-empty-string ()
  (should (null (my-modeline--first-property "" 'my-prop))))

;;; `my-modeline--dualize-keymap'

(ert-deftest modeline-test/dualize-keymap-mirrors-mode-line-onto-header-line ()
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] 'my-command)
    (let ((dual (my-modeline--dualize-keymap map)))
      (should (eq (lookup-key dual [header-line mouse-1]) 'my-command))
      (should (eq (lookup-key dual [mode-line mouse-1]) 'my-command)))))

(ert-deftest modeline-test/dualize-keymap-mirrors-header-line-onto-mode-line ()
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] 'my-command)
    (let ((dual (my-modeline--dualize-keymap map)))
      (should (eq (lookup-key dual [mode-line mouse-1]) 'my-command)))))

(ert-deftest modeline-test/dualize-keymap-does-not-mutate-input ()
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] 'my-command)
    (my-modeline--dualize-keymap map)
    (should-not (keymapp (lookup-key map [header-line])))))

(ert-deftest modeline-test/dualize-keymap-nil-for-non-keymap ()
  (should (null (my-modeline--dualize-keymap "not-a-keymap"))))

;;; `my-modeline--dualize-local-maps'

(ert-deftest modeline-test/dualize-local-maps-mirrors-submap-in-place ()
  (let* ((submap (let ((m (make-sparse-keymap)))
                    (define-key m [mode-line mouse-1] 'my-command)
                    m))
         (s (propertize "text" 'local-map submap))
         (dual (my-modeline--dualize-local-maps s)))
    (should (eq (lookup-key (get-text-property 0 'local-map dual) [header-line mouse-1])
                 'my-command))))

(ert-deftest modeline-test/dualize-local-maps-does-not-mutate-input ()
  (let* ((submap (let ((m (make-sparse-keymap)))
                    (define-key m [mode-line mouse-1] 'my-command)
                    m))
         (s (propertize "text" 'local-map submap)))
    (my-modeline--dualize-local-maps s)
    (should-not (keymapp (lookup-key (get-text-property 0 'local-map s) [header-line])))))

(ert-deftest modeline-test/dualize-local-maps-unchanged-without-local-map ()
  (should (equal (my-modeline--dualize-local-maps "plain") "plain")))

(provide 'modeline-tests)

;;; `my-flymake-segment'

(require 'flymake)
(require 'cl-lib)

(defmacro modeline-tests--with-flymake (mode counters running reporting &rest body)
  "Run BODY with flymake state faked: MODE, COUNTERS, RUNNING and REPORTING."
  (declare (indent 4))
  `(let ((flymake-mode ,mode)
         (flymake-mode-line-counters ,counters))
     ;; Compiled callers pad a primitive's optional args, so accept and ignore them.
     (cl-letf (((symbol-function 'format-mode-line) (lambda (spec &rest _) spec)) ; "" in batch
               ((symbol-function 'flymake-running-backends) (lambda () ,running))
               ((symbol-function 'flymake-reporting-backends) (lambda () ,reporting)))
       ,@body)))

(ert-deftest modeline-test/flymake-segment-nil-when-mode-off ()
  (modeline-tests--with-flymake nil "" nil nil
    (should-not (my-flymake-segment))))

(ert-deftest modeline-test/flymake-segment-ok-when-idle-and-no-counters ()
  (modeline-tests--with-flymake t "" '(a) '(a)
    (should (equal (substring-no-properties (my-flymake-segment)) "  OK  "))))

(ert-deftest modeline-test/flymake-segment-shows-counters-when-idle ()
  (modeline-tests--with-flymake t "E:1 W:2" '(a) '(a)
    (should (equal (substring-no-properties (my-flymake-segment)) "E:1 W:2"))))

(ert-deftest modeline-test/flymake-segment-glyph-alone-while-checking ()
  (modeline-tests--with-flymake t "" '(a) nil
    (should (equal (substring-no-properties (my-flymake-segment)) "  ⟳  "))))

(ert-deftest modeline-test/flymake-segment-glyph-after-counters-while-checking ()
  (modeline-tests--with-flymake t "E:1 " '(a b) '(a)
    (should (equal (substring-no-properties (my-flymake-segment)) "E:1 ⟳ "))))

(ert-deftest modeline-test/flymake-segment-tooltip-while-checking ()
  (modeline-tests--with-flymake t "" '(a) nil
    (should (equal (get-text-property 0 'help-echo (my-flymake-segment))
                   "flymake is running\nmouse-1: toggle flymake diagnostics"))))

(ert-deftest modeline-test/flymake-segment-tooltip-when-idle ()
  (modeline-tests--with-flymake t "" '(a) '(a)
    (should (equal (get-text-property 0 'help-echo (my-flymake-segment))
                   "mouse-1: toggle flymake diagnostics"))))

(ert-deftest modeline-test/flymake-segment-idle-once-all-backends-reported ()
  (modeline-tests--with-flymake t "" '(a b) '(b a)
    (should (equal (substring-no-properties (my-flymake-segment)) "  OK  "))))

(ert-deftest modeline-test/flymake-segment-glyph-uses-running-face ()
  (modeline-tests--with-flymake t "" '(a) nil
    (let* ((s (my-flymake-segment))
           (pos (string-match "⟳" s)))
      (should (memq 'compilation-mode-line-run
                    (ensure-list (get-text-property pos 'face s)))))))

(ert-deftest modeline-test/flymake-segment-click-properties ()
  (dolist (state '(("" (a) (a)) ("" (a) nil) ("E:1" (a) (a))))
    (modeline-tests--with-flymake t (nth 0 state) (nth 1 state) (nth 2 state)
      (let ((s (my-flymake-segment)))
        (should (eq (get-text-property 0 'local-map s) my-flymake-modeline-map))
        (should (eq (get-text-property 0 'mouse-face s) 'mode-line-highlight))
        (should (stringp (get-text-property 0 'help-echo s)))))))

(ert-deftest modeline-test/flymake-counts-lead-with-glyphs-without-pills ()
  (let ((my-modeline-flymake-pills nil)
        (counters (concat "[" (propertize "2" 'face 'compilation-error
                                          'flymake--diagnostic-type :error)
                          (propertize " " 'face nil)
                          (propertize "3" 'face 'compilation-warning
                                      'flymake--diagnostic-type :warning)
                          "]")))
    (let ((out (my-flymake--pillify counters)))
      (should (string-match-p "\\`.+ 2 .+ 3\\'" out))
      (should (eq (get-text-property 0 'flymake--diagnostic-type out) :error))
      (should (eq (get-text-property (1- (length out)) 'flymake--diagnostic-type out)
                  :warning)))))

(ert-deftest modeline-test/flymake-pill-svg-source-escapes-xml ()
  (let ((svg (my-flymake--pill-svg-source "<&>" "red'" "w\"hite" "A&B <Mono>" 20)))
    (should (string-match-p "&lt;&amp;&gt;</text>" svg))
    (should (string-match-p "font-family='A&amp;B &lt;Mono&gt;'" svg))
    (should (string-match-p "fill='red&apos;'" svg))
    (should (string-match-p "fill='w&quot;hite'" svg))
    (should-not (string-match-p "<Mono>\\|<&>" svg))))

(ert-deftest modeline-test/flymake-pill-svg-cached ()
  (let ((my-flymake--pill-svg-cache (make-hash-table :test #'equal))
        (calls 0))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'image-type-available-p) (lambda (&rest _) t))
              ((symbol-function 'create-image)
               (lambda (&rest _) (cl-incf calls) (list 'image calls))))
      (let ((a (my-flymake--pill-svg "2" 'my-flymake-pill-error))
            (b (my-flymake--pill-svg "2" 'my-flymake-pill-error)))
        (should (eq a b))
        (should (= calls 1))
        (my-flymake--pill-svg "3" 'my-flymake-pill-error)
        (should (= calls 2))))))

;;; `my-modeline-switch-to-waiting-terminal'

(defvar tab-plus-views)

(defun modeline-test--view (name &rest buffers)
  "Make a view called NAME holding BUFFERS: a real struct if tab-plus is loaded."
  (if (fboundp 'make-tab-plus-view)
      (make-tab-plus-view :name name :buffers buffers)
    (cons name buffers)))

(defun modeline-test--accessor (real fallback)
  "Return REAL's definition when tab-plus is loaded, else FALLBACK."
  (if (fboundp 'make-tab-plus-view) (symbol-function real) fallback))

(defmacro modeline-test--with-waiting-terminal (spec &rest body)
  "Run BODY with tab-plus and window primitives stubbed out.
SPEC is (WAITING CURRENT-VIEW VIEWS DISPLAYED-P); each view comes from `modeline-test--view'.
Calls are recorded in the variable `calls' as (FUNCTION . ARGS), in order."
  (declare (indent 1))
  `(let* ((spec ,spec)
          (calls nil)
          (tab-plus-views (nth 2 spec))
          (current (nth 1 spec)))
     (cl-letf (((symbol-function 'my-modeline--ghostel-buffers-where)
                (lambda (&rest _) (nth 0 spec)))
               ((symbol-function 'event-start) (lambda (_) 'posn))
               ((symbol-function 'posn-window) (lambda (_) 'win-clicked))
               ((symbol-function 'window-live-p) (lambda (_) t))
               ((symbol-function 'select-window)
                (lambda (w &rest _) (setq calls (append calls (list (list 'select-window w))))))
               ((symbol-function 'switch-to-buffer)
                (lambda (b &rest _) (setq calls (append calls (list (list 'switch-to-buffer b))))))
               ((symbol-function 'get-buffer-window)
                (lambda (&rest _) (and (nth 3 spec) 'win-term)))
               ((symbol-function 'tab-plus-get-current-view) (lambda () current))
               ((symbol-function 'tab-plus-view-name)
                (modeline-test--accessor 'tab-plus-view-name #'car))
               ((symbol-function 'tab-plus-view-buffers)
                (modeline-test--accessor 'tab-plus-view-buffers #'cdr))
               ((symbol-function 'tab-plus-switch-view-by-name)
                (lambda (n) (setq calls (append calls (list (list 'switch-view n))))
                  (setq current (seq-find (lambda (v) (equal (tab-plus-view-name v) n))
                                          tab-plus-views)))))
       ,@body)))

(ert-deftest modeline-test/waiting-terminal-in-current-view-just-switches-buffer ()
  (let* ((term (generate-new-buffer " *term*"))
         (v1 (modeline-test--view "one" term)))
    (unwind-protect
        (modeline-test--with-waiting-terminal (list (list term) v1 (list v1) t)
          (my-modeline-switch-to-waiting-terminal '(mouse-1 nil))
          (should (equal calls `((select-window win-clicked)
                                 (switch-to-buffer ,term)))))
      (kill-buffer term))))

(ert-deftest modeline-test/waiting-terminal-in-other-view-switches-view-and-selects-window ()
  (let* ((term (generate-new-buffer " *term*"))
         (v1 (modeline-test--view "one"))
         (v2 (modeline-test--view "two" term)))
    (unwind-protect
        (modeline-test--with-waiting-terminal (list (list term) v1 (list v1 v2) t)
          (my-modeline-switch-to-waiting-terminal '(mouse-1 nil))
          (should (equal calls '((select-window win-clicked)
                                 (switch-view "two")
                                 (select-window win-term)))))
      (kill-buffer term))))

(ert-deftest modeline-test/waiting-terminal-in-other-view-without-window-switches-buffer ()
  (let* ((term (generate-new-buffer " *term*"))
         (v1 (modeline-test--view "one"))
         (v2 (modeline-test--view "two" term)))
    (unwind-protect
        (modeline-test--with-waiting-terminal (list (list term) v1 (list v1 v2) nil)
          (my-modeline-switch-to-waiting-terminal '(mouse-1 nil))
          (should (equal calls `((select-window win-clicked)
                                 (switch-view "two")
                                 (switch-to-buffer ,term)))))
      (kill-buffer term))))

(ert-deftest modeline-test/waiting-terminal-does-nothing-without-terminals ()
  (modeline-test--with-waiting-terminal (list nil nil nil nil)
    (my-modeline-switch-to-waiting-terminal '(mouse-1 nil))
    (should-not calls)))
