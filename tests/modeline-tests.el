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
               ((symbol-function 'event-start) (lambda (_) '(win-clicked)))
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

;;; `my-modeline-toggle-window-maximized'

(defmacro modeline-test--with-split-frame (&rest body)
  "Run BODY with the selected frame split into WIN-A (left) and WIN-B (right).
The window layout and saved-layout frame parameter are restored afterwards."
  (declare (indent 0))
  `(let ((config (current-window-configuration))
         (frame (selected-frame)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (set-frame-parameter frame 'my-modeline-saved-windows nil)
           (let* ((win-a (selected-window))
                  (win-b (split-window-right)))
             ,@body))
       (set-frame-parameter frame 'my-modeline-saved-windows nil)
       (set-window-configuration config))))

(defun modeline-test--click (window)
  "A mode-line click event on WINDOW."
  (list 'mouse-1 (list window 'mode-line 0 nil)))

(ert-deftest modeline-test/toggle-maximized-fills-frame ()
  (modeline-test--with-split-frame
    (my-modeline-toggle-window-maximized (modeline-test--click win-b))
    (should (one-window-p))
    (should (eq (selected-window) win-b))))

(ert-deftest modeline-test/toggle-maximized-saves-layout-in-frame-parameter ()
  (modeline-test--with-split-frame
    (my-modeline-toggle-window-maximized (modeline-test--click win-a))
    (should (window-configuration-p
             (frame-parameter frame 'my-modeline-saved-windows)))))

(ert-deftest modeline-test/toggle-maximized-twice-restores-layout ()
  (modeline-test--with-split-frame
    (my-modeline-toggle-window-maximized (modeline-test--click win-b))
    (my-modeline-toggle-window-maximized (modeline-test--click win-b))
    (should (= (length (window-list frame)) 2))
    (should (window-live-p win-a))
    (should (window-live-p win-b))
    (should-not (frame-parameter frame 'my-modeline-saved-windows))))

(ert-deftest modeline-test/toggle-maximized-alone-without-saved-layout-is-noop ()
  (let ((config (current-window-configuration))
        (frame (selected-frame)))
    (unwind-protect
        (progn
          (delete-other-windows)
          (set-frame-parameter frame 'my-modeline-saved-windows nil)
          (my-modeline-toggle-window-maximized
           (modeline-test--click (selected-window)))
          (should (one-window-p))
          (should-not (frame-parameter frame 'my-modeline-saved-windows)))
      (set-window-configuration config))))

(ert-deftest modeline-test/toggle-maximized-warns-when-discarding-saved-layout ()
  (modeline-test--with-split-frame
    (my-modeline-toggle-window-maximized (modeline-test--click win-a))
    ;; Split again after maximizing: the earlier layout is now stale.
    (let ((win-c (split-window-below))
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (my-modeline-toggle-window-maximized (modeline-test--click win-c)))
      (should (one-window-p))
      (should (seq-some (lambda (m) (string-match-p "discarding" m)) messages))
      (should (window-configuration-p
               (frame-parameter frame 'my-modeline-saved-windows))))))

(ert-deftest modeline-test/toggle-maximized-no-warning-on-first-maximize ()
  (modeline-test--with-split-frame
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (my-modeline-toggle-window-maximized (modeline-test--click win-a)))
      (should-not messages))))

(defmacro modeline-test--with-side-window (&rest body)
  "Run BODY (inside `modeline-test--with-split-frame') with a left side window SIDE.
Like ilist-plus, the window is marked `no-delete-other-windows'."
  (declare (indent 0))
  `(let ((side (display-buffer-in-side-window
                (get-buffer-create " *modeline-test-side*")
                '((side . left)
                  (window-parameters . ((no-delete-other-windows . t)))))))
     (unwind-protect (progn ,@body)
       (when (window-live-p side) (delete-window side))
       (kill-buffer " *modeline-test-side*"))))

(ert-deftest modeline-test/toggle-maximized-with-side-window-maximizes-main ()
  (modeline-test--with-split-frame
    (modeline-test--with-side-window
      (should-not (one-window-p))
      (my-modeline-toggle-window-maximized (modeline-test--click win-b))
      (should (window-live-p side))
      (should-not (window-live-p win-a))
      (should (window-live-p win-b))
      (should (window-configuration-p
               (frame-parameter frame 'my-modeline-saved-windows))))))

(ert-deftest modeline-test/toggle-maximized-with-side-window-restores-layout ()
  (modeline-test--with-split-frame
    (modeline-test--with-side-window
      (my-modeline-toggle-window-maximized (modeline-test--click win-b))
      (my-modeline-toggle-window-maximized (modeline-test--click win-b))
      (should (window-live-p side))
      (should (window-live-p win-a))
      (should (window-live-p win-b))
      (should (= (length (window-list frame)) 3))
      (should-not (frame-parameter frame 'my-modeline-saved-windows)))))

(ert-deftest modeline-test/toggle-maximized-single-main-window-with-side-restores ()
  (modeline-test--with-split-frame
    (modeline-test--with-side-window
      (my-modeline-toggle-window-maximized (modeline-test--click win-b))
      (should (window-live-p side))
      ;; Only the side window plus one main window remain; not `one-window-p',
      ;; yet the main area is maximized so the next click must restore.
      (should-not (one-window-p))
      (my-modeline-toggle-window-maximized (modeline-test--click win-b))
      (should (window-live-p win-a)))))

;;; `my-modeline-segment-ghostel-busy'

(ert-deftest modeline-test/waiting-terminal-help-keeps-message-verbatim ()
  (with-temp-buffer
    (let ((terminal (current-buffer)))
      (setq-local my-ghostel-input-needed "Run `ls' \\[find-file]")
      (cl-letf (((symbol-function 'my-modeline--ghostel-buffers-where)
                 (lambda (var)
                   (and (eq var 'my-ghostel-input-needed) (list terminal))))
                ((symbol-function 'mode-line-window-selected-p) #'always)
                ((symbol-function 'my-modeline-keyboard-icon) (lambda () "k")))
        (let ((help (get-text-property 0 'help-echo
                                       (my-modeline-segment-ghostel-busy))))
          (should (string-search "Run `ls' \\[find-file]" help))
          (should (get-text-property 0 'help-echo-inhibit-substitution
                                     help)))))))
