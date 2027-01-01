;; -*- lexical-binding: t; -*-
;; ERT tests for typst-config.el: table drawing, footnote windows, overlay
;; rebuilding, editing commands, links and the live preview helpers.  Tests that
;; parse Typst are skipped without the grammar and `typst-ts-mode'.
(require 'ert)
(require 'cl-lib)

;; In the normal CI flow `init.el' has already loaded `typst-config'.
(unless (fboundp 'my-typst-refresh)
  (require 'typst-config
           (expand-file-name "../lisp/typst-config.el"
                             (file-name-directory
                              (or load-file-name buffer-file-name
                                  default-directory)))))

(require 'treesit nil t)

(defvar typst-ts-mode-hook)
(defvar typst-preview--active-masters)
(defvar typst-preview--local-master)
(declare-function typst-ts-mode "typst-ts-mode")
(declare-function make-typst-preview--master "typst-preview")
(declare-function typst-preview--send-buffer-on-type "typst-preview")

(defun typst-test--available-p ()
  "Return non-nil if Typst buffers can be set up."
  (and (fboundp 'treesit-ready-p)
       (treesit-ready-p 'typst t)
       (require 'typst-ts-mode nil t)
       (require 'stripe-buffer nil t)
       (require 'markdown-mode nil t)))

(defmacro typst-test--with-buffer (text &rest body)
  "Run BODY in a displayed Typst buffer holding TEXT."
  (declare (indent 1))
  `(progn
     (skip-unless (typst-test--available-p))
     (save-window-excursion
       (delete-other-windows)
       (let ((buffer (generate-new-buffer "*typst-test*")))
         (unwind-protect
             (progn
               (switch-to-buffer buffer)
               (insert ,text)
               (goto-char (point-min))
               ;; Keep eglot and other user hooks out of the test.
               (let ((typst-ts-mode-hook nil))
                 (typst-ts-mode))
               (my-typst-hide-markers-setup)
               ,@body)
           (kill-buffer buffer)
           (my-typst-update-footers))))))

;;; Tables

(defun typst-test--drawn-table ()
  "Return the text drawn for the first table, or nil."
  (cl-loop for overlay in my-typst-overlays
           when (overlay-get overlay 'my-typst-table)
           return (substring-no-properties
                   (overlay-get overlay 'my-typst-value))))

(ert-deftest typst-test/table-cell-without-body-draws-empty ()
  (typst-test--with-buffer
      "x\n\n#table(columns: 2, table.cell(), table.cell(fill: red), [a], [b])\n"
    (should (equal (typst-test--drawn-table) "|   |   |\n| a | b |"))))

(ert-deftest typst-test/table-rowspan-after-nested-paren-is-not-drawn ()
  (typst-test--with-buffer
      (concat "x\n\n#table(columns: 2, "
              "table.cell(fill: rgb(\"f00\"), rowspan: 2)[a], [b], [c])\n")
    (should-not (typst-test--drawn-table))))

;;; Footnote window

(defun typst-test--footers ()
  "Return the live footnote buffers."
  (seq-filter (lambda (buffer)
                (buffer-local-value 'my-typst-footer-buffer buffer))
              (buffer-list)))

(ert-deftest typst-test/footer-buffers-are-not-orphaned ()
  (typst-test--with-buffer "x\n\ny #footnote[note]\n"
    (dotimes (_ 3)
      (my-typst-update-footers)
      (should (= (length (typst-test--footers)) 1))
      (delete-other-windows (get-buffer-window buffer)))
    (my-typst-update-footers)
    (should (= (length (typst-test--footers)) 1))))

(ert-deftest typst-test/footer-as-last-window-keeps-the-frame ()
  (typst-test--with-buffer "x\n\ny #footnote[note]\n"
    (my-typst-update-footers)
    (let ((footer (get-buffer-window (car (typst-test--footers)))))
      (delete-window (get-buffer-window buffer))
      (should (one-window-p))
      (my-typst-update-footers)
      (should (window-live-p footer))
      (should-not (window-dedicated-p footer))
      (should-not (window-parameter footer 'my-typst-source)))))

;;; Overlay rebuilding

(ert-deftest typst-test/edits-rebuild-overlays-only-when-idle ()
  (typst-test--with-buffer "x\n\n- a\n"
    (goto-char (point-max))
    (insert "- b\n")
    (my-typst-reveal-line)
    (should (= (length my-typst-overlays) 1))
    (should my-typst-rebuild-timer)
    (cancel-timer my-typst-rebuild-timer)
    (my-typst-refresh-when-idle buffer)
    (should (= (length my-typst-overlays) 2))))

(ert-deftest typst-test/no-rebuild-while-overlays-are-off ()
  (typst-test--with-buffer "x\n\n- a\n"
    (setq my-typst-inline-images nil)
    (my-typst-toggle-markup-hiding)
    (goto-char (point-max))
    (insert "- b\n")
    (my-typst-reveal-line)
    (should-not my-typst-rebuild-timer)
    (should (= (length my-typst-overlays) 1))
    ;; Turning hiding back on catches up at once.
    (my-typst-toggle-markup-hiding)
    (should (= (length my-typst-overlays) 2))))

;;; Justify Document

(ert-deftest typst-test/justify-document-ignores-justify-blocks ()
  (typst-test--with-buffer "= H\n\n#[\n#set par(justify: true)\nsome\n]\n"
    (my-typst-justify-document)
    (should (string-prefix-p "#set par(justify: true)\n\n= H"
                             (buffer-string)))))

(ert-deftest typst-test/justify-document-sees-setting-under-heading ()
  (typst-test--with-buffer "= H\n\n#set par(justify: true)\nsome\n"
    (let ((before (buffer-string)))
      (my-typst-justify-document)
      (should (equal (buffer-string) before)))))

;;; Refill

(defun typst-test--prose-p (regexp)
  "Return `my-typst-prose-line-p' for the first line matching REGEXP."
  (goto-char (point-min))
  (re-search-forward regexp)
  (my-typst-prose-line-p))

(ert-deftest typst-test/text-inside-blocks-is-prose ()
  (typst-test--with-buffer
      (concat "#[\n#set par(justify: true)\ninside one\n- item\n]\n\n"
              "#align(center)[\ninside two\n]\n\n"
              "#table(\n  [a], [b],\n)\n")
    (should (typst-test--prose-p "inside one"))
    (should (typst-test--prose-p "inside two"))
    (dolist (line '("#\\[" "#set par" "- item" "^\\]" "#align" "#table" "\\[a\\]"))
      (should-not (typst-test--prose-p line)))))

;;; Links

(ert-deftest typst-test/context-menu-follows-link-calls ()
  (typst-test--with-buffer "x\n\n#link(\"https://a.example\")[hi]\n"
    (font-lock-ensure)
    (search-forward "hi")
    (backward-char)
    (let ((command (cdr (assoc "Follow Link"
                               (cdr (assoc "Link" (my-typst-elements-at
                                                   (point)))))))
          opened)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq opened url))))
        (call-interactively command))
      (should (equal opened "https://a.example")))))

;;; Live preview

(ert-deftest typst-test/preview-does-not-take-over-another-window ()
  (save-window-excursion
    (delete-other-windows)
    (let ((source (generate-new-buffer "*typst-source*"))
          (other (generate-new-buffer "*typst-other*"))
          (web (generate-new-buffer "*typst-web*")))
      (unwind-protect
          (let (used again)
            (switch-to-buffer source)
            (let ((window (selected-window))
                  (right (split-window-right)))
              (set-window-buffer right other)
              (my-typst-preview-beside-source
               (lambda (&rest _)
                 (setq used (selected-window))
                 (switch-to-buffer web)
                 (setq major-mode 'xwidget-webkit-mode))
               "xwidget" "host")
              (should (eq (window-buffer right) other))
              (should-not (memq used (list window right)))
              (should (eq (selected-window) window))
              ;; The next preview reuses the web window.
              (my-typst-preview-beside-source
               (lambda (&rest _) (setq again (selected-window)))
               "xwidget" "host")
              (should (eq again used))))
        (mapc #'kill-buffer (list source other web))))))

(ert-deftest typst-test/preview-forgets-exited-server ()
  (skip-unless (require 'typst-preview nil t))
  (skip-unless (executable-find "true"))
  (with-temp-buffer
    (let* ((process (start-process "typst-test" nil "true"))
           (master (make-typst-preview--master :path "a" :process process))
           (typst-preview--active-masters (list master)))
      (while (process-live-p process)
        (accept-process-output nil 0.05))
      (setq-local typst-preview--local-master master)
      (add-hook 'after-change-functions
                #'typst-preview--send-buffer-on-type nil t)
      (my-typst-preview-forget-dead)
      (should-not typst-preview--active-masters)
      (should-not typst-preview--local-master)
      (should-not (memq 'typst-preview--send-buffer-on-type
                        after-change-functions)))))
