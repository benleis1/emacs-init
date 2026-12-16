;; -*- lexical-binding: t; -*-
;; ERT tests that every `defcustom' in init.el and lisp/*.el has a `:type'
;; matching its default value (and its current value, if different).
;; Defcustoms are discovered by scanning the sources, so new ones are covered
;; automatically.  A defcustom whose library isn't loaded in this session is
;; skipped rather than failed.
(require 'ert)
(require 'cus-edit)
(require 'wid-edit)

(defconst defcustom-types-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name default-directory))))
  "Root of the config checkout.")

(defun defcustom-types-test--names ()
  "Return the sorted names of all defcustoms in init.el and lisp/*.el.
Loads any lisp/*.el whose defcustoms aren't defined yet."
  (let (names)
    (dolist (file (cons (expand-file-name "init.el" defcustom-types-test--root)
                        (directory-files
                         (expand-file-name "lisp" defcustom-types-test--root)
                         t "\\.el\\'")))
      (let (file-names)
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward "^[ \t]*(defcustom[ \t\n]+\\(\\(?:\\sw\\|\\s_\\)+\\)" nil t)
            (push (intern (match-string 1)) file-names)))
        (when (and file-names
                   (not (string-suffix-p "/init.el" file))
                   (seq-some (lambda (s) (not (get s 'custom-type))) file-names))
          (condition-case nil (load file nil t) (error nil)))
        (setq names (append file-names names))))
    (sort (delete-dups names) #'string<)))

(defun defcustom-types-test--matches-p (sym value)
  "Non-nil if VALUE matches the `custom-type' of SYM."
  (widget-apply (widget-convert (get sym 'custom-type)) :match value))

(dolist (sym (defcustom-types-test--names))
  (eval
   `(ert-deftest ,(intern (format "defcustom-types/%s" sym)) ()
      (unless (get ',sym 'custom-type)
        (ert-skip "defcustom not loaded in this session"))
      (let ((default (eval (car (get ',sym 'standard-value)) t)))
        (should (defcustom-types-test--matches-p ',sym default)))
      (when (boundp ',sym)
        (should (defcustom-types-test--matches-p ',sym (symbol-value ',sym)))))
   t))

(provide 'defcustom-types-tests)
