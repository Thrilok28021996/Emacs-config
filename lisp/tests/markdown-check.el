;;; markdown-check.el --- Headless acceptance checks for Markdown routing -*- lexical-binding: t; -*-

;;; Commentary:
;;   emacs --batch -Q \
;;     --eval '(setq user-emacs-directory (expand-file-name "~/.emacs.d/"))' \
;;     -l ~/.emacs.d/early-init.el -l ~/.emacs.d/init.el \
;;     -l ~/.emacs.d/lisp/tests/markdown-check.el
;;
;; Builds a real Markdown file in a temporary directory and opens it with
;; markdown-mode, which must load lazily from elpa/.

;;; Code:

(require 'cl-lib)

(defvar my/markdown-failures 0)
(defvar my/markdown-checks 0)

(defun my/markdown-check (label condition &optional detail)
  "Record CHECK number LABEL with CONDITION, printing DETAIL on failure."
  (cl-incf my/markdown-checks)
  (if condition
      (princ (format "PASS  %s\n" label))
    (cl-incf my/markdown-failures)
    (princ (format "FAIL  %s%s\n" label (if detail (format "  [%s]" detail) "")))))

(defvar my/markdown-file (expand-file-name "zz-markdown-check.md" temporary-file-directory))

(when (file-exists-p my/markdown-file) (delete-file my/markdown-file))

;; Laziness: nothing in init.el or the earlier stage checks may load the
;; mode before a Markdown buffer is opened.
(my/markdown-check "markdown-mode is not loaded before a Markdown file is opened"
                   (not (featurep 'markdown-mode)))

(with-temp-file my/markdown-file
  (insert "# Title\n\nSome *markdown* text.\n"))

;; Bind `recentf-exclude' so the temp fixture never lands in recentf state.
(let* ((recentf-exclude '(".*"))
       (buffer (find-file-noselect my/markdown-file)))
  (unwind-protect
      (with-current-buffer buffer
        (my/markdown-check "a .md buffer uses markdown-mode"
                           (eq major-mode 'markdown-mode) (format "%S" major-mode))
        (my/markdown-check "markdown-mode is loaded after opening a .md file"
                           (featurep 'markdown-mode))
        (font-lock-ensure)
        (my/markdown-check "the heading gets markdown font-lock"
                           (text-property-any (point-min) (point-max)
                                             'face 'markdown-header-face-1))
        (kill-buffer))
    (when (file-exists-p my/markdown-file) (delete-file my/markdown-file))))

(princ (format "\n%d checks, %d failures\n" my/markdown-checks my/markdown-failures))
(when (> my/markdown-failures 0)
  (kill-emacs 1))

;;; markdown-check.el ends here
