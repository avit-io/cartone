;;; libro.el --- The examples of the book, evaluated  -*- lexical-binding: t; -*-

;;; Commentary:
;; The book (libro/*.org) shows examples with what Emacs answered under them, in the #+RESULTS:
;; that Org writes.  The answers are not typed by hand: this file evaluates every block again,
;; with cartone and the shop of the book loaded, and either writes the answers back (make
;; libro) or checks that they are still the ones written (the test `cartone-libro-is-current').  So the text cannot drift away
;; from the code.  The tool comes from Intonaco (github.com/avit-io/intonaco).
;;
;;   emacs --batch -Q -L SINOPIA -L lisp -L examples -l tools/libro.el -f cartone-libro-update

;;; Code:

(require 'org)
(require 'ob-emacs-lisp)
(require 'subr-x)                       ; named-let
(require 'cartone)
(require 'cartone-check)
(require 'cartone-graph)
(require 'cartone-spolvero)
(require 'cartone-plan)
(require 'cartone-explain)
(require 'cartone-shop)

(defconst cartone-libro-dir
  (expand-file-name "../libro/" (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the book.")

(defun cartone-libro-files ()
  "The chapters of the book, in order."
  (directory-files cartone-libro-dir t "\\.org\\'"))

(defun cartone-libro--evaluated (file)
  "The text of FILE with every block evaluated again, as a string."
  (with-temp-buffer
    (insert-file-contents file)
    ;; As if visiting the file, as the reader does: the same name, and libro/ as the directory.
    (rename-buffer (file-name-nondirectory file) t)
    (setq buffer-file-name file
          default-directory (file-name-directory file))
    ;; Docstrings quote as written, whatever the locale: curved quotes come and go with it.
    ;; An answer of more than one line is an example block, so no line of it is an empty
    ;; ": "; and no blank line follows the block, as Org of Emacs 31 writes it, whatever the
    ;; Org that evaluates.
    (let ((org-confirm-babel-evaluate nil)
          (org-babel-min-lines-for-block-output 2)
          (text-quoting-style 'grave))
      (delay-mode-hooks (org-mode))
      (condition-case err
          (org-babel-execute-buffer)
        (error (error "%s, line %d: %s" (file-name-nondirectory file)
                      (line-number-at-pos) (error-message-string err)))))
    (goto-char (point-min))
    (while (re-search-forward "^#\\+end_example\n\n" nil t)
      (replace-match "#+end_example\n" t t))
    (set-buffer-modified-p nil)
    (setq buffer-file-name nil)
    (buffer-string)))

(defun cartone-libro-update ()
  "Evaluate every block of the book and write the answers into its files."
  (dolist (file (cartone-libro-files))
    (let ((text (cartone-libro--evaluated file)))
      (with-temp-file file (insert text))
      (message "%s" (file-name-nondirectory file)))))

(defun cartone-libro--first-difference (file)
  "Nil if the answers written in FILE are what Emacs answers now.
Otherwise a string: the first line that differs, as written and as evaluated."
  (named-let next ((written (split-string (with-temp-buffer (insert-file-contents file) (buffer-string))
                                         "\n"))
                   (now (split-string (cartone-libro--evaluated file) "\n"))
                   (line 1))
    (cond ((and (null written) (null now)) nil)
          ((and written now (string= (car written) (car now)))
           (next (cdr written) (cdr now) (1+ line)))
          (t (format "%s:%d\n  written: %s\n  now:     %s"
                     (file-name-nondirectory file) line (car written) (car now))))))

(defun cartone-libro-check ()
  "Exit with an error if some chapter has stale answers (for batch use).
Prints, for each such chapter, the first line that differs."
  (let ((stale (remq nil (mapcar #'cartone-libro--first-difference (cartone-libro-files)))))
    (princ (if stale (mapconcat #'identity stale "\n") "the book is current"))
    (terpri)
    (kill-emacs (if stale 1 0))))

(provide 'libro)
;;; libro.el ends here
