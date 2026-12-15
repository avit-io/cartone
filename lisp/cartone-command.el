;;; cartone-command.el --- The command cartone  -*- lexical-binding: t; -*-

;;; Commentary:
;;   cartone render DIR [NAME=VALUE...]        the resources of the system in DIR, as YAML
;;   cartone plan OLD NEW [NAME=VALUE...]      what changes from the system in OLD to that in NEW
;;
;; A system is the file cartone.eld of its directory, read by `cartone-read': nothing in it is
;; evaluated.  Beside it, given.eld has its parameters, (given (version "1.4.2")): who releases
;; writes that file and no other, and each side of a plan has its own.  A parameter written on
;; the command line counts over it.  The cluster is the file that CARTONE_WALL names, if it
;; does: its wall, and what it defines for its systems.  Argo CD gives the parameters of an
;; Application in ARGOCD_APP_PARAMETERS, and they count as those written.
;;
;; The standard output has the answer and nothing else; what is wrong goes to the standard
;; error, in the words of the term.  It ends with 0, 1 if the system is wrong, 2 if the command.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'cartone-read)
(require 'cartone-graph)
(require 'cartone-export)
(require 'cartone-plan)

(define-error 'cartone-usage "The command is not right")

(defun cartone--usage (format &rest arguments)
  "Signal that the command is not right: FORMAT, with ARGUMENTS."
  (signal 'cartone-usage (list (apply #'format format arguments))))

(defun cartone--file-text (file)
  "The text of FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (condition-case nil (insert-file-contents file)
        (file-error (cartone--usage "The file %s cannot be read." file))))
    (buffer-string)))

(defun cartone--argo-parameters (text)
  "The parameters in TEXT, as Argo CD says them: JSON, a list of name and string."
  (condition-case nil
      (seq-map (lambda (parameter)
                 (let-alist parameter
                   (unless (and (stringp .name) (stringp .string)) (error "Not a string"))
                   (cons (intern .name) .string)))
               (json-parse-string (if (string-empty-p text) "[]" text) :object-type 'alist :null-object nil))
    (error (cartone--usage "ARGOCD_APP_PARAMETERS is to be a list of parameters, each with a name and a string."))))

(defun cartone--written-parameters (words)
  "The parameters that WORDS, each NAME=VALUE, say."
  (seq-map (lambda (word)
             (if (string-match "\\`\\([^=]+\\)=\\(\\(?:.\\|\n\\)*\\)\\'" word)
                 (cons (intern (match-string 1 word)) (match-string 2 word))
               (cartone--usage "%s is not a parameter: a parameter is NAME=VALUE." word)))
           words))

(defun cartone--given (words)
  "All the parameters given, in WORDS and by Argo CD, each once."
  (let* ((given (append (cartone--written-parameters words)
                        (cartone--argo-parameters (or (getenv "ARGOCD_APP_PARAMETERS") ""))))
         (names (seq-map #'car given)))
    (unless (equal names (seq-uniq names)) (cartone--usage "A parameter is given twice."))
    given))

(defun cartone--graph-in (directory given)
  "The graph of the system in DIRECTORY, with the parameters GIVEN.
Those that its given.eld gives count too, where GIVEN does not say."
  (let* ((wall (getenv "CARTONE_WALL"))
         (cluster (and wall (not (string-empty-p wall))
                       (cartone-read-cluster (cartone--file-text wall) (file-name-nondirectory wall))))
         (file (expand-file-name "given.eld" directory))
         (written (and (file-exists-p file) (cartone-read-given (cartone--file-text file) "given.eld"))))
    (cartone-graph (cartone-read-system (cartone--file-text (expand-file-name "cartone.eld" directory)) "cartone.eld"
                                        (append given (seq-remove (lambda (one) (assq (car one) given)) written))
                                        (plist-get cluster :names))
                   (plist-get cluster :wall) (plist-get cluster :boxes))))

(defun cartone-plan-text (plan)
  "PLAN as a person reads it, a line for each resource."
  (if (null plan) "nothing changes\n"
    (mapconcat (pcase-lambda (`(,what ,refs . ,_))
                 (mapconcat (lambda (ref) (format "%-8s %s\n" what ref)) refs ""))
               plan "")))

(defun cartone-run (arguments)
  "What the command answers to ARGUMENTS, as a string."
  (pcase arguments
    (`("render" ,directory . ,words)
     (concat (cartone-yaml (cartone-export (cartone--graph-in directory (cartone--given words)))) "\n"))
    (`("plan" ,old ,new . ,words)
     (let ((given (cartone--given words)))
       (cartone-plan-text
        (cartone-plan (if (file-exists-p (expand-file-name "cartone.eld" old)) (cartone--graph-in old given) cartone-nothing)
                      (cartone--graph-in new given)))))
    (_ (cartone--usage "cartone render DIR [NAME=VALUE...], or cartone plan OLD NEW [NAME=VALUE...]."))))

(defun cartone-command ()
  "Answer the command line, after its --, and end."
  (let ((arguments (remove "--" command-line-args-left))
        (coding-system-for-write 'utf-8-unix)
        (locale-coding-system 'utf-8-unix)
        (code 0))
    (setq command-line-args-left nil)
    (let ((answer (condition-case err (cartone-run arguments)
                    (cartone-wrong (setq code 1) (cartone-report (cadr err)))
                    (cartone-usage (setq code 2) (cadr err))
                    ;; Not a problem we know how to say: still an error, and no half answer.
                    (error (setq code 1) (format "Cartone itself failed: %s" (error-message-string err))))))
      (if (zerop code) (send-string-to-terminal answer)
        (message "%s" answer)))
    (kill-emacs code)))

(provide 'cartone-command)
;;; cartone-command.el ends here
