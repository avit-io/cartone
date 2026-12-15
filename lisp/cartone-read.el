;;; cartone-read.el --- Cartone written in a file, and closed  -*- lexical-binding: t; -*-

;;; Commentary:
;; A file of Cartone is data.  It is read, and nothing in it is evaluated as Lisp: it may come
;; from a repository whose writers are not those of the machine that reads it.
;;
;;   (define common (:grace 30))
;;   (define (service name version)
;;     (unit ,name :image ,(text "shop/" name ":" version) ,@common))
;;   (system (env version)
;;     (box shop :parts (,(service 'web version))
;;               :provides ((www http :hosts (,(case env ("prod" "shop.example") (else "shop.test")))))
;;               ...))
;;
;; Everything stands for itself, and after a comma something is computed: a name, the call of
;; something defined, or one of `cartone-read-forms'.  What comes out is data again, and from it
;; the term is built, with (unit NAME WORDS...), (box NAME WORDS...) and (raw NAME WORDS...):
;; the words are those of `cartone-unit*' and its like.
;;
;; A definition sees only those before it, so nothing calls itself and reading always ends.
;; How much is computed is bounded too.  There are no files, no processes and no network.
;;
;; The wall of a cluster has a file of its own, (wall ENTRANCE...), since it is not of who
;; writes the system.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-check)

(defvar cartone--read-at '(cartone)
  "Where in the file the reading is, as a path.")

(defvar cartone--read-fuel 0
  "How much may still be read and computed.")

(defconst cartone-read-fuel 200000
  "How much a file may make Cartone read and compute, in values.")

(defconst cartone-read-forms '(text case quote \`)
  "What may be computed after a comma, besides what the file defines.")

(defun cartone--refuse (found why)
  "Signal that FOUND, in the file, is not Cartone, and WHY."
  (let ((print-length 6) (print-level 4) (print-circle t))
    (cartone-ensure (list (cartone-problem 'not-cartone :at cartone--read-at
                                           :found (truncate-string-to-width (prin1-to-string found) 200 nil nil t)
                                           :why why)))))

(defun cartone--spend ()
  "Count one value, and stop if they are too many."
  (when (< (cl-decf cartone--read-fuel) 0)
    (cartone--refuse '... "It is too big, or goes round: a file of Cartone is read in a bounded time.")))

;;;; From the text to data

(defun cartone--plain (value)
  "VALUE, as `read' gave it, if it is data and no other object of Lisp."
  (cartone--spend)
  (cond ((stringp value) (substring-no-properties value))
        ((or (symbolp value) (numberp value)) value)
        ((vectorp value) (vconcat (mapcar #'cartone--plain value)))
        ((consp value)
         (let (items)
           (while (consp value)
             (push (cartone--plain (pop value)) items))
           (nconc (nreverse items) (and value (cartone--plain value)))))
        (t (cartone--refuse value "It is an object of Lisp, and a file has only strings, numbers, symbols, lists and vectors."))))

(defun cartone--read-forms (text file)
  "The forms of TEXT, each (AT FORM), where AT says the line in FILE."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (forms)
      (while (progn (with-syntax-table emacs-lisp-mode-syntax-table (forward-comment (point-max)))
                    (not (eobp)))
        (let ((cartone--read-at (list (intern (format "%s:%d" file (line-number-at-pos))))))
          (push (list cartone--read-at
                      (cartone--plain
                       (condition-case err (read (current-buffer))
                         (end-of-file (cartone--refuse (buffer-substring (pos-bol) (pos-eol))
                                                       "What starts here is not closed: a parenthesis or a quote is missing."))
                         (invalid-read-syntax (cartone--refuse (cadr err) "It cannot be read, on this line or below.")))))
                forms)))
      (nreverse forms))))

;;;; Filling

(defun cartone--mark-p (mark value)
  "Whether VALUE is (MARK X), as a comma is read."
  (and (eq (car-safe value) mark) (consp (cdr value)) (null (cddr value))))

(defun cartone--fill (template names)
  "TEMPLATE with what follows its commas computed, with NAMES."
  (cartone--spend)
  (cond ((cartone--mark-p '\, template) (cartone--compute (cadr template) names))
        ((vectorp template) (vconcat (cartone--fill-items (append template nil) names)))
        ((consp template) (cartone--fill-items template names))
        (t template)))

(defun cartone--fill-items (items names)
  "The list ITEMS filled with NAMES: its items, those it splices, and its tail."
  (let (filled)
    (while (and (consp items) (not (cartone--mark-p '\, items)))
      (let ((item (pop items)))
        (if (cartone--mark-p '\,@ item)
            (let ((more (cartone--compute (cadr item) names)))
              (unless (proper-list-p more) (cartone--refuse item "What ,@ puts in is a list, and this is not."))
              (dolist (one more) (cartone--spend) (push one filled)))
          (push (cartone--fill item names) filled))))
    (nconc (nreverse filled) (and items (cartone--fill items names)))))

(defun cartone--named (name names)
  "What NAME is in NAMES: (value VALUE) or (function PARAMETERS BODY NAMES)."
  (or (alist-get name names)
      (let ((known (append (seq-map #'car names) cartone-read-forms)))
        (cartone-ensure (list (cartone-problem 'no-name :at cartone--read-at :name name :names known
                                               :guess (and (symbolp name) (cartone-guess name known))))))))

(defun cartone--compute (form names)
  "What FORM, after a comma, is, with NAMES."
  (cartone--spend)
  (pcase form
    ((or (pred stringp) (pred numberp) (pred keywordp) 't 'nil) form)
    ((pred symbolp)
     (pcase (cartone--named form names)
       (`(value ,value) value)
       (_ (cartone--refuse form "It is defined with parameters: it is called, (NAME VALUE...)."))))
    ((and `(quote ,data) (guard (cartone--mark-p 'quote form))) data)
    ((guard (cartone--mark-p '\` form)) (cartone--fill (cadr form) names))
    ((and `(text . ,parts) (guard (proper-list-p parts)))
     (mapconcat (lambda (part)
                  (let ((value (cartone--compute part names)))
                    (if (and value (or (stringp value) (numberp value) (symbolp value))) (format "%s" value)
                      (cartone--refuse part "In a text go strings, numbers and symbols."))))
                parts ""))
    (`(case ,subject . ,branches) (cartone--case form (cartone--compute subject names) branches names))
    ((and `(,(and name (pred symbolp)) . ,values) (guard (proper-list-p values)))
     (pcase (cartone--named name names)
       (`(function ,parameters ,body ,before)
        (unless (= (length parameters) (length values))
          (cartone--refuse form (format "%s wants %d values: %s." name (length parameters) parameters)))
        (cartone--fill body (append (seq-mapn (lambda (parameter value)
                                                (list parameter 'value (cartone--compute value names)))
                                              parameters values)
                                    before)))
       (_ (cartone--refuse form (format "%s is defined without parameters: it is written alone." name)))))
    (_ (cartone--refuse form "After a comma goes a name, or a call."))))

(defun cartone--case (form subject branches names)
  "The branch, among BRANCHES of FORM, of the value SUBJECT, with NAMES."
  (let ((branch (seq-find (lambda (branch)
                            (unless (and (proper-list-p branch) (= (length branch) 2))
                              (cartone--refuse branch "A branch of case is (VALUE RESULT), or (else RESULT)."))
                            (or (eq (car branch) 'else) (equal (car branch) subject)))
                          branches)))
    (if branch (cartone--compute (cadr branch) names)
      (cartone--refuse form (format "No branch is for %S, and there is no else." subject)))))

;;;; From data to terms

(defun cartone--build-words (form known)
  "The words of FORM, (HEAD NAME WORDS...), that has those KNOWN, or any if t."
  (pcase form
    ((and `(,_ ,(and name (pred symbolp)) . ,words)
          (guard (and name (proper-list-p words) (zerop (% (length words) 2)))))
     (pcase-dolist (`(,word ,_) (seq-partition words 2))
       (unless (and (keywordp word) (or (eq known t) (memq word known)))
         (cartone--refuse word (format "It is not a word of a %s%s." (car form)
                                       (if (eq known t) "" (format ": they are %s" (cartone--list known)))))))
     words)
    (_ (cartone--refuse form "It is (unit NAME WORDS...), and so for box and raw: a name, and words that start with a colon, each with its value."))))

(defun cartone--build-list (value row-p wants)
  "VALUE, if it is a list of what satisfies ROW-P; WANTS says what that is."
  (unless (proper-list-p value) (cartone--refuse value (format "It is to be a list of %s." wants)))
  (dolist (row value value)
    (unless (funcall row-p row) (cartone--refuse row (format "It is to be %s." wants)))))

(defun cartone--port-p (row)
  "Whether ROW starts as a port, (PORT PROTOCOL ...)."
  (and (proper-list-p row) (cdr row) (car row) (symbolp (car row)) (cadr row) (symbolp (cadr row))))

(defun cartone-build (form)
  "The term that FORM, data, is: (unit NAME WORDS...), (box ...) or (raw ...)."
  (let ((requires (lambda (words)
                    (cartone--build-list (plist-get words :requires)
                                         (lambda (row) (and (cartone--port-p row) (null (cddr row))))
                                         "(PORT PROTOCOL)"))))
    (pcase (car-safe form)
      ('unit (let ((words (cartone--build-words form t)))
               (cartone--build-list (plist-get words :provides)
                                    (lambda (row) (and (cartone--port-p row) (= (length row) 3)
                                                       (integerp (nth 2 row)) (< 0 (nth 2 row) 65536)))
                                    "(PORT PROTOCOL NUMBER)")
               (funcall requires words)
               (apply #'cartone-unit* (cadr form) words)))
      ('raw (let ((words (cartone--build-words form '(:resources :provides))))
              (cartone--build-list (plist-get words :provides) #'cartone--port-p "(PORT PROTOCOL NUMBER HOST)")
              (cartone--build-list (plist-get words :resources) #'consp "resources")
              (apply #'cartone-raw* (cadr form) words)))
      ('box (let ((words (cartone--build-words form '(:provides :requires :parts :wires))))
              (cartone-box (cadr form)
                           (cartone--build-list (plist-get words :provides) #'cartone--port-p "(PORT PROTOCOL WORDS...)")
                           (funcall requires words)
                           (seq-map #'cartone-build
                                    (cartone--build-list (plist-get words :parts) #'consp "parts: units, boxes and raws"))
                           (cartone--build-list (plist-get words :wires) #'consp "(SOURCE SINK)"))))
      (_ (cartone--refuse form "It is not a term: a term is a unit, a box or a raw.")))))

(defun cartone-write (term)
  "TERM as data, as it is in a file: `cartone-build' gives it back."
  (cl-flet ((words (&rest words)
              (seq-mapcat (pcase-lambda (`(,word ,value)) (and value (list word value))) (seq-partition words 2))))
    (pcase term
      (`(unit ,name ,image ,replicas ,provides ,requires ,settings)
       `(unit ,name :image ,image :replicas ,replicas ,@(words :provides provides :requires requires)
              ,@(seq-mapcat (pcase-lambda (`(,setting . ,value)) (list (intern (format ":%s" setting)) value)) settings)))
      (`(raw ,name ,resources ,provides)
       `(raw ,name ,@(words :resources resources :provides provides)))
      (`(box ,name ,provides ,requires ,parts ,wires)
       `(box ,name ,@(words :provides provides :requires requires :parts (seq-map #'cartone-write parts) :wires wires))))))

;;;; The files

(defun cartone--name-p (name)
  "Whether NAME can be defined."
  (and name (symbolp name) (not (keywordp name)) (not (eq name t))
       (not (memq name (append '(else \, \,@) cartone-read-forms)))))

(defun cartone--parameters (form parameters)
  "PARAMETERS of FORM, if they are names, each once."
  (if (and (proper-list-p parameters) (seq-every-p #'cartone--name-p parameters)
           (equal parameters (seq-uniq parameters)))
      parameters
    (cartone--refuse form "The parameters are names, each once, and not those of the language.")))

(defun cartone--define (form names)
  "NAMES with what FORM, a definition, defines."
  (pcase form
    (`(define (,name . ,parameters) ,body)
     (unless (and (cartone--name-p name) (not (assq name names))) (cartone--refuse name "It cannot be defined here: it is of the language, or already there."))
     (cons (list name 'function (cartone--parameters form parameters) body names) names))
    (`(define ,name ,body)
     (unless (and (cartone--name-p name) (not (assq name names))) (cartone--refuse name "It cannot be defined here: it is of the language, or already there."))
     (cons (list name 'value (cartone--fill body names)) names))
    (_ (cartone--refuse form "A definition is (define NAME DATA) or (define (NAME PARAMETER...) DATA)."))))

(defmacro cartone--bounded (&rest body)
  "BODY, with what it may spend; nesting too deep is a problem as any other."
  (declare (indent 0))
  `(let ((cartone--read-fuel cartone-read-fuel))
     (condition-case nil (progn ,@body)
       (excessive-lisp-nesting (cartone--refuse '... "It is nested too deep.")))))

(defun cartone-read-system (text file given)
  "The system that TEXT, of FILE, writes, with its parameters GIVEN.
GIVEN is an alist from the parameter to its value, a string."
  (cartone--bounded
    (let (names system)
      (pcase-dolist (`(,at ,form) (cartone--read-forms text file))
        (let ((cartone--read-at at))
          (when system (cartone--refuse form "It comes after the system, which is the last thing in the file."))
          (pcase form
            (`(define . ,_) (setq names (cartone--define form names)))
            (`(system ,parameters ,body)
             (cartone--parameters form parameters)
             (let ((missing (seq-remove (lambda (p) (assq p given)) parameters))
                   (extra (seq-remove (lambda (p) (memq p parameters)) (seq-map #'car given))))
               (when (or missing extra)
                 (cartone-ensure (list (cartone-problem 'parameters :at at :wanted parameters :missing missing :extra extra)))))
             (setq system (cartone-build
                           (cartone--fill body (append (seq-map (pcase-lambda (`(,name . ,value)) (list name 'value value)) given)
                                                       names)))))
            (_ (cartone--refuse form "A file has (define ...), and at the end (system (PARAMETER...) TERM).")))))
      (or system
          (let ((cartone--read-at (list (intern file))))
            (cartone--refuse nil "There is no system in it: (system (PARAMETER...) TERM)."))))))

(defun cartone-read-wall (text file)
  "The wall that TEXT, of FILE, writes."
  (cartone--bounded
    (pcase (cartone--read-forms text file)
      (`((,at (wall . ,entrances)))
       (let ((cartone--read-at at))
         (cartone--build-list entrances (lambda (e) (and (consp e) (car e) (symbolp (car e)))) "(ENTRANCE WORDS...)")))
      (_ (let ((cartone--read-at (list (intern file))))
           (cartone--refuse nil "The file of a wall has one thing: (wall ENTRANCE...)."))))))

;;;; The texts

(cartone-deftext not-cartone "not Cartone" (found why)
  "This is not right:"
  (list 'code found)
  why)

(cartone-deftext no-name "no such name" (name names guess)
  (format "Nothing here is called %s. A definition sees those before it; the names are %s." name (cartone--list names))
  (and guess (format "Did you mean %s?" guess)))

(cartone-deftext parameters "the parameters do not match" (wanted missing extra)
  (format "The system wants %s." (if wanted (cartone--list wanted) "no parameters"))
  (and missing (format "Not given: %s." (cartone--list missing)))
  (and extra (format "Given, and not wanted: %s." (cartone--list extra))))

(provide 'cartone-read)
;;; cartone-read.el ends here
