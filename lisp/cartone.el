;;; cartone.el --- Systems by wiring, lowered to Kubernetes  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A cartone is the drawing at full size; the spolvero carries it to the wall as dots, and the
;; painter joins them.  Here the drawing is a system, wired from parts, and the dots are the
;; resources of Kubernetes: the controllers join them.  The resources are where a system is
;; lowered to, not what one writes.
;;
;; A term is a unit, a workload with its ports; a raw, what is not ours to run, resources given as
;; they are and addresses that are elsewhere; or a box: parts and the wires between them.  A
;; port provides or requires, and speaks one protocol.  Inside a box a wire goes from a source
;; to a sink: a source is what a part provides or what the box requires, (PART PORT) or
;; (self PORT); a sink is what a part requires or what the box provides.  Each sink is fed by
;; one wire; a source feeds as many as it likes.  To who uses it a box is like a unit: an
;; interface, and nothing else is seen.  This is the operad of wiring diagrams: a box in the
;; place of a part is its composition, and `cartone-inline' undoes one.
;;
;; This file is the syntax: the terms, their interfaces, the fold, and the two ways of changing
;; a term in place, `cartone-update-box' and `cartone-inline'.  What is wrong with a term is
;; `cartone-check'; its graph `cartone-graph'; its resources `cartone-spolvero'; the plan from
;; one graph to another `cartone-plan'; what the cluster says back `cartone-explain'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)

;;;; Terms

(defconst cartone-protocols '(http https postgres redis)
  "The protocols a port may speak.")

(defun cartone-told (tells host number)
  "The variables that TELLS, ((VARIABLE VALUE)...), gives to who requires a port.
The provider is at HOST and NUMBER.  A VALUE is :host, :port, or
\(:text PART...), its parts as one string: strings, :host and :port."
  (cl-labels ((say (value)
                (pcase-exhaustive value
                  (:host host)
                  (:port (number-to-string number))
                  ((pred stringp) value)
                  (`(:text . ,parts) (mapconcat #'say parts "")))))
    (seq-map (pcase-lambda (`(,variable ,value)) (cons variable (say value))) tells)))

(defun cartone-unit (name image replicas provides requires settings)
  "The unit NAME: a workload of IMAGE, in REPLICAS.
PROVIDES are (PORT PROTOCOL NUMBER), REQUIRES (PORT PROTOCOL TELL...), each TELL
\(VARIABLE VALUE), how its program is told where the port is: see `cartone-told'.
SETTINGS are (SETTING . VALUE), what it asks for itself: see `cartone-settings'."
  (list 'unit name image replicas provides requires settings))

(defun cartone-box (name provides requires parts wires)
  "The box NAME: PARTS and the WIRES between them.
It is seen from outside as PROVIDES and REQUIRES.
PROVIDES and REQUIRES are (PORT PROTOCOL); a wire is (SOURCE SINK).  What the
box at the top provides may have WORDS for the world, (PORT PROTOCOL WORDS...):
see `cartone-port-words'."
  (list 'box name provides requires parts wires))

(defun cartone-raw (name resources provides)
  "The raw NAME: RESOURCES given as they are, and what they PROVIDE.
RESOURCES are alists, as Kubernetes has them, with references: see
`cartone-map-refs'.  PROVIDES are (PORT PROTOCOL NUMBER HOST)."
  (list 'raw name resources provides))

(defconst cartone-term
  (sinopia-data 'cartone-term
                '((unit name image replicas provides requires settings)
                  (box name provides requires parts wires)
                  (raw name resources provides))
                (list #'cartone-unit #'cartone-box #'cartone-raw))
  "The card of the terms: a unit, a box or a raw.")

(defconst cartone-unit-words '(:image :replicas :provides :requires)
  "The words of a unit that are not settings.")

(defun cartone-unit* (name &rest words)
  "The unit NAME, with WORDS: :image, :replicas, :provides, :requires.
Any other word is a setting: :env, :resources and the others of
`cartone-settings'.  Of a word given twice the first counts, so a function
may put its own after those it is given, for when they are not."
  (let (settings)
    (cl-loop for (word value) on words by #'cddr
             unless (keywordp word) do (error "Not a word of the unit %s: %S" name word)
             unless (memq word cartone-unit-words)
             do (let ((setting (intern (substring (symbol-name word) 1))))
                  (unless (assq setting settings) (push (cons setting value) settings))))
    (cartone-unit name (plist-get words :image)
                  (if (plist-member words :replicas) (plist-get words :replicas) 1)
                  (plist-get words :provides) (plist-get words :requires)
                  (nreverse settings))))

(cl-defun cartone-box* (name &key provides requires parts wires)
  "The box NAME, with words: :provides, :requires, :parts, :wires."
  (cartone-box name provides requires parts wires))

(cl-defun cartone-raw* (name &key resources provides)
  "The raw NAME, with words: :resources, :provides."
  (cartone-raw name resources provides))

(defun cartone-name (term)
  "The name of TERM."
  (nth 1 term))

(defun cartone-interface (term)
  "The interface of TERM: (PROVIDES . REQUIRES).
Each is a list of (PORT PROTOCOL)."
  (pcase-let ((`(,provides . ,requires)
               (pcase term
                 (`(unit ,_ ,_ ,_ ,provides ,requires ,_) (cons provides requires))
                 (`(raw ,_ ,_ ,provides) (list provides))
                 (`(box ,_ ,provides ,requires ,_ ,_) (cons provides requires)))))
    (let ((seen (pcase-lambda (`(,port ,protocol . ,_)) (list port protocol))))
      (cons (seq-map seen provides) (seq-map seen requires)))))

(defun cartone-closed-p (term)
  "Whether TERM requires nothing: it is a system, and it can be lowered."
  (null (cdr (cartone-interface term))))

(defun cartone-part (box name)
  "The part NAME of BOX, or nil."
  (seq-find (lambda (part) (eq (cartone-name part) name)) (nth 4 box)))

(defun cartone-path-text (path)
  "PATH as it is written to a person: shop/payments."
  (mapconcat #'symbol-name path "/"))

;;;; References

(defun cartone-map-refs (function value)
  "VALUE, of a resource of a raw, with FUNCTION applied to its references.
A raw does not write again the names that Cartone makes.  In the place of a
value it may say (:name PART), the name of the resources of the unit PART
beside it; (:namespace), the namespace they are all in; or (:self), the name
its own resources have when they say none.  A value may be made of them:
\(:text PART...) is its parts as one string, and (:json VALUE) is VALUE as a
document of JSON, in a string."
  (pcase value
    ((or `(:name ,_) '(:namespace) '(:self)) (funcall function value))
    ((and `(:text . ,parts) (guard (proper-list-p parts)))
     (cons :text (seq-map (lambda (part) (cartone-map-refs function part)) parts)))
    (`(:json ,document) (list :json (cartone-map-refs function document)))
    ((pred vectorp) (vconcat (seq-map (lambda (item) (cartone-map-refs function item)) value)))
    ((pred consp) (seq-map (lambda (field)
                             (if (consp field)
                                 (cons (car field) (cartone-map-refs function (cdr field)))
                               field))
                           value))
    (_ value)))

(defun cartone-map-names (function resources)
  "RESOURCES with FUNCTION applied to what each (:name PART) names."
  (seq-map (lambda (resource)
             (cartone-map-refs (pcase-lambda ((and ref `(,what . ,named)))
                                 (if (eq what :name) (list :name (funcall function (car named))) ref))
                               resource))
           resources))

;;;; The fold

(defun cartone-fold (unit box raw term &optional path)
  "TERM read by the algebra of UNIT, BOX and RAW, below PATH.
UNIT takes the path of a unit and the unit, and RAW those of a raw; BOX the
path of a box, the box, and the reading of each part, as an alist from its
name."
  (let ((path (append path (list (cartone-name term)))))
    (pcase term
      (`(unit . ,_) (funcall unit path term))
      (`(raw . ,_) (funcall raw path term))
      (`(box ,_ ,_ ,_ ,parts ,_)
       (funcall box path term
                (seq-map (lambda (part) (cons (cartone-name part) (cartone-fold unit box raw part path)))
                         parts))))))

(defun cartone-boxes (term)
  "The paths of the boxes of TERM, outer first."
  (cartone-fold (lambda (_ _) nil)
                (lambda (path _ readings) (cons path (seq-mapcat #'cdr readings)))
                (lambda (_ _) nil)
                term))

;;;; Changing a term in place

(defun cartone-box-at (term path)
  "The box of TERM at PATH, which starts with the name of TERM; or nil."
  (cond ((equal path (list (cartone-name term))) term)
        ((and (eq (car term) 'box) (eq (car path) (cartone-name term)))
         (let ((part (cartone-part term (cadr path))))
           (and part (cartone-box-at part (cdr path)))))))

(defun cartone-update-box (term path function)
  "TERM with the box at PATH replaced by FUNCTION of it.
PATH starts with the name of TERM."
  (cond ((equal path (list (cartone-name term))) (funcall function term))
        ((and (eq (car term) 'box) (eq (car path) (cartone-name term)))
         (pcase-let ((`(box ,name ,provides ,requires ,parts ,wires) term))
           (cartone-box name provides requires
                        (seq-map (lambda (part)
                                   (if (eq (cartone-name part) (cadr path))
                                       (cartone-update-box part (cdr path) function)
                                     part))
                                 parts)
                        wires)))
        (t term)))

(defun cartone-inline (term name)
  "The box TERM with its part NAME, a box, opened.
Its parts become parts of TERM.
A part X of NAME is called NAMEX.  The graph is the same, with the paths
read flat (`cartone-flat'): the wiring is associative."
  (pcase-let* ((`(box ,outer ,provides ,requires ,parts ,wires) term)
               (`(box ,_ ,_ ,_ ,inner-parts ,inner-wires) (cartone-part term name))
               (renamed (lambda (part) (intern (format "%s%s" name part))))
               (rename (lambda (end)
                         (pcase end
                           (`(self ,_) end)
                           (`(,part ,port) (list (funcall renamed part) port))))))
    (cl-labels ((outside-source (port)
                  (car (seq-find (lambda (wire) (equal (cadr wire) (list name port))) wires)))
                (outside-sinks (port)
                  (seq-keep (pcase-lambda (`(,from ,to)) (and (equal from (list name port)) to))
                            wires)))
      (cartone-box
       outer provides requires
       (append (seq-remove (lambda (p) (eq (cartone-name p) name)) parts)
               (seq-map (lambda (p)
                          (let ((new (funcall renamed (cartone-name p))))
                            (pcase p
                              (`(raw ,_ ,resources ,provides)
                               (cartone-raw new (cartone-map-names renamed resources) provides))
                              (_ (append (list (car p) new) (cddr p))))))
                        inner-parts))
       (append
        (seq-remove (lambda (wire) (or (eq (car (car wire)) name) (eq (car (cadr wire)) name))) wires)
        (seq-mapcat
         (pcase-lambda (`(,from ,to))
           (let ((sources (pcase from
                            (`(self ,port) (list (outside-source port)))
                            (_ (list (funcall rename from)))))
                 (sinks (pcase to
                          (`(self ,port) (outside-sinks port))
                          (_ (list (funcall rename to))))))
             (seq-mapcat (lambda (source) (seq-map (lambda (sink) (list source sink)) sinks))
                         sources)))
         inner-wires))))))

(defun cartone-flat (path)
  "PATH below the system, as one name, as `cartone-inline' names the parts.
\(shop payments api) is paymentsapi."
  (if (equal path '(world)) "world" (mapconcat #'symbol-name (cdr path) "")))

;;;; The term as it is written

(defun cartone-source (term &optional indent)
  "TERM as it is written, with the words of `cartone-unit*' and its like.
INDENT is the column it starts at, for the lines after the first."
  (let* ((indent (or indent 0))
         (pad (make-string (+ indent 2) ?\s))
         (quoted (lambda (value)
                   (concat (if (and value (or (consp value) (symbolp value))) "'" "")
                           (prin1-to-string value)))))
    (pcase term
      (`(unit ,name ,image ,replicas ,provides ,requires ,settings)
       (concat (format "(cartone-unit* '%s :image %S" name image)
               (if (eql replicas 1) "" (format " :replicas %s" replicas))
               (if provides (format "\n%s:provides %s" pad (funcall quoted provides)) "")
               (if requires (format "\n%s:requires %s" pad (funcall quoted requires)) "")
               (mapconcat (pcase-lambda (`(,setting . ,value))
                            (format "\n%s:%s %s" pad setting (funcall quoted value)))
                          settings "")
               ")"))
      (`(raw ,name ,resources ,provides)
       (concat (format "(cartone-raw* '%s" name)
               (if resources (format "\n%s:resources %s" pad (funcall quoted resources)) "")
               (if provides (format "\n%s:provides %s" pad (funcall quoted provides)) "")
               ")"))
      (`(box ,name ,provides ,requires ,parts ,wires)
       (let ((list-pad (make-string (+ indent 15) ?\s))
             (wire-pad (make-string (+ indent 11) ?\s)))
         (concat (format "(cartone-box* '%s" name)
                 (if provides (format "\n%s:provides %s" pad (funcall quoted provides)) "")
                 (if requires (format "\n%s:requires %s" pad (funcall quoted requires)) "")
                 (if parts
                     (format "\n%s:parts (list %s)" pad
                             (mapconcat (lambda (part) (cartone-source part (+ indent 15)))
                                        parts (concat "\n" list-pad)))
                   "")
                 (if wires
                     (format "\n%s:wires '(%s)" pad
                             (mapconcat #'prin1-to-string wires (concat "\n" wire-pad)))
                   "")
                 ")"))))))

(provide 'cartone)
;;; cartone.el ends here
