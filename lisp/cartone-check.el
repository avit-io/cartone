;;; cartone-check.el --- What is wrong with a term, said so that it can be mended  -*- lexical-binding: t; -*-

;;; Commentary:
;; Kubernetes says what is wrong in the words of the resources, and Helm in the words of the
;; templates: a field path, a line of YAML that was made from another file.  Here what is wrong
;; is said in the words of the term, which is what was written.
;;
;; A problem is a value, (KIND . PLIST), and its text is a reading of it (`cartone-text').  The
;; values are what the tests look at; the texts are what a person reads.  Four rules:
;;
;; 1. It says where: :at is the path of the box (or of the unit), and a wire or a port.
;; 2. It says what it found and what it expected, and what there is instead.
;; 3. One cause, one problem.  A wire with a typo is one problem: the port it meant to feed is
;;    not also unfed.  The wire counts for the sink its mend would feed.
;; 4. When the mend is one, it is given as a value, :fix, and `cartone-mend' applies it.  A
;;    name close to the one written, and alone at that distance, is taken for a typo.
;;
;; A note is a problem that does not stop anything: a port that feeds nothing.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-setting)

;;;; Problems

(defun cartone-problem (kind &rest plist)
  "The problem KIND, with the words of PLIST."
  (cons kind plist))

(defun cartone-problem-get (problem key)
  "The word KEY of PROBLEM."
  (plist-get (cdr problem) key))

(define-error 'cartone-wrong "The term cannot go on")

(defun cartone-ensure (problems)
  "Signal `cartone-wrong' with PROBLEMS, if there are any."
  (when problems (signal 'cartone-wrong (list problems))))

;;;; Names, and the guess of a typo

(defun cartone--word-p (symbol)
  "Whether SYMBOL is a name: a lowercase letter, then letters and digits.
No hyphen: names are joined with one, and so the joining stays one to one."
  (and (symbolp symbol)
       (let ((case-fold-search nil))
         (string-match-p "\\`[a-z][a-z0-9]*\\'" (symbol-name symbol)))))

(defun cartone--as-word (symbol)
  "SYMBOL made a name, if something is left of it."
  (let ((text (replace-regexp-in-string "[^a-z0-9]" "" (downcase (format "%s" symbol)))))
    (and (string-match-p "\\`[a-z]" text) (intern text))))

(defun cartone-guess (name names)
  "The one of NAMES that NAME is a typo of, or nil.
It is the closest, at most two edits away and fewer than the letters of NAME,
and no other is as close."
  (let* ((text (format "%s" name))
         (scored (seq-map (lambda (n) (cons (string-distance text (format "%s" n)) n))
                          (seq-uniq (remq name names))))
         (best (and scored (apply #'min (mapcar #'car scored))))
         (closest (seq-filter (lambda (s) (eql (car s) best)) scored)))
    (and best (<= best 2) (< best (length text)) (= (length closest) 1)
         (cdar closest))))

;;;; The ends of the wires of a box

(defun cartone--end-p (end)
  "Whether END is written as an end: (PART PORT), two symbols."
  (and (proper-list-p end) (= (length end) 2) (symbolp (car end)) (symbolp (cadr end))))

(defun cartone--ends (box)
  "The ends inside BOX, each (END ROLE PROTOCOL): ROLE is source or sink.
From inside, what the box requires is a source, and what it provides a sink."
  (pcase-let ((`(box ,_ ,provides ,requires ,parts ,_) box))
    (cl-flet ((ends (name ports role)
                (seq-map (pcase-lambda (`(,port ,protocol . ,_)) (list (list name port) role protocol))
                         ports)))
      (append (ends 'self requires 'source)
              (ends 'self provides 'sink)
              (seq-mapcat (lambda (part)
                            (let ((interface (cartone-interface part)))
                              (append (ends (cartone-name part) (car interface) 'source)
                                      (ends (cartone-name part) (cdr interface) 'sink))))
                          parts)))))

(defun cartone--end (box ends end role)
  "END of BOX, wanted as ROLE: (ok PROTOCOL), or a problem without its place."
  (pcase-let* ((`(,name ,port) end)
               (found (assoc end ends)))
    (cond
     ((and found (eq (nth 1 found) role)) (list 'ok (nth 2 found)))
     (found (cartone-problem 'wrong-way :end end :role role :protocol (nth 2 found)))
     ((and (not (eq name 'self)) (not (cartone-part box name)))
      (let ((names (seq-map #'cartone-name (nth 4 box))))
        (cartone-problem 'no-part :end end :name name :names names
                         :guess (cartone-guess name names))))
     (t
      (let ((ports (seq-keep (pcase-lambda (`((,n ,p) ,r ,proto))
                               (and (eq n name) (list p r proto)))
                             ends)))
        (cartone-problem 'no-port :end end :port port :role role :ports ports
                         :guess (cartone-guess port (seq-keep (pcase-lambda (`(,p ,r ,_)) (and (eq r role) p))
                                                              ports))))))))

(defun cartone--wire-ok-p (ends wire)
  "Whether WIRE joins a source to a sink of one protocol, among ENDS."
  (pcase wire
    (`(,from ,to)
     (let ((source (assoc from ends)) (sink (assoc to ends)))
       (and source sink (eq (nth 1 source) 'source) (eq (nth 1 sink) 'sink)
            (eq (nth 2 source) (nth 2 sink)))))))

(defun cartone--mended-end (problem)
  "The end PROBLEM's guess would write, or nil."
  (let ((end (cartone-problem-get problem :end))
        (guess (cartone-problem-get problem :guess)))
    (and guess
         (pcase (car problem)
           ('no-part (list guess (cadr end)))
           ('no-port (list (car end) guess))))))

(defun cartone--sources (ends protocol &optional but)
  "The sources among ENDS that speak PROTOCOL, but those of the part BUT."
  (seq-keep (pcase-lambda (`(,end ,role ,proto))
              (and (eq role 'source) (eq proto protocol) (not (eq (car end) but)) end))
            ends))

(defun cartone--wire (path box ends wire)
  "What is wrong with WIRE of BOX at PATH, and the sink it means to feed.
The answer is (PROBLEMS . SINK); ENDS are those of BOX."
  (if (not (and (proper-list-p wire) (= (length wire) 2)
                (cartone--end-p (car wire)) (cartone--end-p (cadr wire))))
      (list (list (cartone-problem 'not-a-wire :at path :wire wire)))
    (pcase-let* ((`(,from ,to) wire)
                 (source (cartone--end box ends from 'source))
                 (sink (cartone--end box ends to 'sink))
                 (place (list :at path :wire wire)))
      (cond
       ;; Both ends the wrong way, and turned round it is a wire: one problem.
       ((and (eq (car source) 'wrong-way) (eq (car sink) 'wrong-way)
             (cartone--wire-ok-p ends (list to from)))
        (cons (list (apply #'cartone-problem 'backwards
                           (append place (list :fix (list 'replace path wire (list to from))))))
              from))
       ((or (not (eq (car source) 'ok)) (not (eq (car sink) 'ok)))
        (let* ((mended (list (if (eq (car source) 'ok) from (or (cartone--mended-end source) from))
                             (if (eq (car sink) 'ok) to (or (cartone--mended-end sink) to))))
               (fix (and (not (equal mended wire)) (cartone--wire-ok-p ends mended)
                         (list 'replace path wire mended)))
               (problems (seq-keep (lambda (end)
                                     (unless (eq (car end) 'ok)
                                       (append (list (car end)) place (cdr end)
                                               (and fix (list :fix fix)))))
                                   (list source sink))))
          (cons problems
                (cond (fix (cadr mended))
                      ((eq (car sink) 'ok) to)))))
       ((not (eq (cadr source) (cadr sink)))
        (let ((sources (cartone--sources ends (cadr sink) (car to))))
          (cons (list (apply #'cartone-problem 'mismatch
                             (append place
                                     (list :provides (cadr source) :requires (cadr sink) :sources sources)
                                     (and (= (length sources) 1)
                                          (list :fix (list 'replace path wire (list (car sources) to)))))))
                to)))
       (t (cons nil to))))))

;;;; Wires that go round

(defun cartone-passes (term)
  "What TERM provides by passing on what it requires.
An alist from the port it provides to the port it requires."
  (pcase term
    (`(box ,_ ,_ ,_ ,_ ,wires)
     (seq-keep (pcase-lambda (`(,from ,to))
                 (pcase to
                   (`(self ,port)
                    (pcase (cartone--chase term from nil)
                      (`(from ,required) (cons port required))))))
               (seq-filter (lambda (w) (and (proper-list-p w) (= (length w) 2))) wires)))))

(defun cartone--chase (box end seen)
  "Where END, a source in BOX, comes from.
\(node) a unit, (from PORT) a port BOX requires, (round WIRES) wires that go
round, nil a wire that is not there.  SEEN are the wires passed."
  (pcase end
    (`(self ,port) (list 'from port))
    (`(,name ,port)
     (let* ((part (cartone-part box name))
            (required (and part (alist-get port (cartone-passes part)))))
       (if (not required)
           '(node)
         (let ((wire (seq-find (lambda (w) (equal (cadr w) (list name required))) (nth 5 box))))
           (cond ((null wire) nil)
                 ((member wire seen) (list 'round (reverse seen)))
                 (t (cartone--chase box (car wire) (cons wire seen))))))))))

;;;; The problems of a term

(defun cartone--bad-value (value)
  "What in VALUE, of a resource, is not a value, as (FOUND WHY); or nil."
  (pcase value
    ((or 't :false 'nil '(:namespace) '(:self) `(:name ,(pred symbolp)) (pred stringp) (pred numberp)) nil)
    (`(:json ,document) (cartone--bad-value document))
    ((and `(:text . ,parts) (guard (proper-list-p parts)))
     (seq-some (lambda (part)
                 (pcase part
                   ((or (pred stringp) (pred numberp) '(:namespace) '(:self) `(:name ,(pred symbolp))) nil)
                   (_ (list part "In a text go strings, numbers, and the names Cartone makes."))))
               parts))
    ((pred vectorp) (seq-some #'cartone--bad-value value))
    ((and (pred proper-list-p)
          (guard (seq-every-p (lambda (field) (and (consp field) (car field) (or (symbolp (car field)) (stringp (car field)))))
                              value)))
     (or (seq-some (lambda (field) (cartone--bad-value (cdr field))) value)
         (let ((fields (seq-map #'car value)))
           (unless (equal fields (seq-uniq fields)) (list value "It has a field twice.")))))
    (_ (list value "It is not a value of a resource: a string, a number, t or :false, a vector, or an alist, from symbols or strings."))))

(defun cartone--bad-resource (resource)
  "What is wrong with RESOURCE, as (FOUND WHY); or nil."
  (or (if (consp resource) (cartone--bad-value resource) (list resource "It is not an alist."))
      (unless (and (stringp (alist-get 'apiVersion resource)) (stringp (alist-get 'kind resource)))
        (list resource "It needs an apiVersion and a kind, as strings."))))

(defun cartone--names-said (path box)
  "What is wrong with the names the raws of BOX, at PATH, say of its units."
  (let ((units (seq-keep (lambda (part) (and (eq (car part) 'unit) (cartone-name part))) (nth 4 box)))
        problems)
    (dolist (part (nth 4 box) (nreverse problems))
      (pcase part
        (`(raw ,name ,resources ,_)
         (when (seq-every-p (lambda (resource) (null (cartone--bad-resource resource))) resources)
           (cartone-map-names
            (lambda (said)
              (unless (memq said units)
                (push (cartone-problem 'no-unit :at (append path (list name)) :name said :names units
                                       :guess (cartone-guess said units))
                      problems))
              said)
            resources)))))))

(defun cartone--setting (path unit setting)
  "What is wrong with SETTING of UNIT at PATH, as its card says."
  (pcase-let ((`(,name . ,value) setting))
    (if (not (assq name cartone-settings))
        (let ((names (append (seq-map (lambda (word) (intern (substring (symbol-name word) 1))) cartone-unit-words)
                             (seq-map #'car cartone-settings))))
          (list (cartone-problem 'no-setting :at path :setting name :names names
                                 :guess (cartone-guess name names))))
      (seq-map (pcase-lambda (`(,found ,why))
                 (cartone-problem 'bad-setting :at path :setting name :found found :why why
                                  :wants (cartone-setting name :wants)))
               (funcall (cartone-setting name :check) value unit)))))

(defun cartone--tell-p (tell)
  "Whether TELL is (VARIABLE VALUE), as `cartone-told' reads it."
  (pcase tell
    (`(,(and variable (pred symbolp)) ,value)
     (and (cartone--like-p cartone--variable variable)
          (pcase value
            ((or :host :port) t)
            (`(:text . ,(and parts (pred consp) (pred proper-list-p)))
             (seq-every-p (lambda (part) (or (stringp part) (memq part '(:host :port)))) parts)))))))

(defun cartone--told-twice (path requires)
  "The variables that REQUIRES, of the unit at PATH, tell more than once."
  (let ((told (seq-mapcat (lambda (port)
                            (pcase port
                              ((and `(,_ ,_ . ,tells) (guard (proper-list-p tells))) (seq-keep #'car-safe tells))))
                          requires)))
    (seq-keep (lambda (variable)
                (when (> (seq-count (lambda (one) (eq one variable)) told) 1)
                  (cartone-problem 'told-twice :at path :variable variable)))
              (seq-uniq told))))

(defun cartone--own (path term)
  "What is wrong with the names and the ports of TERM at PATH."
  (let* ((interface (cartone-interface term))
         (ports (append (car interface) (cdr interface)))
         (names (seq-map #'car ports))
         (what (car term)))
    (append
     (unless (cartone--word-p (cartone-name term))
       (list (cartone-problem 'bad-name :at path :what what :name (cartone-name term)
                              :guess (cartone--as-word (cartone-name term)))))
     (seq-keep (lambda (port)
                 (unless (cartone--word-p port)
                   (cartone-problem 'bad-name :at path :what 'port :name port
                                    :guess (cartone--as-word port))))
               names)
     (seq-keep (lambda (port)
                 (when (> (seq-count (lambda (p) (eq p port)) names) 1)
                   (cartone-problem 'twice :at path :what 'port :name port)))
               (seq-uniq names))
     (pcase term
       (`(unit ,_ ,image ,replicas ,_ ,_ ,settings)
        (append
         (unless (and (stringp image) (string-match-p "\\`[^[:space:]]+\\'" image))
           (list (cartone-problem 'bad-image :at path :image image)))
         (unless (natnump replicas)
           (list (cartone-problem 'bad-replicas :at path :replicas replicas)))
         (seq-keep (lambda (port)
                     (pcase port
                       ((and `(,_ ,_ ,(and number (pred integerp))) (guard (< 0 number 65536))) nil)
                       (_ (cartone-problem 'bad-port :at path :found port :wants "(PORT PROTOCOL NUMBER), the number from 1 to 65535: (http http 8080)"))))
                   (nth 4 term))
         (seq-keep (lambda (port)
                     (pcase port
                       (`(,_) nil)                   ; with no protocol it is said already
                       (`(,name ,protocol) (cartone-problem 'untold :at path :port name :protocol protocol))
                       ((and `(,name ,_ . ,tells) (guard (proper-list-p tells)))
                        (when-let* ((wrong (seq-find (lambda (tell) (not (cartone--tell-p tell))) tells)))
                          (cartone-problem 'bad-tell :at path :port name :found wrong)))
                       (_ (cartone-problem 'bad-port :at path :found port :wants "(PORT PROTOCOL (VARIABLE VALUE)...): (db postgres (DB_HOST :host))"))))
                   (nth 5 term))
         (cartone--told-twice path (nth 5 term))
         (seq-mapcat (lambda (setting) (cartone--setting path term setting)) settings)))
       (`(box ,_ ,_ ,requires . ,_)
        (seq-keep (lambda (port)
                    (when (cdr-safe (cdr-safe port)) (cartone-problem 'box-told :at path :found port)))
                  requires))
       (`(raw ,_ ,resources ,provides)
        (append
         (seq-keep (lambda (resource)
                     (when-let* ((found (cartone--bad-resource resource)))
                       (cartone-problem 'bad-resource :at path :found (car found) :why (cadr found))))
                   resources)
         (seq-keep (lambda (provide)
                     (pcase provide
                       (`(,_ ,_ ,(and number (pred integerp)) ,(and host (pred stringp)))
                        (unless (and (< 0 number 65536) (string-match-p "\\`[^[:space:]/:]+\\'" host))
                          (cartone-problem 'bad-address :at path :found provide)))
                       (_ (cartone-problem 'bad-address :at path :found provide))))
                   provides))))
     (seq-keep (pcase-lambda (`(,port ,protocol . ,_))
                 (unless (memq protocol cartone-protocols)
                   (cartone-problem 'no-protocol :at path :port port :protocol protocol
                                    :guess (cartone-guess protocol cartone-protocols))))
               ports))))

(defun cartone--box (path box)
  "What is wrong with the wiring of BOX at PATH, not inside its parts."
  (pcase-let* ((`(box ,_ ,_ ,_ ,parts ,wires) box)
               (names (seq-map #'cartone-name parts))
               (ends (cartone--ends box))
               (read (seq-map (lambda (wire) (cons wire (cartone--wire path box ends wire))) wires)))
    (append
     (seq-keep (lambda (name)
                 (cond ((eq name 'self) (cartone-problem 'bad-name :at path :what 'part :name name))
                       ((> (seq-count (lambda (n) (eq n name)) names) 1)
                        (cartone-problem 'twice :at path :what 'part :name name))))
               (seq-uniq names))
     (cartone--names-said path box)
     (seq-mapcat #'cadr read)
     ;; Each sink, by the wires that mean to feed it.
     (seq-keep
      (pcase-lambda (`(,sink ,role ,protocol))
        (when (eq role 'sink)
          (let ((feeding (seq-keep (pcase-lambda (`(,wire ,_ . ,to)) (and (equal to sink) wire)) read)))
            (pcase (length feeding)
              (0 (let ((sources (cartone--sources ends protocol (car sink))))
                   (apply #'cartone-problem 'unfed :at path :sink sink :protocol protocol :sources sources
                          (and (= (length sources) 1)
                               (list :fix (list 'add path (list (car sources) sink)))))))
              (1 nil)
              (_ (cartone-problem 'overfed :at path :sink sink :wires feeding))))))
      ends)
     ;; Wires that go round, once each.
     (seq-uniq
      (seq-keep (lambda (wire)
                  (pcase (and (cartone--end-p (car-safe wire)) (not (eq (caar wire) 'self))
                              (cartone--chase box (car wire) (list wire)))
                    (`(round ,round)
                     (cartone-problem 'round :at path
                                      :wires (seq-sort-by #'prin1-to-string #'string< round)))))
                wires)))))

(defun cartone-check (term)
  "The problems of TERM, a list; nil if it is well wired.
Each is (KIND :at PATH ...): see `cartone-text' for what they say."
  (cartone-fold (lambda (path unit) (cartone--own path unit))
                (lambda (path box readings)
                  (append (cartone--own path box) (cartone--box path box)
                          (seq-mapcat #'cdr readings)))
                #'cartone--own
                term))

(defun cartone-notes (term)
  "What in TERM does not stop it, but is worth saying.
For now, the sources that feed nothing."
  (cartone-fold (lambda (_ _) nil)
                (lambda (path box readings)
                  (append
                   (seq-keep (pcase-lambda (`(,end ,role ,protocol))
                               (and (eq role 'source)
                                    (not (seq-some (lambda (w) (equal (car-safe w) end)) (nth 5 box)))
                                    (cartone-problem 'unused :at path :end end :protocol protocol)))
                             (cartone--ends box))
                   (seq-mapcat #'cdr readings)))
                (lambda (_ _) nil)
                term))

;;;; Mending

(defun cartone-mend (term fix)
  "TERM with FIX applied to the wires of a box.
FIX is (replace PATH OLD NEW) or (add PATH NEW)."
  (pcase fix
    (`(replace ,path ,old ,new)
     (cartone-update-box term path
                         (lambda (box)
                           (append (butlast box)
                                   (list (seq-map (lambda (w) (if (equal w old) new w)) (nth 5 box)))))))
    (`(add ,path ,new)
     (cartone-update-box term path
                         (lambda (box) (append (butlast box) (list (append (nth 5 box) (list new)))))))))

;;;; The texts

(defvar cartone--texts nil
  "For each kind of problem, its title and the function that says it.
The function takes the plist of the problem.")

(defmacro cartone-deftext (kind title arguments &rest body)
  "Say the problems of KIND, under TITLE: BODY gives the paragraphs.
ARGUMENTS are the words of the problem it uses, bound by name.  A paragraph
is a string, filled, or (code FORM ...), each form on its own line."
  (declare (indent 3))
  `(setf (alist-get ',kind cartone--texts)
         (list ,title
               (cl-function (lambda (&key ,@arguments &allow-other-keys) (list ,@body))))))

(defun cartone--paragraph (paragraph)
  "PARAGRAPH as text: a string filled at 72, or (code FORM ...) indented."
  (pcase paragraph
    (`(code . ,forms)
     (mapconcat (lambda (form) (concat "    " (if (stringp form) form (prin1-to-string form)))) forms "\n"))
    ((pred stringp)
     (with-temp-buffer
       (insert paragraph)
       (let ((fill-column 72)) (fill-region (point-min) (point-max)))
       (buffer-string)))))

(defun cartone-text (problem)
  "PROBLEM as a person reads it.
A title with its place, then what is wrong and what to do."
  (pcase-let* ((`(,title ,say) (or (alist-get (car problem) cartone--texts)
                                   (list (format "%s" (car problem))
                                         (lambda (&rest plist) (list (format "%S" plist))))))
               (where (cartone-path-text (cartone-problem-get problem :at)))
               (head (concat "-- " title " "))
               (tail (concat " " where)))
    (concat head (make-string (max 3 (- 72 (length head) (length tail))) ?-) tail "\n\n"
            (mapconcat #'cartone--paragraph (seq-remove #'null (apply say (cdr problem))) "\n\n"))))

(defun cartone-report (problems)
  "The texts of PROBLEMS, one after the other."
  (mapconcat #'cartone-text problems "\n\n\n"))

(defun cartone--end-text (end &optional at)
  "END as words: (self db) of the box AT is its own port db."
  (pcase end
    (`(self ,port) (format "%s, which %s itself has," port (if at (cartone-path-text (last at)) "the box")))
    (`(,part ,port) (format "%s of %s" port part))))

(defun cartone--list (items)
  "ITEMS as words: a, b and c."
  (let ((words (seq-map (lambda (x) (format "%s" x)) items)))
    (if (cdr words)
        (concat (string-join (butlast words) ", ") " and " (car (last words)))
      (car words))))

(defun cartone--mend-text (fix)
  "What FIX would write, as a paragraph and the wire."
  (pcase fix
    (`(replace ,_ ,_ ,new) (list "Mended, the wire is:" (list 'code new)))
    (`(add ,_ ,new) (list "The wire would be:" (list 'code new)))))

(cartone-deftext bad-name "not a name" (at what name guess)
  (if (eq what 'port)
      (format "The port %S of %s has a name that cannot be joined into the names of Kubernetes."
              name (cartone-path-text at))
    (format "The %s %S%s has a name that cannot be joined into the names of Kubernetes."
            what name (if (cdr at) (format ", in %s," (cartone-path-text (butlast at))) "")))
  "A name is a lowercase letter, then letters and digits. Names are joined with hyphens into the names of resources (shop-payments, api-db): a hyphen inside one would make two different paths one name, and a capital is refused by Kubernetes."
  (and guess (format "As a name it would be %s." guess)))

(cartone-deftext twice "one name, twice" (at what name)
  (if (eq what 'port)
      (format "%s has two ports called %s. A port is found by its name, so each needs its own."
              (cartone-path-text at) name)
    (format "In %s, two parts are called %s. A part is found by its name, so each needs its own."
            (cartone-path-text at) name)))

(cartone-deftext bad-image "not an image" (at image)
  (format "The unit %s has %S as its image." (cartone-path-text at) image)
  "An image is a string without spaces, as a registry names it: postgres:16, registry.example/pay/api:2.1.")

(cartone-deftext bad-replicas "not a number of replicas" (at replicas)
  (format "The unit %s has %S replicas. Replicas are 0 or more: 0 keeps the unit, with no pod."
          (cartone-path-text at) replicas))

(cartone-deftext bad-port "not a port" (at found wants)
  (format "The unit %s has this among its ports:" (cartone-path-text at))
  (list 'code found)
  (format "What a unit provides is (PORT PROTOCOL NUMBER), and what it requires (PORT PROTOCOL (VARIABLE VALUE)...). Here it wants %s." wants))

(cartone-deftext untold "a port that does not say its variables" (at port protocol)
  (format "The unit %s requires %s, and does not say in which variables its program reads where it is."
          (cartone-path-text at) port)
  "Say their names, as the program has them:"
  (let ((variable (lambda (what) (intern (format "%s_%s" (upcase (format "%s" port)) what)))))
    (list 'code `(,port ,protocol (,(funcall variable "HOST") :host) (,(funcall variable "PORT") :port)))))

(cartone-deftext bad-tell "not a way to tell an address" (at port found)
  (format "The unit %s has this for its port %s:" (cartone-path-text at) port)
  (list 'code found)
  "It is (VARIABLE VALUE), and the value is :host, :port, or a text made of them:"
  (list 'code '(DB_URL (:text "postgres://" :host ":" :port "/shop"))))

(cartone-deftext told-twice "one variable, told twice" (at variable)
  (format "The ports that the unit %s requires tell %s more than once, and its program would read only one."
          (cartone-path-text at) variable)
  "Give each its own name.")

(cartone-deftext box-told "a box is told nothing" (at found)
  (format "The box %s has this among the ports it requires:" (cartone-path-text at))
  (list 'code found)
  "A box runs no program: it passes the port on, (PORT PROTOCOL), and the unit inside that uses it says its variables.")

(cartone-deftext bad-resource "not a resource" (at found why)
  (format "A resource of the raw %s has this:" (cartone-path-text at))
  (list 'code found)
  why
  "A resource is an alist, as Kubernetes has it, with vectors for its lists; a key is a symbol, or a string when it is computed. In the place of a value it may say (:name UNIT), the name of a unit beside it, (:namespace), the namespace they are in, or (:self), the name of the resources of this raw. (:text PART...) joins them into one string, and (:json VALUE) writes a value as JSON.")

(cartone-deftext bad-address "not an address" (at found)
  (format "The raw %s provides this:" (cartone-path-text at))
  (list 'code found)
  "What a raw provides is elsewhere, so it says where: (PORT PROTOCOL NUMBER HOST), with the host as a string: (sql postgres 5432 \"db.example\").")

(cartone-deftext no-unit "no such unit" (at name names guess)
  (format "A resource of the raw %s says (:name %s), and there is no unit %s beside it. The units there are %s."
          (cartone-path-text at) name name (if names (cartone--list names) "none"))
  (and guess (format "Did you mean %s?" guess)))

(cartone-deftext no-setting "no such word" (at setting names guess)
  (format "The unit %s has the word :%s, which a unit does not have. Its words are %s."
          (cartone-path-text at) setting
          (cartone--list (seq-map (lambda (name) (format ":%s" name)) names)))
  (and guess (format "Did you mean :%s?" guess)))

(cartone-deftext bad-setting "a setting that is not right" (at setting found why wants)
  (format "In the unit %s, :%s has this:" (cartone-path-text at) setting)
  (list 'code found)
  why
  (format "What :%s wants is %s." setting wants))

(cartone-deftext no-protocol "no such protocol" (at port protocol guess)
  (format "The port %s of %s speaks %s, which is not a protocol. The protocols are %s."
          port (cartone-path-text at) protocol (cartone--list cartone-protocols))
  (and guess (format "Did you mean %s?" guess)))

(cartone-deftext not-a-wire "not a wire" (at wire)
  (format "In %s, this is not a wire:" (cartone-path-text at))
  (list 'code wire)
  "A wire is (SOURCE SINK), and each end is (PART PORT), or (self PORT) for a port of the box itself.")

(cartone-deftext no-part "no such part" (at wire name names guess fix)
  (format "In %s, this wire names a part that is not there:" (cartone-path-text at))
  (list 'code wire)
  (format "%s has no part %s. Its parts are %s." (cartone-path-text (last at)) name
          (if names (cartone--list names) "none"))
  (and guess (format "Did you mean %s?" guess))
  (car (cartone--mend-text fix)) (cadr (cartone--mend-text fix)))

(defun cartone--no-port-text (at end port role ports)
  "What the part of END at AT has instead of PORT, as a ROLE, among PORTS."
  (let ((who (if (eq (car end) 'self) (cartone-path-text (last at)) (car end)))
        (wanted (seq-filter (lambda (p) (eq (nth 1 p) role)) ports)))
    (concat (format "%s has no port %s. " who port)
            (if wanted
                (format "As a %s it has %s." role
                        (cartone--list (seq-map (pcase-lambda (`(,p ,_ ,proto)) (format "%s (%s)" p proto))
                                                wanted)))
              (format "It has no port that can be a %s here." role)))))

(cartone-deftext no-port "no such port" (at wire end port role ports guess fix)
  (format "In %s, this wire names a port that is not there:" (cartone-path-text at))
  (list 'code wire)
  (cartone--no-port-text at end port role ports)
  (and guess (format "Did you mean %s?" guess))
  (car (cartone--mend-text fix)) (cadr (cartone--mend-text fix)))

(cartone-deftext wrong-way "a port used the wrong way" (at wire end role)
  (format "In %s, this wire uses %s as a %s:" (cartone-path-text at) end role)
  (list 'code wire)
  (format "%s is a %s here: %s. A wire goes from a source to a sink: from what a part provides, or the box requires, to what a part requires, or the box provides."
          end (if (eq role 'source) 'sink 'source)
          (if (eq (car end) 'self)
              (format "from inside, what %s %s is a %s" (cartone-path-text (last at))
                      (if (eq role 'source) "provides" "requires") (if (eq role 'source) 'sink 'source))
            (format "%s %s it" (car end) (if (eq role 'source) "requires" "provides")))))

(cartone-deftext backwards "a wire the wrong way round" (at wire fix)
  (format "In %s, this wire goes from what is required to what is provided:" (cartone-path-text at))
  (list 'code wire)
  "A wire goes from the source to the sink. Turned round, it is:"
  (list 'code (nth 3 fix)))

(cartone-deftext mismatch "two protocols on one wire" (at wire provides requires sources fix)
  (format "In %s, this wire joins two protocols:" (cartone-path-text at))
  (list 'code wire)
  (format "%s provides %s, and %s requires %s. A wire joins ports that speak one protocol."
          (car wire) provides (cadr wire) requires)
  (if sources
      (format "What provides %s in %s:" requires (cartone-path-text at))
    (format "Nothing in %s provides %s: add a part that does, or let %s require it, with (%s %s) in its :requires and the wire ((self %s) %S)."
            (cartone-path-text at) requires (cartone-path-text (last at))
            (cadr (cadr wire)) requires (cadr (cadr wire)) (cadr wire)))
  (and sources (cons 'code sources))
  (car (cartone--mend-text fix)) (cadr (cartone--mend-text fix)))

(cartone-deftext unfed "a port no wire feeds" (at sink protocol sources fix)
  (if (eq (car sink) 'self)
      (format "%s provides %s (%s), and no wire inside feeds it." (cartone-path-text at) (cadr sink) protocol)
    (format "In %s, nothing feeds %s, which %s requires (%s). Each port that is required is fed by one wire."
            (cartone-path-text at) (cadr sink) (car sink) protocol))
  (if sources
      (format "What provides %s in %s:" protocol (cartone-path-text at))
    (if (eq (car sink) 'self)
        (format "Nothing in %s provides %s." (cartone-path-text at) protocol)
      (format "Nothing in %s provides %s. Add a part that does, or let %s require it: (%s %s) in its :requires, and the wire ((self %s) %S)."
              (cartone-path-text at) protocol (cartone-path-text (last at))
              (cadr sink) protocol (cadr sink) sink)))
  (and sources (cons 'code sources))
  (car (cartone--mend-text fix)) (cadr (cartone--mend-text fix)))

(cartone-deftext overfed "a port fed twice" (at sink wires)
  (format "In %s, %s is fed by %d wires:" (cartone-path-text at) sink (length wires))
  (cons 'code wires)
  "A port that is required has one source. Which one is meant?")

(cartone-deftext round "wires that go round" (at wires)
  (format "In %s, these wires go round:" (cartone-path-text at))
  (cons 'code wires)
  "Each one is fed by what the one before passes through a box, and no unit in the round provides anything.")

(cartone-deftext unused "a port that feeds nothing" (at end protocol)
  (format "In %s, %s provides %s, and no wire takes it."
          (cartone-path-text at) (if (eq (car end) 'self) (format "the box (as %s)" (cadr end)) end) protocol)
  "It is lowered all the same. If no one needs it, it can go.")

(provide 'cartone-check)
;;; cartone-check.el ends here
