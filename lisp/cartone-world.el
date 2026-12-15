;;; cartone-world.el --- How the world comes in  -*- lexical-binding: t; -*-

;;; Commentary:
;; A system shows a port to the world, and says under which hosts:
;;
;;   :provides ((www http :hosts ("shop.example") :by public))
;;
;; By where the world comes in is not of the system: it is of the cluster, and the same system
;; goes on clusters that are not alike.  A wall says it, the list of the entrances of a cluster:
;;
;;   ((public  :namespace "ingress" :class "public" :tls t :annotations ((issuer "acme")))
;;    (private :namespace "ingress" :class "private"))
;;
;; So the term names an entrance, and the wall says what it is; no controller is known here.
;; `cartone-exposures' puts the two together.  An exposure is what is left, for a port:
;;
;;   ((hosts . HOSTS) (namespace . WHERE THE WORLD COMES FROM) (class . CLASS) (tls . SECRET)
;;    (annotations . ALIST))
;;
;; and the graph carries it on the edge to the world, so who reads the graph needs no wall.

;;; Code:

(require 'seq)
(require 'cartone)
(require 'cartone-setting)
(require 'cartone-check)

(defconst cartone-plain-wall '((world :namespace "ingress"))
  "The wall when none is given: one entrance, from the namespace ingress.")

;;;; The words

(defun cartone--host-p (host)
  "Whether HOST is the name of a host, or of all those of a domain."
  (and (stringp host) (<= (length host) 253)
       (cartone--like-p "\\(\\*\\.\\)?[a-z0-9]\\([-a-z0-9]*[a-z0-9]\\)?\\(\\.[a-z0-9]\\([-a-z0-9]*[a-z0-9]\\)?\\)*" host)))

(defun cartone--annotations-p (value)
  "Whether VALUE is a list of (ANNOTATION VALUE), each once."
  (not (or (cartone--rows value (lambda (row) (pcase row (`(,(and name (pred symbolp)) ,(pred stringp)) name))))
           (cartone--again value #'car "annotation"))))

(defconst cartone--annotations-word
  '(:annotations cartone--annotations-p "a list of (ANNOTATION VALUE), a symbol and a string")
  "The word :annotations, of a port and of an entrance.")

(defconst cartone-port-words
  `((:hosts ,(lambda (v) (and (proper-list-p v) (seq-every-p #'cartone--host-p v) (equal v (seq-uniq v))))
            "a list of hosts, as strings, each once: (\"shop.example\")")
    (:by symbolp "the name of an entrance")
    (:tls ,(lambda (v) (or (memq v '(nil t)) (stringp v)))
          "t for a certificate of its own, the name of a Secret, as a string, or nil for none")
    ,cartone--annotations-word)
  "The words of a port shown to the world: each is (WORD RIGHT-P WANTS).")

(defconst cartone-entrance-words
  `((:namespace ,(lambda (v) (and (stringp v) (cartone--like-p "[a-z0-9]\\([-a-z0-9]*[a-z0-9]\\)?" v)))
                "the namespace from which the world comes in, as a string")
    (:class ,(lambda (v) (or (null v) (stringp v))) "the class of its Ingresses, as a string")
    (:tls booleanp "t if its ports have a certificate, when they do not say")
    ,cartone--annotations-word)
  "The words of an entrance: each is (WORD RIGHT-P WANTS).")

(defconst cartone-box-words
  `((:labels ,(lambda (v) (and (cartone--annotations-p v)
                               (not (seq-some (lambda (row) (string-prefix-p "cartone.avit.io/" (symbol-name (car row)))) v))))
             "a list of (LABEL VALUE), a symbol and a string, and none of Cartone's own"))
  "The words of what a cluster asks of every box: each is (WORD RIGHT-P WANTS).
A box is a namespace there, and a cluster picks its namespaces by their
labels: whose logs are gathered, what their pods may do.")

(defun cartone--words-problems (at of words table)
  "What is wrong with the plist WORDS, by TABLE.
They are OF something, in words, at the path AT."
  (if (not (and (proper-list-p words) (zerop (% (length words) 2))))
      (list (cartone-problem 'bad-word :at at :of of :found words :wants "words, each with its value"))
    (seq-keep (pcase-lambda (`(,word ,value))
                (pcase (assq word table)
                  ('nil (cartone-problem 'no-word :at at :of of :word word :names (seq-map #'car table)
                                         :guess (cartone-guess word (seq-map #'car table))))
                  (`(,_ ,right-p ,wants)
                   (unless (funcall right-p value)
                     (cartone-problem 'bad-word :at at :of of :word word :found value :wants wants)))))
              (seq-partition words 2))))

(defun cartone-check-wall (wall)
  "The problems of WALL, a list; nil if it is right."
  (append
   (seq-mapcat (pcase-lambda (`(,name . ,words))
                 (let ((of (format "the entrance %s" name)))
                   (or (cartone--words-problems '(wall) of words cartone-entrance-words)
                       (unless (plist-get words :namespace)
                         (cartone--words-problems '(wall) of '(:namespace nil) cartone-entrance-words)))))
               wall)
   (seq-map (pcase-lambda (`(,entrance ,_)) (cartone-problem 'twice :at '(wall) :what 'entrance :name (car entrance)))
            (cartone--again wall #'car "entrance"))))

;;;; The exposures

(defun cartone--expose (at provide wall)
  "How PROVIDE, a port of the system AT, is shown by WALL.
The answer is (ok EXPOSURE), or (wrong PROBLEMS)."
  (pcase-let* ((`(,port ,protocol . ,words) provide)
               (problems (cartone--words-problems at (format "the port %s" port) words cartone-port-words)))
    (if problems (list 'wrong problems)
      (let* ((names (seq-map #'car wall))
             (by (or (plist-get words :by) (and (null (cdr names)) (car names))))
             (entrance (alist-get by wall))
             (hosts (plist-get words :hosts))
             (tls (if (plist-member words :tls) (plist-get words :tls) (plist-get entrance :tls))))
        (cond
         ((not (eq protocol 'http))
          (list 'wrong (list (cartone-problem 'not-for-the-world :at at :port port :protocol protocol))))
         ((null hosts) (list 'wrong (list (cartone-problem 'no-host :at at :port port))))
         ((null entrance)
          (list 'wrong (list (cartone-problem 'no-entrance :at at :port port :by by :names names
                                              :guess (and by (cartone-guess by names))))))
         (t (list 'ok
                  `((hosts . ,hosts)
                    (namespace . ,(plist-get entrance :namespace))
                    (class . ,(plist-get entrance :class))
                    (tls . ,(if (eq tls t) (format "%s-tls" port) tls))
                    ;; What the port says wins over what the entrance does.
                    (annotations . ,(seq-uniq (seq-map (pcase-lambda (`(,key ,text)) (cons key text))
                                                       (append (plist-get words :annotations)
                                                               (plist-get entrance :annotations)))
                                              (lambda (a b) (eq (car a) (car b)))))))))))))

(defun cartone--inner-words (path box)
  "The ports of BOX at PATH, inside a system, that have words for the world."
  (and (cdr path)
       (seq-keep (pcase-lambda (`(,port ,_ . ,words))
                   (and words (cartone-problem 'not-the-system :at path :port port)))
                 (nth 2 box))))

(defun cartone--shared-hosts (at shown)
  "The hosts that two ports SHOWN by the system AT have, at one entrance.
SHOWN is an alist from the port to its exposure."
  (seq-keep (pcase-lambda (`((,host . ,_) . ,rows))
              (when (cdr rows)
                (cartone-problem 'shared-host :at at :host host :ports (seq-map #'cadr rows))))
            (seq-group-by #'car
                          (seq-mapcat (pcase-lambda (`(,port . ,exposure))
                                        (let-alist exposure
                                          (seq-map (lambda (host) (list (cons host (cons .namespace .class)) port)) .hosts)))
                                      shown))))

(defun cartone-exposures (term wall)
  "How the ports of the system TERM are shown by WALL.
An alist from the port to its exposure.  Signals `cartone-wrong' if they cannot."
  (cartone-ensure (cartone-check-wall wall))
  (cartone-ensure (cartone-fold (lambda (_ _) nil)
                                (lambda (path box readings)
                                  (append (cartone--inner-words path box) (seq-mapcat #'cdr readings)))
                                (lambda (_ _) nil)
                                term))
  (let* ((at (list (cartone-name term)))
         (read (seq-map (lambda (provide) (cons (car provide) (cartone--expose at provide wall))) (nth 2 term)))
         (shown (seq-map (pcase-lambda (`(,port ,_ ,exposure)) (cons port exposure)) read)))
    (cartone-ensure (seq-mapcat (pcase-lambda (`(,_ ,how ,what)) (and (eq how 'wrong) what)) read))
    (cartone-ensure (cartone--shared-hosts at shown))
    shown))

;;;; The texts

(cartone-deftext bad-word "a word that is not right" (at of word found wants)
  (if word
      (format "In %s, %s has %s with this:" (cartone-path-text at) of word)
    (format "In %s, %s has this:" (cartone-path-text at) of))
  (list 'code found)
  (format "What it wants is %s." wants))

(cartone-deftext no-word "no such word" (at of word names guess)
  (format "In %s, %s has the word %S, which it does not have. Its words are %s."
          (cartone-path-text at) of word (cartone--list names))
  (and guess (format "Did you mean %s?" guess)))

(cartone-deftext no-host "shown to the world, under no name" (at port)
  (format "The system %s shows the port %s to the world, and does not say under which host. Without one it would answer for every host of the cluster."
          (cartone-path-text at) port)
  "Say it beside the port:"
  (list 'code (format "(%s http :hosts (\"%s.example\"))" port port)))

(cartone-deftext not-for-the-world "not for the world" (at port protocol)
  (format "The system %s shows the port %s to the world, and it speaks %s. The world comes in by http."
          (cartone-path-text at) port protocol)
  "Inside, a wire takes it to who needs it: it need not be shown.")

(cartone-deftext no-entrance "no such entrance" (at port by names guess)
  (if by
      (format "The port %s of the system %s is shown by %s, and the wall has no such entrance." port (cartone-path-text at) by)
    (format "The port %s of the system %s does not say by which entrance it is shown, and the wall does not have just one." port (cartone-path-text at)))
  (format "The entrances are %s." (if names (cartone--list names) "none"))
  (and guess (format "Did you mean %s?" guess)))

(cartone-deftext shared-host "one host, two ports" (at host ports)
  (format "In the system %s, the ports %s are shown under the same host, %s, by the same entrance: only one would answer."
          (cartone-path-text at) (cartone--list ports) host))

(cartone-deftext not-the-system "not shown from here" (at port)
  (format "The box %s is inside a system, and its port %s has words for the world." (cartone-path-text at) port)
  "Only the box at the top is shown to the world: the words go there, on the port this one is wired to.")

(provide 'cartone-world)
;;; cartone-world.el ends here
