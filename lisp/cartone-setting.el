;;; cartone-setting.el --- What a unit asks for its own workload  -*- lexical-binding: t; -*-

;;; Commentary:
;; The wiring says who talks to whom.  The rest of a workload is its own: its environment, how
;; much memory it wants, as whom it runs.  Each of these is a setting, (NAME . VALUE) in the unit.
;;
;; A setting is not known by the other files.  It is a card, which `cartone-defsetting' puts in
;; `cartone-settings', and says of itself all that the readings need:
;;
;;   :wants   what its value is, in words, for who wrote it wrong
;;   :check   (VALUE UNIT) -> what is wrong, a list of (FOUND WHY); nil if it is right
;;   :lower   (VALUE NAME) -> where it goes, for the unit called NAME: a plist of
;;              :container  fields of the container
;;              :pod        fields of the pod
;;              :beside     resources next to the workload, that have its name
;;   :lift    (CONTAINER POD BESIDE) -> (VALUE), read back from there, or nil if it is not there;
;;              BESIDE takes a kind, and gives the resource of that kind next to the workload
;;
;; The check, the spolvero, the lift, the source and the words of a refusal go over the cards,
;; so a new setting is a new card and nothing else.  One law binds a card: what is lowered is
;; lifted back.  Two cards write different fields.
;;
;; The values shared by many units are no business of a card: they are Lisp.  A function that
;; calls `cartone-unit*' with more words is a template, with no language of its own.

;;; Code:

(require 'seq)
(require 'cartone)

;;;; The cards

(defvar cartone-settings nil
  "The settings a unit may have: an alist from the name to the card, in order.")

(defun cartone-defsetting (name &rest card)
  "Let a unit have the setting NAME, described by CARD.
CARD is a plist of :wants, :check, :lower and :lift: see the commentary of
this file.  A setting with the same name is replaced, in its place."
  (if-let* ((known (assq name cartone-settings)))
      (setcdr known card)
    (setq cartone-settings (append cartone-settings (list (cons name card)))))
  name)

(defun cartone-setting (name key)
  "The word KEY of the card of the setting NAME."
  (plist-get (alist-get name cartone-settings) key))

(defun cartone-lower-settings (settings name)
  "Where SETTINGS go, for the unit called NAME.
A plist of :container, :pod and :beside, as :lower of a card."
  (let ((lowered (seq-map (pcase-lambda (`(,setting . ,value))
                            (funcall (cartone-setting setting :lower) value name))
                          settings)))
    (seq-mapcat (lambda (place)
                  (list place (seq-mapcat (lambda (l) (plist-get l place)) lowered)))
                '(:container :pod :beside))))

(defun cartone-lift-settings (container pod beside)
  "The settings read back from CONTAINER, POD and BESIDE, as :lift of a card."
  (seq-keep (pcase-lambda (`(,name . ,card))
              (when-let* ((found (funcall (plist-get card :lift) container pod beside)))
                (cons name (car found))))
            cartone-settings))

(defun cartone-canonical-settings (settings name)
  "SETTINGS of the unit called NAME, in the order of the cards.
Those that ask for nothing, as an empty environment, are left out."
  (seq-filter (lambda (setting)
                (seq-some (lambda (place) (plist-get (cartone-lower-settings (list setting) name) place))
                          '(:container :pod :beside)))
              (seq-keep (pcase-lambda (`(,known . ,_)) (assq known settings)) cartone-settings)))

(defun cartone-setting-at (settings name place field)
  "Which of SETTINGS, of the unit called NAME, writes FIELD at PLACE.
PLACE is :container or :pod, and FIELD a symbol; or :beside, and FIELD a kind."
  (car (seq-find (lambda (setting)
                   (let ((written (plist-get (cartone-lower-settings (list setting) name) place)))
                     (if (eq place :beside)
                         (seq-some (lambda (r) (equal (alist-get 'kind r) field)) written)
                       (assq field written))))
                 settings)))

;;;; Words for checking

(defun cartone--rows (value row-p)
  "What in VALUE, wanted as a list of rows that satisfy ROW-P, is not one."
  (if (proper-list-p value)
      (seq-keep (lambda (row) (unless (funcall row-p row) (list row nil))) value)
    (list (list value nil))))

(defun cartone--again (value key what)
  "The rows of VALUE whose KEY was already there; WHAT says what KEY gives."
  (let (seen)
    (seq-keep (lambda (row)
                (let ((k (funcall key row)))
                  (if (member k seen)
                      (list row (format "The %s %s is already there." what k))
                    (push k seen)
                    nil)))
              value)))

(defun cartone--like-p (regexp value)
  "Whether VALUE, a string or a symbol, is all like REGEXP, with its case."
  (let ((case-fold-search nil))
    (and value (or (stringp value) (symbolp value))
         (string-match-p (format "\\`\\(?:%s\\)\\'" regexp) (format "%s" value)))))

(defun cartone--translate (table plist)
  "PLIST as an alist, its words changed as TABLE says."
  (seq-map (pcase-lambda (`(,word ,value)) (cons (alist-get word table) value)) (seq-partition plist 2)))

(defun cartone--translate-back (table alist)
  "The plist that TABLE changes into ALIST; what TABLE does not have is left out."
  (seq-mapcat (pcase-lambda (`(,field . ,value))
                (when-let* ((word (car (rassq field table)))) (list word value)))
              alist))

;;;; The environment

(defconst cartone--variable "[-._A-Za-z][-._A-Za-z0-9]*"
  "The name of a variable of the environment.")

(defun cartone--env-check (value unit)
  "What is wrong with VALUE as the environment of UNIT."
  (or (cartone--rows value (lambda (row)
                             (pcase row
                               (`(,variable ,(pred stringp))
                                (and (symbolp variable) (cartone--like-p cartone--variable variable))))))
      (cartone--again value #'car "variable")
      ;; The environment of a container wins over its bindings, without a word.
      (seq-mapcat (pcase-lambda (`(,port ,_ . ,tells))
                    (let ((told (seq-map #'car-safe tells)))
                      (seq-keep (lambda (row)
                                  (when (memq (car row) told)
                                    (list row (format "The wire of the port %s already tells %s, and this would hide it."
                                                      port (car row)))))
                                value)))
                  (nth 5 unit))))

(cartone-defsetting
 'env
 :wants "a list of (VARIABLE VALUE), a symbol and a string: ((LOG_LEVEL \"info\"))"
 :check #'cartone--env-check
 :lower (lambda (value _)
          (and value
               `(:container ((env . ,(vconcat (seq-map (pcase-lambda (`(,variable ,text))
                                                         `((name . ,(symbol-name variable)) (value . ,text)))
                                                       value)))))))
 :lift (lambda (container _ _)
         (when-let* ((env (alist-get 'env container)))
           (list (seq-map (lambda (e) (list (intern (alist-get 'name e)) (alist-get 'value e))) env)))))

;;;; How much it wants

(defconst cartone--quantity "[0-9]+\\(\\.[0-9]+\\)?\\(m\\|[kMGTPE]\\|[KMGTPE]i\\)?"
  "A quantity of Kubernetes: 100m, 0.5, 128Mi.")

(cartone-defsetting
 'resources
 :wants "a list of (RESOURCE REQUEST) or (RESOURCE REQUEST LIMIT), the quantities as strings: ((cpu \"100m\") (memory \"128Mi\" \"256Mi\"))"
 :check (lambda (value _)
          (or (cartone--rows value (lambda (row)
                                     (pcase row
                                       (`(,(and name (pred symbolp)) . ,(and quantities (or `(,_) `(,_ ,_))))
                                        (and name (seq-every-p (lambda (q) (and (stringp q) (cartone--like-p cartone--quantity q)))
                                                               quantities))))))
              (cartone--again value #'car "resource")))
 :lower (lambda (value _)
          (let ((limits (seq-keep (pcase-lambda (`(,name ,_ ,limit)) (and limit (cons name limit))) value)))
            (and value
                 `(:container ((resources . ((requests . ,(seq-map (pcase-lambda (`(,name ,request)) (cons name request)) value))
                                             ,@(and limits `((limits . ,limits))))))))))
 :lift (lambda (container _ _)
         (when-let* ((resources (alist-get 'resources container)))
           (list (seq-map (pcase-lambda (`(,name . ,request))
                            (let ((limit (alist-get name (alist-get 'limits resources))))
                              (append (list name request) (and limit (list limit)))))
                          (alist-get 'requests resources))))))

;;;; Whether it is well

(defconst cartone--probe-kinds
  '((startup . startupProbe) (readiness . readinessProbe) (liveness . livenessProbe))
  "The probes, and the fields of the container they are.")

(defconst cartone--probe-words
  '((:delay . initialDelaySeconds) (:period . periodSeconds) (:timeout . timeoutSeconds)
    (:failures . failureThreshold) (:successes . successThreshold))
  "The words of a probe, and its fields.")

(defun cartone--probe-words-p (plist)
  "Whether PLIST is made of words of a probe, each with a number."
  (and (zerop (% (length plist) 2))
       (seq-every-p (pcase-lambda (`(,word ,value)) (and (assq word cartone--probe-words) (natnump value)))
                    (seq-partition plist 2))))

(defun cartone--probes-check (value unit)
  "What is wrong with VALUE as the probes of UNIT."
  (let ((protocols (car (cartone-interface unit))))
    (or (cartone--rows value (lambda (row)
                               (and (proper-list-p row)
                                    (pcase row
                                      ((or `(,kind ,(pred symbolp) ,(pred stringp) . ,words)
                                           `(,kind ,(pred symbolp) . ,words))
                                       (and (assq kind cartone--probe-kinds) (cartone--probe-words-p words)))))))
        (cartone--again value #'car "probe")
        (seq-keep (pcase-lambda ((and row `(,_ ,port . ,rest)))
                    (let ((protocol (cadr (assq port protocols))) (path (car rest)))
                      (cond ((null protocol)
                             (list row (format "The unit provides no port %s." port)))
                            ((and (eq protocol 'http) (not (and (stringp path) (string-prefix-p "/" path))))
                             (list row (format "The port %s speaks http: it is asked a path, which starts with /." port)))
                            ((and (not (eq protocol 'http)) (stringp path))
                             (list row (format "The port %s speaks %s, which has no paths: it is only opened." port protocol))))))
                  value))))

(cartone-defsetting
 'probes
 :wants "a list of (PROBE PORT PATH WORDS...): the probe is startup, readiness or liveness, the path only for a port that speaks http, and the words :delay, :period, :timeout, :failures and :successes, each with a number: ((readiness http \"/ready\" :period 10))"
 :check #'cartone--probes-check
 :lower (lambda (value _)
          (and value
               `(:container
                 ,(seq-map (pcase-lambda (`(,kind ,port . ,rest))
                             (let ((path (and (stringp (car rest)) (car rest))) (to (symbol-name port)))
                               (cons (alist-get kind cartone--probe-kinds)
                                     (cons (if path `(httpGet . ((path . ,path) (port . ,to)))
                                             `(tcpSocket . ((port . ,to))))
                                           (cartone--translate cartone--probe-words (if path (cdr rest) rest))))))
                           value))))
 :lift (lambda (container _ _)
         (when-let* ((probes (seq-keep
                              (pcase-lambda (`(,field . ,probe))
                                (when-let* ((kind (car (rassq field cartone--probe-kinds))))
                                  (let* ((get (alist-get 'httpGet probe))
                                         (port (alist-get 'port (or get (alist-get 'tcpSocket probe)))))
                                    `(,kind ,(intern port) ,@(and get (list (alist-get 'path get)))
                                            ,@(cartone--translate-back cartone--probe-words probe)))))
                              container)))
           (list probes))))

;;;; Who it is

(cartone-defsetting
 'account
 :wants "a list of (ANNOTATION VALUE), a symbol and a string, for an account of its own; nil for one with no annotations: ((cloud.example/role \"reader\"))"
 :check (lambda (value _)
          (or (cartone--rows value (lambda (row)
                                     (pcase row (`(,(and name (pred symbolp)) ,(pred stringp)) name))))
              (cartone--again value #'car "annotation")))
 :lower (lambda (value name)
          `(:pod ((serviceAccountName . ,name))
            :beside (((apiVersion . "v1") (kind . "ServiceAccount")
                      (metadata . ,(and value
                                        `((annotations . ,(seq-map (pcase-lambda (`(,key ,text)) (cons key text))
                                                                   value)))))))))
 :lift (lambda (_ pod beside)
         (when (alist-get 'serviceAccountName pod)
           (list (seq-map (pcase-lambda (`(,key . ,text)) (list key text))
                          (alist-get 'annotations (alist-get 'metadata (funcall beside "ServiceAccount"))))))))

(cartone-defsetting
 'user
 :wants "the number of a user that is not root, as the image has it: 1000. The container then runs with no privilege"
 :check (lambda (value _)
          (cond ((eql value 0) (list (list value "0 is root.")))
                ((not (natnump value)) (list (list value nil)))))
 :lower (lambda (value _)
          `(:container ((securityContext . ((runAsNonRoot . t)
                                            (runAsUser . ,value)
                                            (allowPrivilegeEscalation . :false)
                                            (capabilities . ((drop . ["ALL"])))
                                            (seccompProfile . ((type . "RuntimeDefault"))))))))
 :lift (lambda (container _ _)
         (when-let* ((context (alist-get 'securityContext container)))
           (list (alist-get 'runAsUser context)))))

(cartone-defsetting
 'pull
 :wants "a list of names of Secrets, as strings, with the credentials of the registries: (\"registry\")"
 :check (lambda (value _)
          (or (cartone--rows value (lambda (name) (and (stringp name) (cartone--like-p "[a-z0-9]\\([-.a-z0-9]*[a-z0-9]\\)?" name))))
              (cartone--again value #'identity "Secret")))
 :lower (lambda (value _)
          (and value `(:pod ((imagePullSecrets . ,(vconcat (seq-map (lambda (name) `((name . ,name))) value)))))))
 :lift (lambda (_ pod _)
         (when-let* ((secrets (alist-get 'imagePullSecrets pod)))
           (list (seq-map (lambda (s) (alist-get 'name s)) secrets)))))

;;;; What it finds on its disk, and how it ends

(cartone-defsetting
 'volumes
 :wants "a list of (NAME PATH SOURCE): a name in lowercase, where it is mounted, and where it comes from, as Kubernetes says it: ((scratch \"/tmp/work\" (emptyDir (medium . \"Memory\"))))"
 :check (lambda (value _)
          (or (cartone--rows value (lambda (row)
                                     (pcase row
                                       (`(,name ,path (,source . ,_))
                                        (and (symbolp name) (cartone--like-p "[a-z][a-z0-9]*" name)
                                             (stringp path) (string-prefix-p "/" path)
                                             source (symbolp source))))))
              (cartone--again value #'car "volume")
              (cartone--again value #'cadr "path")))
 :lower (lambda (value _)
          (and value
               `(:container ((volumeMounts . ,(vconcat (seq-map (pcase-lambda (`(,name ,path ,_))
                                                                  `((name . ,(symbol-name name)) (mountPath . ,path)))
                                                                value))))
                 :pod ((volumes . ,(vconcat (seq-map (pcase-lambda (`(,name ,_ ,source))
                                                       `((name . ,(symbol-name name)) ,source))
                                                     value)))))))
 :lift (lambda (container pod _)
         (when-let* ((mounts (alist-get 'volumeMounts container)))
           (list (seq-map (lambda (mount)
                            (let* ((name (alist-get 'name mount))
                                   (volume (seq-find (lambda (v) (equal (alist-get 'name v) name))
                                                     (alist-get 'volumes pod))))
                              (list (intern name) (alist-get 'mountPath mount)
                                    (seq-find (lambda (field) (not (eq (car field) 'name))) volume))))
                          mounts)))))

(cartone-defsetting
 'grace
 :wants "the seconds it has to end by itself, a number: 30"
 :check (lambda (value _) (unless (natnump value) (list (list value nil))))
 :lower (lambda (value _) `(:pod ((terminationGracePeriodSeconds . ,value))))
 :lift (lambda (_ pod _)
         (when-let* ((seconds (alist-get 'terminationGracePeriodSeconds pod))) (list seconds))))

(provide 'cartone-setting)
;;; cartone-setting.el ends here
