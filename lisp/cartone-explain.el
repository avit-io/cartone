;;; cartone-explain.el --- What the cluster says, in the words of the term  -*- lexical-binding: t; -*-

;;; Commentary:
;; When the cluster refuses a resource, it says so in the words of the resource: a kind, a name,
;; a field path, spec.template.spec.containers[0].image.  When a pod does not start, it says a
;; reason, ImagePullBackOff, on a pod whose name has a hash in it.  Who wrote the term has to go
;; back from there to what they wrote.
;;
;; Here the way back is known, because every resource comes from one element of the graph.
;; `cartone-explain' takes what the cluster said and gives a problem whose place is in the term:
;;
;;   (refused REF STATUS)            the API refused the resource REF; STATUS is the Status it
;;                                   answered, the alist of its JSON
;;   (waiting REF REASON MESSAGE)    the pods of the Deployment REF wait, for REASON
;;
;; A refusal names the element and says each field in the words of the term, with what
;; Kubernetes said beside it.  A wait says the unit, its image, and what it reads from its wires:
;; where it comes from, and which ConfigMap carries it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cartone-check)
(require 'cartone-spolvero)

(defun cartone-element-of (graph ref)
  "The element of GRAPH that makes the resource REF, or nil."
  (seq-find (lambda (element) (member ref (seq-map #'cartone-ref (caddr element))))
            (cartone-elements graph)))

(defun cartone--element-path (element)
  "The path of the term that ELEMENT comes from."
  (pcase element
    (`(edge (,path ,_) . ,_) (if (equal path '(world)) nil path))
    (`(,_ ,path . ,_) path)))

(defun cartone--edge-of (graph consumer)
  "The edge of GRAPH that feeds CONSUMER, (PATH PORT)."
  (seq-find (lambda (edge) (equal (nth 2 edge) consumer)) (nth 2 graph)))

(defun cartone--element-text (graph element)
  "What ELEMENT of GRAPH is, in the words of the term."
  (pcase element
    (`(boundary ,path . ,_) (format "the box %s" (cartone-path-text path)))
    (`(raw ,path . ,_) (format "a resource that the raw %s gives as it is" (cartone-path-text path)))
    (`(address ,path . ,_) (format "the address of the unit %s" (cartone-path-text path)))
    (`(workload ,path . ,_) (format "the workload of the unit %s" (cartone-path-text path)))
    (`(edge ((world) ,port) . ,_)
     (pcase-let ((`(edge (,ppath ,pport) . ,_) (cartone--edge-of graph (list '(world) port))))
       (format "the wire from %s, port %s, to the world as %s" (cartone-path-text ppath) pport port)))
    (`(edge (,cpath ,cport) . ,_)
     (pcase-let ((`(edge (,ppath ,pport) . ,_) (cartone--edge-of graph (list cpath cport))))
       (format "the wire from %s, port %s, to %s, port %s"
               (cartone-path-text ppath) pport (cartone-path-text cpath) cport)))))

(defun cartone--setting-text (node ref field)
  "The setting of NODE that writes FIELD of its resource REF, in words; or nil.
The cards know where they write, so nothing is said here of any of them."
  (pcase-let* ((`(node ,path ,_ ,_ ,_ ,_ ,settings) node)
               (kind (car (split-string ref "/")))
               (setting
                (save-match-data
                  (cl-flet ((at (place field) (cartone-setting-at settings (cartone--leaf path) place field)))
                    (cond ((not (member kind cartone-pod-kinds)) (at :beside kind))
                          ((string-match "\\`spec\\.template\\.spec\\.containers\\[0\\]\\.\\([A-Za-z]+\\)" field)
                           (at :container (intern (match-string 1 field))))
                          ((string-match "\\`spec\\.template\\.spec\\.\\([A-Za-z]+\\)" field)
                           (at :pod (intern (match-string 1 field)))))))))
    (and setting (format "the word :%s of the unit (%s)" setting field))))

(defun cartone--field-text (graph element ref field)
  "FIELD of the resource REF of ELEMENT of GRAPH, in the words of the term."
  (let* ((path (cartone--element-path element))
         (node (and path (cartone-node graph path)))
         (provides (nth 4 node))
         (setting (and (eq (car element) 'workload) (cartone--setting-text node ref field))))
    (cl-flet ((nth-port (index) (car (nth (string-to-number index) provides))))
      (cond
       ((eq (car element) 'raw) field)
       (setting)
       ((string-match "containers\\[0\\]\\.image\\'" field)
        (format "the image of the unit, %S" (nth 2 node)))
       ((string-match "containers\\[0\\]\\.ports\\[\\([0-9]+\\)\\]" field)
        (format "the port %s of the unit" (nth-port (match-string 1 field))))
       ((string-match "\\`spec\\.ports\\[\\([0-9]+\\)\\]" field)
        (format "the port %s of the unit" (nth-port (match-string 1 field))))
       ((string-match "\\`spec\\.replicas\\'" field)
        (format "the replicas of the unit, %s" (nth 3 node)))
       ((string-match "\\`spec\\.\\(rules\\|tls\\|ingressClassName\\)" field)
        (format "how the port %s is shown to the world (%s)" (cadr (cadr element)) field))
       ((string-match "envFrom" field) "the bindings of the ports it requires")
       ((string-match "\\`data\\." field) "what the wire tells the consumer")
       ((string-match "\\`metadata\\.name\\'" field) "its name, made from the path")
       ((string-match "\\`metadata\\.namespace\\'" field) "its namespace, the path of its box")
       ((string-match "\\`metadata\\.labels" field) "a label, made from the path")
       (t field)))))

(defun cartone--bindings (graph path)
  "What the unit at PATH of GRAPH reads from its wires.
Each is (VARIABLES FROM CONFIGMAP)."
  (seq-keep (pcase-lambda (`(edge (,ppath ,pport) (,cpath ,cport) ,protocol))
              (when (equal cpath path)
                (list (mapconcat (lambda (told) (symbol-name (car told))) (cartone-binding cport protocol "" 0) ", ")
                      (format "%s, port %s" (cartone-path-text ppath) pport)
                      (format "ConfigMap %s/%s" (cartone--namespace path) (cartone--binding-name path cport)))))
            (nth 2 graph)))

(defun cartone-explain (graph event)
  "EVENT, something the cluster said about GRAPH, in the words of the term.
The answer is a problem.
EVENT is (refused REF STATUS) or (waiting REF REASON MESSAGE): see the
commentary of this file."
  (pcase event
    (`(refused ,ref ,status)
     (let ((element (cartone-element-of graph ref)))
       (if (not element)
           (cartone-problem 'stranger :at '(cluster) :ref ref :message (alist-get 'message status))
         (cartone-problem
          'refused :at (or (cartone--element-path element) (list (car (nth 1 (car (nth 3 graph))))))
          :ref ref :what (cartone--element-text graph element)
          :reason (alist-get 'reason status) :message (alist-get 'message status)
          :causes (seq-map (lambda (cause)
                             (list (cartone--field-text graph element ref (or (alist-get 'field cause) ""))
                                   (alist-get 'message cause)))
                           (alist-get 'causes (alist-get 'details status)))))))
    (`(waiting ,ref ,reason ,message)
     (let ((element (cartone-element-of graph ref)))
       (if (not (eq (car element) 'workload))
           (cartone-problem 'stranger :at '(cluster) :ref ref :message message)
         (let ((node (cartone-node graph (cadr element))))
           (cartone-problem 'waiting :at (cadr element) :ref ref :reason reason :message message
                            :image (nth 2 node) :bindings (cartone--bindings graph (cadr element)))))))))

(defconst cartone--reasons
  '(("AlreadyExists" . "A resource with this name is already there, and it is not of this element: another system, or someone by hand, wants the same name.")
    ("Forbidden" . "The cluster does not let this be done: a policy of the cluster (an admission webhook, a quota), a namespace being deleted, or rights (RBAC) that are missing.")
    ("Conflict" . "Someone changed it after it was read: the plan is to be made again from what is there now.")
    ("Invalid" . "Kubernetes does not take a field of it."))
  "What a reason of a refusal means, for who wrote the term.")

(cartone-deftext refused "the cluster refused a resource" (ref what reason message causes)
  (format "Kubernetes refused %s, which is %s: %s." ref what reason)
  (alist-get reason cartone--reasons nil nil #'equal)
  (and causes "In the words of the term:")
  (and causes (cons 'code (seq-map (pcase-lambda (`(,field ,said)) (format "%s: %s" field said)) causes)))
  "As Kubernetes said it:"
  (list 'code message))

(defconst cartone--waits
  '(("ImagePullBackOff" . image) ("ErrImagePull" . image) ("InvalidImageName" . image)
    ("CrashLoopBackOff" . crash) ("RunContainerError" . crash)
    ("CreateContainerConfigError" . binding))
  "What a reason of a wait is about.")

(cartone-deftext waiting "a unit that does not start" (at ref reason message image bindings)
  (format "The pods of %s, the unit %s, wait: %s." ref (cartone-path-text at) reason)
  (pcase (alist-get reason cartone--waits nil nil #'equal)
    ('image (format "Kubernetes cannot pull the image of the unit, %S. The image is written in the unit: the name or the tag is wrong, or the registry wants credentials." image))
    ('crash "The container starts and exits, again and again. What it reads at the start, from its wires, is where to look first:")
    ('binding "A binding the unit reads is not there. The plan applies the bindings before the workloads: it was taken away after.")
    (_ message))
  (and (memq (alist-get reason cartone--waits nil nil #'equal) '(crash binding)) bindings
       (cons 'code (seq-map (pcase-lambda (`(,variables ,from ,map)) (format "%-24s from %s (%s)" variables from map))
                            bindings)))
  (and (eq (alist-get reason cartone--waits nil nil #'equal) 'crash)
       (format "Its log says why: kubectl logs -n %s deploy/%s --previous"
               (cartone--namespace at) (cartone--leaf at))))

(cartone-deftext stranger "a resource of no element" (ref message)
  (format "%s is not made by this graph: another system made it, or someone by hand." ref)
  (and message "Kubernetes said:")
  (and message (list 'code message)))

(provide 'cartone-explain)
;;; cartone-explain.el ends here
