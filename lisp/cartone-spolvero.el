;;; cartone-spolvero.el --- From the graph to the resources, and back  -*- lexical-binding: t; -*-

;;; Commentary:
;; The spolvero carries the cartone to the wall as dots.  Here the dots are the resources of
;; Kubernetes, and each comes from one element of the graph, in one of four layers:
;;
;;   boundary  a box        a Namespace, and a NetworkPolicy that lets no one in
;;   address   a node that  a Service, a port for each port it provides
;;             provides
;;   edge      a wire       a ConfigMap that tells the consumer where the provider is, and a
;;                          NetworkPolicy that lets it in; to the world, an Ingress
;;   workload  a node       a Deployment, that reads the bindings of its ports, with what its
;;                          settings ask for, in it or beside it (`cartone-setting')
;;
;; The layer is the order they are applied in, whatever the wiring: an edge needs the address
;; of its provider, a workload the bindings of its ports.  A workload knows the names of its
;; bindings, which are its ports, and not who feeds them: wiring it again changes a ConfigMap,
;; not a Deployment.
;;
;; Kubernetes has limits the term does not: a namespace or a label is at most 63 characters,
;; the name of a port at most 15.  `cartone-limits' says where a graph passes them, in the words
;; of the term, before anything is sent.
;;
;; Back: `cartone-lift' reads the graph from the resources, from the fields Kubernetes reads;
;; `cartone-reach' says who may talk to whom by the rules of NetworkPolicy, which must be the
;; wiring (`cartone-wiring').  The readings for a person: `cartone-yaml' and `cartone-mermaid'.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'cartone)
(require 'cartone-setting)
(require 'cartone-check)
(require 'cartone-graph)

;;;; The resources of each element

(defun cartone--dotted (path) (mapconcat #'symbol-name path "."))
(defun cartone--joined (path) (mapconcat #'symbol-name path "-"))
(defun cartone--namespace (path) (cartone--joined (butlast path)))
(defun cartone--leaf (path) (symbol-name (car (last path))))

(defconst cartone-ingress-namespace "ingress"
  "The namespace from which the world comes in.")

(defun cartone--meta (name namespace labels)
  "The metadata of a resource called NAME in NAMESPACE, with LABELS."
  `((name . ,name) ,@(and namespace `((namespace . ,namespace))) (labels . ,labels)))

(defun cartone--selects (path)
  "The labels that pick the pods of the node at PATH."
  `((cartone.avit.io/node . ,(cartone--dotted path))))

(defun cartone--boundary (boundary)
  "The element of BOUNDARY: a namespace, where no one comes in unless allowed."
  (pcase-let* ((`(boundary ,path) boundary) (namespace (cartone--joined path)))
    (list 'boundary path
          (list `((apiVersion . "v1") (kind . "Namespace")
                  (metadata . ,(cartone--meta namespace nil
                                              `((cartone.avit.io/box . ,(cartone--dotted path))))))
                `((apiVersion . "networking.k8s.io/v1") (kind . "NetworkPolicy")
                  (metadata . ,(cartone--meta "deny" namespace nil))
                  (spec . ((podSelector) (policyTypes . ["Ingress"]))))))))

(defun cartone--address (node)
  "The element of the address of NODE, if it provides: its Service."
  (pcase-let ((`(node ,path ,_ ,_ ,provides . ,_) node))
    (when provides
      (list 'address path
            (list `((apiVersion . "v1") (kind . "Service")
                    (metadata . ,(cartone--meta (cartone--leaf path) (cartone--namespace path)
                                                (cartone--selects path)))
                    (spec . ((selector . ,(cartone--selects path))
                             (ports . ,(vconcat
                                        (seq-map (pcase-lambda (`(,port ,protocol ,number))
                                                   `((name . ,(symbol-name port))
                                                     (appProtocol . ,(symbol-name protocol))
                                                     (port . ,number)
                                                     (targetPort . ,(symbol-name port))))
                                                 provides)))))))))))

(defun cartone--binding-name (path port)
  "The name of the binding of PORT, that the node at PATH requires."
  (format "%s-%s" (cartone--leaf path) port))

(defconst cartone-pod-kinds '("Deployment")
  "The kinds of the resources that run pods: they are waited for and restarted.")

(defun cartone--beside (path resource)
  "RESOURCE, that a setting wants beside the node at PATH, named and labelled."
  (let ((meta (append (cartone--meta (cartone--leaf path) (cartone--namespace path) (cartone--selects path))
                      (alist-get 'metadata resource))))
    (seq-map (lambda (field) (if (eq (car field) 'metadata) (cons 'metadata meta) field)) resource)))

(defun cartone--workload (node)
  "The element of the workload of NODE: its Deployment, after what is beside it.
It knows the names of its bindings, which are its ports, and not who feeds
them; and where its settings go, not what they are."
  (pcase-let* ((`(node ,path ,image ,replicas ,provides ,requires ,settings) node)
               (asked (cartone-lower-settings settings (cartone--leaf path))))
    (list 'workload path
          `(,@(seq-map (lambda (resource) (cartone--beside path resource)) (plist-get asked :beside))
            ((apiVersion . "apps/v1") (kind . "Deployment")
                  (metadata . ,(cartone--meta (cartone--leaf path) (cartone--namespace path)
                                              (cartone--selects path)))
                  (spec . ((replicas . ,replicas)
                           (selector . ((matchLabels . ,(cartone--selects path))))
                           (template
                            . ((metadata . ((labels . ,(cartone--selects path))))
                               (spec
                                . ((containers
                                    . [((name . ,(cartone--leaf path))
                                        (image . ,image)
                                        ,@(and provides
                                               `((ports . ,(vconcat
                                                            (seq-map (pcase-lambda (`(,port ,_ ,number))
                                                                       `((name . ,(symbol-name port))
                                                                         (containerPort . ,number)))
                                                                     provides)))))
                                        ,@(and requires
                                               `((envFrom . ,(vconcat
                                                              (seq-map (pcase-lambda (`(,port ,_))
                                                                         `((configMapRef
                                                                            . ((name . ,(cartone--binding-name path port))))))
                                                                       requires)))))
                                        ,@(plist-get asked :container))])
                                   ,@(plist-get asked :pod))))))))))))

(defun cartone--edge-labels (provider consumer protocol)
  "The labels of the resources of the edge from PROVIDER to CONSUMER.
The edge speaks PROTOCOL."
  (pcase-let ((`(,ppath ,pport) provider) (`(,cpath ,cport) consumer))
    `((cartone.avit.io/provider . ,(cartone--dotted ppath))
      (cartone.avit.io/provider-port . ,(symbol-name pport))
      (cartone.avit.io/consumer . ,(cartone--dotted cpath))
      (cartone.avit.io/consumer-port . ,(symbol-name cport))
      (cartone.avit.io/protocol . ,(symbol-name protocol)))))

(defun cartone--allow (provider name from labels)
  "The NetworkPolicy NAME that lets FROM, a list of peers, reach PROVIDER."
  (pcase-let ((`(,ppath ,pport) provider))
    `((apiVersion . "networking.k8s.io/v1") (kind . "NetworkPolicy")
      (metadata . ,(cartone--meta name (cartone--namespace ppath) labels))
      (spec . ((podSelector . ((matchLabels . ,(cartone--selects ppath))))
               (policyTypes . ["Ingress"])
               (ingress . [((from . ,from) (ports . [((port . ,(symbol-name pport)))]))]))))))

(defun cartone--ingress (ppath pport name labels)
  "The Ingress NAME that sends the world to PPORT of the node at PPATH.
LABELS are those of its edge."
  (let* ((port `((name . ,(symbol-name pport))))
         (service `((name . ,(cartone--leaf ppath)) (port . ,port)))
         (path `((path . "/") (pathType . "Prefix") (backend . ((service . ,service)))))
         (rule `((http . ((paths . ,(vector path)))))))
    `((apiVersion . "networking.k8s.io/v1") (kind . "Ingress")
      (metadata . ,(cartone--meta name (cartone--namespace ppath) labels))
      (spec . ((rules . ,(vector rule)))))))

(defun cartone--edge (graph edge)
  "The element of EDGE of GRAPH.
Inside: a binding, the ConfigMap that tells the consumer where the provider is,
and an allowance, the NetworkPolicy that lets it in.  To the world: an Ingress,
and the allowance for the namespace of the ingress."
  (pcase-let* ((`(edge ,provider ,consumer ,protocol) edge)
               (`(,ppath ,pport) provider)
               (`(,cpath ,cport) consumer)
               (labels (cartone--edge-labels provider consumer protocol))
               (number (nth 2 (assq pport (nth 4 (cartone-node graph ppath)))))
               (host (format "%s.%s.svc.cluster.local" (cartone--leaf ppath) (cartone--namespace ppath))))
    (list 'edge consumer
          (if (equal cpath '(world))
              (list (cartone--ingress ppath pport (symbol-name cport) labels)
                    (cartone--allow provider (format "world.%s" cport)
                                    `[((namespaceSelector
                                        . ((matchLabels . ((kubernetes.io/metadata.name . ,cartone-ingress-namespace))))))]
                                    labels))
            (list `((apiVersion . "v1") (kind . "ConfigMap")
                      (metadata . ,(cartone--meta (cartone--binding-name cpath cport)
                                                  (cartone--namespace cpath) labels))
                      (data . ,(cartone-binding cport protocol host number)))
                    (cartone--allow provider (format "%s.%s" (cartone--dotted cpath) cport)
                                    `[((namespaceSelector
                                        . ((matchLabels . ((kubernetes.io/metadata.name . ,(cartone--namespace cpath))))))
                                       (podSelector . ((matchLabels . ,(cartone--selects cpath)))))]
                                    labels))))))

(defun cartone-elements (graph)
  "The elements of GRAPH, in the order they can be applied.
Each is (KIND KEY RESOURCES).
Boundaries, then addresses, then edges, then workloads: an edge needs the
address of its provider, a workload the bindings of its ports.  The order does
not depend on the wiring, so a cycle in it is no cycle here."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries) graph))
    (append (seq-map #'cartone--boundary boundaries)
            (seq-keep #'cartone--address nodes)
            (seq-map (lambda (edge) (cartone--edge graph edge)) edges)
            (seq-map #'cartone--workload nodes))))

;;;; The limits of Kubernetes

(defun cartone-limits (graph)
  "Where GRAPH passes the limits of Kubernetes.
They are problems in the words of the term."
  (pcase-let ((`(graph ,nodes ,_ ,boundaries) graph))
    (append
     (seq-keep (pcase-lambda (`(boundary ,path))
                 (let ((name (cartone--joined path)))
                   (when (> (length name) 63)
                     (cartone-problem 'too-long :at path :what "The namespace" :value name :limit 63
                                      :why "It is the path of the box, joined with hyphens: shorter names on the path make it shorter."))))
               boundaries)
     (seq-mapcat
      (pcase-lambda (`(node ,path ,_ ,_ ,provides . ,_))
        (append
         (let ((label (cartone--dotted path)))
           (when (> (length label) 63)
             (list (cartone-problem 'too-long :at path :what "The label cartone.avit.io/node" :value label :limit 63
                                    :why "It is the path of the unit, joined with dots, and it picks its pods: shorter names on the path make it shorter."))))
         (seq-keep (pcase-lambda (`(,port . ,_))
                     (when (> (length (symbol-name port)) 15)
                       (cartone-problem 'too-long :at path :what (format "The name of the port %s" port)
                                        :value (symbol-name port) :limit 15
                                        :why "It is the name of a port of the container, and of the Service.")))
                   provides)))
      nodes))))

(cartone-deftext too-long "a name too long for Kubernetes" (at what value limit why)
  (format "%s of %s is %s: %d characters, and Kubernetes takes at most %d."
          what (cartone-path-text at) value (length value) limit)
  why)

(defun cartone-spolvero (graph)
  "The resources of GRAPH: those of each element, and no other.
If a name passes the limits of Kubernetes, it signals `cartone-wrong'."
  (cartone-ensure (cartone-limits graph))
  (seq-mapcat #'caddr (cartone-elements graph)))

(defun cartone-ref (resource)
  "Who RESOURCE is: Kind/namespace/name, or Kind/name."
  (let ((meta (alist-get 'metadata resource)))
    (string-join (seq-keep #'identity (list (alist-get 'kind resource)
                                            (alist-get 'namespace meta)
                                            (alist-get 'name meta)))
                 "/")))

;;;; Reading the resources back

(defun cartone--label (resource name)
  "The label NAME of RESOURCE."
  (alist-get name (alist-get 'labels (alist-get 'metadata resource))))

(defun cartone--path (dotted)
  "The path written DOTTED."
  (seq-map #'intern (split-string dotted "\\.")))

(defun cartone--of-kind (kind resources)
  "The RESOURCES of KIND."
  (seq-filter (lambda (r) (equal (alist-get 'kind r) kind)) resources))

(defun cartone-lift (resources)
  "The graph that RESOURCES are of: what is read back from the cluster.
It reads the fields that Kubernetes reads, not a copy of the graph."
  (let ((services (cartone--of-kind "Service" resources))
        (maps (cartone--of-kind "ConfigMap" resources)))
    (list
     'graph
     (seq-map
      (lambda (deployment)
        (let* ((path (cartone--path (cartone--label deployment 'cartone.avit.io/node)))
               (spec (alist-get 'spec deployment))
               (pod (alist-get 'spec (alist-get 'template spec)))
               (container (aref (alist-get 'containers pod) 0))
               (beside (lambda (kind)
                         (seq-find (lambda (r) (equal (cartone--label r 'cartone.avit.io/node) (cartone--dotted path)))
                                   (cartone--of-kind kind resources))))
               (service (seq-find (lambda (s) (equal (cartone--label s 'cartone.avit.io/node)
                                                     (cartone--dotted path)))
                                  services)))
          (list 'node path (alist-get 'image container) (alist-get 'replicas spec)
                (seq-map (lambda (port)
                           (let ((name (alist-get 'name port)))
                             (list (intern name)
                                   (intern (alist-get 'appProtocol
                                                      (seq-find (lambda (p) (equal (alist-get 'name p) name))
                                                                (alist-get 'ports (alist-get 'spec service)))))
                                   (alist-get 'containerPort port))))
                         (alist-get 'ports container))
                (seq-map (lambda (from)
                           (let* ((name (alist-get 'name (alist-get 'configMapRef from)))
                                  (binding (seq-find (lambda (m) (equal (alist-get 'name (alist-get 'metadata m)) name)
                                                       )
                                                     (seq-filter (lambda (m) (equal (alist-get 'namespace (alist-get 'metadata m))
                                                                                    (cartone--namespace path)))
                                                                 maps))))
                             (list (intern (cartone--label binding 'cartone.avit.io/consumer-port))
                                   (intern (cartone--label binding 'cartone.avit.io/protocol)))))
                         (alist-get 'envFrom container))
                (cartone-lift-settings container pod beside))))
      (cartone--of-kind "Deployment" resources))
     (seq-map (lambda (r)
                (list 'edge
                      (list (cartone--path (cartone--label r 'cartone.avit.io/provider))
                            (intern (cartone--label r 'cartone.avit.io/provider-port)))
                      (list (cartone--path (cartone--label r 'cartone.avit.io/consumer))
                            (intern (cartone--label r 'cartone.avit.io/consumer-port)))
                      (intern (cartone--label r 'cartone.avit.io/protocol))))
              (append maps (cartone--of-kind "Ingress" resources)))
     (seq-map (lambda (ns) (list 'boundary (cartone--path (cartone--label ns 'cartone.avit.io/box))))
              (cartone--of-kind "Namespace" resources)))))

;;;; Who may talk to whom, by the rules of NetworkPolicy

(defun cartone--matches (selector labels)
  "Whether the matchLabels of SELECTOR are among LABELS.
No selector matches all."
  (seq-every-p (pcase-lambda (`(,key . ,value)) (equal (alist-get key labels) value))
               (alist-get 'matchLabels selector)))

(defun cartone-reach (resources)
  "Who may reach whom in RESOURCES, as NetworkPolicy says.
A list of (CONSUMER PROVIDER PORT).
Each is a node, by its dotted path.  Every namespace denies; a pod is let in
by a policy of its namespace that picks it, from a peer that picks the other
pod and its namespace, on a port of the pod."
  (let* ((pods (seq-map (lambda (d)
                          (let ((meta (alist-get 'metadata d)))
                            (list (alist-get 'namespace meta)
                                  (alist-get 'labels (alist-get 'metadata (alist-get 'template (alist-get 'spec d))))
                                  (seq-map (lambda (p) (alist-get 'name p))
                                           (alist-get 'ports (aref (alist-get 'containers (alist-get 'spec (alist-get 'template (alist-get 'spec d)))) 0))))))
                        (cartone--of-kind "Deployment" resources)))
         (policies (cartone--of-kind "NetworkPolicy" resources)))
    (seq-sort-by
     #'prin1-to-string #'string<
     (seq-uniq
      (seq-mapcat
       (pcase-lambda (`(,ns ,labels ,ports))
         (seq-mapcat
          (pcase-lambda (`(,cns ,clabels ,_))
            (seq-keep
             (lambda (port)
               (and (seq-some
                     (lambda (policy)
                       (let ((spec (alist-get 'spec policy)))
                         (and (equal (alist-get 'namespace (alist-get 'metadata policy)) ns)
                              (cartone--matches (alist-get 'podSelector spec) labels)
                              (seq-some
                               (lambda (rule)
                                 (and (seq-some (lambda (p) (equal (alist-get 'port p) port)) (alist-get 'ports rule))
                                      (seq-some (lambda (peer)
                                                  (and (cartone--matches (alist-get 'namespaceSelector peer)
                                                                         `((kubernetes.io/metadata.name . ,cns)))
                                                       (cartone--matches (alist-get 'podSelector peer) clabels)))
                                                (alist-get 'from rule))))
                               (alist-get 'ingress spec)))))
                     policies)
                    (list (alist-get 'cartone.avit.io/node clabels)
                          (alist-get 'cartone.avit.io/node labels)
                          port)))
             ports))
          pods))
       pods)))))

(defun cartone-wiring (graph)
  "Who is wired to whom in GRAPH, inside: as `cartone-reach' says it."
  (seq-sort-by #'prin1-to-string #'string<
               (seq-uniq
                (seq-keep (pcase-lambda (`(edge (,ppath ,pport) (,cpath ,_) ,_))
                            (unless (equal cpath '(world))
                              (list (cartone--dotted cpath) (cartone--dotted ppath) (symbol-name pport))))
                          (nth 2 graph)))))

;;;; Other readings

(defun cartone-mermaid (graph)
  "GRAPH as a flowchart of Mermaid.
The boxes are nested, and the edges go from who provides."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries) graph))
    (let ((id (lambda (path) (replace-regexp-in-string "[^a-z0-9]" "_" (cartone--dotted path)))))
      (cl-labels ((inside (path depth)
                    (let ((pad (make-string (* 2 depth) ?\s)))
                      (append
                       (list (format "%ssubgraph %s[\"%s\"]" pad (funcall id path) (car (last path))))
                       (seq-map (pcase-lambda (`(node ,npath ,image . ,_))
                                  (format "%s  %s[\"%s<br/><small>%s</small>\"]"
                                          pad (funcall id npath) (cartone--leaf npath) image))
                                (seq-filter (lambda (n) (equal (butlast (nth 1 n)) path)) nodes))
                       (seq-mapcat (lambda (b) (inside (cadr b) (1+ depth)))
                                   (seq-filter (lambda (b) (equal (butlast (cadr b)) path)) boundaries))
                       (list (format "%send" pad))))))
        (string-join
         (append
          (list "flowchart LR" "  world((world))")
          (mapcar (lambda (line) (concat "  " line))
                  (inside (cadr (seq-find (lambda (b) (null (cdr (cadr b)))) boundaries)) 0))
          (seq-map (pcase-lambda (`(edge (,ppath ,pport) (,cpath ,cport) ,protocol))
                     (format "  %s -- \"%s → %s · %s\" --> %s"
                             (funcall id ppath) pport cport protocol
                             (if (equal cpath '(world)) "world" (funcall id cpath))))
                   edges))
         "\n")))))

(defun cartone-yaml (resources)
  "RESOURCES as YAML documents."
  (mapconcat (lambda (r) (string-join (cartone--yaml-lines r 0) "\n")) resources "\n---\n"))

(defun cartone--alist-p (value)
  "Whether VALUE is a map: a list of (SYMBOL . VALUE)."
  (and (consp value) (consp (car value)) (symbolp (caar value))))

(defconst cartone--yaml-words '("true" "false" "null" "yes" "no" "on" "off" "y" "n")
  "The words that YAML 1.1 reads as something else than a string, in any case.")

(defun cartone--scalar (value)
  "VALUE as a scalar of YAML.
A string stays a string; t is true, :false is false, nil the empty map."
  (cond ((null value) "{}")
        ((eq value t) "true")
        ((eq value :false) "false")
        ((numberp value) (number-to-string value))
        ((not (stringp value)) (prin1-to-string value))
        ((and (string-match-p "\\`[A-Za-z/][-A-Za-z0-9./_]*\\(:[-A-Za-z0-9./_]+\\)?\\'" value)
              (not (member (downcase value) cartone--yaml-words)))
         value)
        ;; YAML reads the strings of JSON, escapes and all.
        (t (json-encode-string value))))

(defun cartone--yaml-lines (value indent)
  "The lines of the map or sequence VALUE, at INDENT."
  (let ((pad (make-string indent ?\s)))
    (if (vectorp value)
        (seq-mapcat (lambda (item)
                      (if (cartone--alist-p item)
                          (let ((lines (cartone--yaml-lines item (+ indent 2))))
                            (cons (concat pad "- " (substring (car lines) (+ indent 2))) (cdr lines)))
                        (list (format "%s- %s" pad (cartone--scalar item)))))
                    value)
      (seq-mapcat (pcase-lambda (`(,key . ,item))
                    (cond ((cartone--alist-p item)
                           (cons (format "%s%s:" pad key) (cartone--yaml-lines item (+ indent 2))))
                          ((and (vectorp item) (> (length item) 0))
                           (if (seq-some #'cartone--alist-p item)
                               (cons (format "%s%s:" pad key) (cartone--yaml-lines item indent))
                             (list (format "%s%s: [%s]" pad key (mapconcat #'cartone--scalar item ", ")))))
                          ((vectorp item) (list (format "%s%s: []" pad key)))
                          (t (list (format "%s%s: %s" pad key (cartone--scalar item))))))
                  value))))

(provide 'cartone-spolvero)
;;; cartone-spolvero.el ends here
