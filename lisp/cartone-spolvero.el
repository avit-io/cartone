;;; cartone-spolvero.el --- From the graph to the resources, and back  -*- lexical-binding: t; -*-

;;; Commentary:
;; The spolvero carries the cartone to the wall as dots.  Here the dots are the resources of
;; Kubernetes, and each comes from one element of the graph, in one of five layers:
;;
;;   boundary  a box        a Namespace, and a NetworkPolicy that lets no one in
;;   raw       a raw        its resources, with the names it says, and no other change
;;   address   a node that  a Service, a port for each port it provides
;;             provides
;;   edge      a wire       a ConfigMap that tells the consumer where the provider is, and a
;;                          NetworkPolicy that lets it in; to the world, an Ingress; from a raw,
;;                          the ConfigMap alone, since what it provides is elsewhere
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

(defun cartone--meta (name namespace labels)
  "The metadata of a resource called NAME in NAMESPACE, with LABELS."
  `((name . ,name) ,@(and namespace `((namespace . ,namespace))) (labels . ,labels)))

(defun cartone--selects (path)
  "The labels that pick the pods of the node at PATH."
  `((cartone.avit.io/node . ,(cartone--dotted path))))

(defun cartone--boundary (boundary)
  "The element of BOUNDARY: a namespace, where no one comes in unless allowed."
  (pcase-let* ((`(boundary ,path . ,asked) boundary) (namespace (cartone--joined path)))
    (list 'boundary path
          (list `((apiVersion . "v1") (kind . "Namespace")
                  (metadata . ,(cartone--meta namespace nil
                                              `((cartone.avit.io/box . ,(cartone--dotted path)) ,@(car asked)))))
                `((apiVersion . "networking.k8s.io/v1") (kind . "NetworkPolicy")
                  (metadata . ,(cartone--meta "deny" namespace nil))
                  (spec . ((podSelector) (policyTypes . ["Ingress"]))))))))

(defun cartone--json (value)
  "VALUE, of a resource, as JSON.  It is YAML too, on one line."
  (cond ((null value) "{}")
        ((eq value t) "true")
        ((eq value :false) "false")
        ((numberp value) (number-to-string value))
        ((stringp value) (json-encode-string value))
        ((symbolp value) (json-encode-string (symbol-name value)))
        ((vectorp value) (format "[%s]" (mapconcat #'cartone--json value ",")))
        (t (format "{%s}" (mapconcat (pcase-lambda (`(,key . ,item))
                                       (concat (json-encode-string (format "%s" key)) ":" (cartone--json item)))
                                     value ",")))))

(defun cartone--said (value)
  "VALUE, its references told, with what it computes computed: texts and JSON."
  (pcase value
    (`(:text . ,parts) (mapconcat (lambda (part) (format "%s" part)) parts ""))
    (`(:json ,document) (cartone--json (cartone--said document)))
    ((pred vectorp) (vconcat (seq-map #'cartone--said value)))
    ((pred consp) (seq-map (lambda (field)
                             (if (consp field) (cons (car field) (cartone--said (cdr field))) field))
                           value))
    (_ value)))

(defun cartone--settle (path resource)
  "RESOURCE, of the raw at PATH, with its references told and its name complete.
It is called as the raw, and is in the namespace of its box, if it does not
say otherwise.  A resource with (namespace), and nothing in it, is of the
whole cluster, and is called with its whole path.  To settle again changes
nothing."
  (let* ((own (cartone--namespace path))
         ;; The name it has if it says none: (:self), which so does not depend on itself.
         (self (if (equal (assq 'namespace (alist-get 'metadata resource)) '(namespace))
                   (cartone--joined path)
                 (and path (cartone--leaf path))))
         (told (cartone--said
                (cartone-map-refs (lambda (ref)
                                    (pcase ref
                                      (`(:name ,unit) (cartone--leaf unit))
                                      ('(:namespace) own)
                                      ('(:self) self)))
                                  resource)))
         (meta (alist-get 'metadata told))
         (namespace (if-let* ((said (assq 'namespace meta))) (cdr said) own))
         (name (or (alist-get 'name meta) self)))
    `((apiVersion . ,(alist-get 'apiVersion told)) (kind . ,(alist-get 'kind told))
      (metadata . ((name . ,name) (namespace . ,namespace)
                   ,@(seq-remove (lambda (field) (or (memq (car field) '(name namespace)) (equal field '(labels))))
                                 meta)))
      ,@(seq-remove (lambda (field) (memq (car field) '(apiVersion kind metadata))) told))))

(defun cartone--with-metadata (resource function)
  "RESOURCE with its metadata changed by FUNCTION."
  (seq-map (lambda (field)
             (if (eq (car field) 'metadata) (cons 'metadata (funcall function (cdr field))) field))
           resource))

(defun cartone--raw (raw)
  "The element of RAW, if it has resources: them, marked as its own."
  (pcase-let ((`(raw ,path ,resources ,_) raw))
    (when resources
      (list 'raw path
            (seq-map (lambda (resource)
                       (cartone--with-metadata
                        (cartone--settle path resource)
                        (lambda (meta)
                          `((labels . ((cartone.avit.io/raw . ,(cartone--dotted path)) ,@(alist-get 'labels meta)))
                            ,@(seq-remove (lambda (field) (or (eq (car field) 'labels) (equal field '(namespace))))
                                          meta)))))
                     resources)))))

(defun cartone-seen (graph)
  "GRAPH as its resources can tell it, which is what `cartone-lift' gives back.
The names that the raws say are told.  What leaves no trace is left out: a
port of a raw that no wire uses, and a raw with neither ports nor resources."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries ,raws) graph))
    (list 'graph nodes edges boundaries
          (seq-keep (pcase-lambda (`(raw ,path ,resources ,provides))
                      (let ((wired (seq-filter (lambda (provide)
                                                 (seq-some (lambda (edge) (equal (nth 1 edge) (list path (car provide))))
                                                           edges))
                                               provides)))
                        (when (or resources wired)
                          (list 'raw path (seq-map (lambda (r) (cartone--settle path r)) resources) wired))))
                    raws))))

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

(defun cartone--ingress (ppath pport name labels exposure)
  "The Ingress NAME that sends the world to PPORT of the node at PPATH.
LABELS are those of its edge, and EXPOSURE how it is shown."
  (let* ((port `((name . ,(symbol-name pport))))
         (service `((name . ,(cartone--leaf ppath)) (port . ,port)))
         (path `((path . "/") (pathType . "Prefix") (backend . ((service . ,service)))))
         (rule (lambda (host) `((host . ,host) (http . ((paths . ,(vector path))))))))
    (let-alist exposure
      `((apiVersion . "networking.k8s.io/v1") (kind . "Ingress")
        (metadata . (,@(cartone--meta name (cartone--namespace ppath) labels)
                     ,@(and .annotations `((annotations . ,.annotations)))))
        (spec . (,@(and .class `((ingressClassName . ,.class)))
                 (rules . ,(vconcat (seq-map rule .hosts)))
                 ,@(and .tls `((tls . [((hosts . ,(vconcat .hosts)) (secretName . ,.tls))])))))))))

(defun cartone--where (graph provider)
  "Where PROVIDER of GRAPH, (PATH PORT), answers: (HOST NUMBER)."
  (pcase-let ((`(,path ,port) provider))
    (if-let* ((raw (cartone-raw-at graph path)))
        (reverse (seq-drop (assq port (nth 3 raw)) 2))
      (list (format "%s.%s.svc.cluster.local" (cartone--leaf path) (cartone--namespace path))
            (nth 2 (assq port (nth 4 (cartone-node graph path))))))))

(defun cartone-tells (graph path port)
  "How the node at PATH of GRAPH is told where what feeds its PORT is."
  (cddr (assq port (nth 5 (cartone-node graph path)))))

(defconst cartone--tells-annotation 'cartone.avit.io/tells
  "The annotation of a binding that says how it was told, as Lisp.
A text made of an address does not say which address: this does.")

(defconst cartone--address-annotation 'cartone.avit.io/address
  "The annotation of a binding from a raw that says its address, HOST:NUMBER.")

(defun cartone--edge (graph edge)
  "The element of EDGE of GRAPH.
Inside: a binding, the ConfigMap that tells the consumer where the provider is,
and an allowance, the NetworkPolicy that lets it in.  To the world: an Ingress,
and the allowance for the namespace of the ingress.  From a raw: the binding,
and no allowance, since there are no pods here to reach."
  (pcase-let* ((`(edge ,provider ,consumer ,protocol . ,shown) edge)
               (`(,ppath ,pport) provider)
               (`(,cpath ,cport) consumer)
               (labels (cartone--edge-labels provider consumer protocol))
               (`(,host ,number) (cartone--where graph provider))
               (tells (cartone-tells graph cpath cport)))
    (list 'edge consumer
          (if (equal cpath '(world))
              (list (cartone--ingress ppath pport (symbol-name cport) labels (car shown))
                    (cartone--allow provider (format "world.%s" cport)
                                    `[((namespaceSelector
                                        . ((matchLabels . ((kubernetes.io/metadata.name . ,(alist-get 'namespace (car shown))))))))]
                                    labels))
            `(((apiVersion . "v1") (kind . "ConfigMap")
               (metadata . (,@(cartone--meta (cartone--binding-name cpath cport) (cartone--namespace cpath) labels)
                            (annotations
                             . ((,cartone--tells-annotation . ,(let (print-length print-level) (prin1-to-string tells)))
                                ,@(and (cartone-raw-at graph ppath)
                                       `((,cartone--address-annotation . ,(format "%s:%s" host number))))))))
               (data . ,(cartone-told tells host number)))
              ,@(unless (cartone-raw-at graph ppath)
                  (list (cartone--allow
                         provider (format "%s.%s" (cartone--dotted cpath) cport)
                         `[((namespaceSelector
                             . ((matchLabels . ((kubernetes.io/metadata.name . ,(cartone--namespace cpath))))))
                            (podSelector . ((matchLabels . ,(cartone--selects cpath)))))]
                         labels))))))))

(defun cartone-elements (graph)
  "The elements of GRAPH, in the order they can be applied.
Each is (KIND KEY RESOURCES).
Boundaries, then raws, addresses, edges and workloads: an edge needs the
address of its provider, a workload the bindings of its ports.  The order does
not depend on the wiring, so a cycle in it is no cycle here."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries ,raws) graph))
    (append (seq-map #'cartone--boundary boundaries)
            (seq-keep #'cartone--raw raws)
            (seq-keep #'cartone--address nodes)
            (seq-map (lambda (edge) (cartone--edge graph edge)) edges)
            (seq-map #'cartone--workload nodes))))

;;;; The limits of Kubernetes

(defun cartone-limits (graph)
  "Where GRAPH passes the limits of Kubernetes.
They are problems in the words of the term."
  (pcase-let ((`(graph ,nodes ,_ ,boundaries ,raws) graph))
    (append
     (seq-keep (pcase-lambda (`(raw ,path . ,_))
                 (let ((label (cartone--dotted path)))
                   (when (> (length label) 63)
                     (cartone-problem 'too-long :at path :what "The label cartone.avit.io/raw" :value label :limit 63
                                      :why "It is the path of the raw, joined with dots: shorter names on the path make it shorter."))))
               raws)
     (seq-keep (pcase-lambda (`(boundary ,path . ,_))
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

(defun cartone-clashes (graph)
  "Where a resource of a raw of GRAPH has the name of another resource.
The names Cartone makes are all different; those that a raw says may not be."
  (let ((elements (cartone-elements graph)) seen)
    (pcase-dolist (`(,kind ,key ,resources) elements)
      (dolist (resource resources) (push (list (cartone-ref resource) kind key) seen)))
    (seq-keep (pcase-lambda (`(,ref . ,owners))
                (when-let* (((cdr owners)) (raw (assq 'raw owners)))
                  (cartone-problem 'same-name :at (cadr raw) :ref ref)))
              (seq-map (pcase-lambda (`(,ref . ,rows)) (cons ref (seq-map #'cdr rows)))
                       (seq-group-by #'car (reverse seen))))))

(cartone-deftext same-name "one name, two resources" (at ref)
  (format "The raw %s has a resource %s, and that is also the name of another resource of the system: the second applied would take the place of the first."
          (cartone-path-text at) ref)
  "Say another name in its metadata.")

(defun cartone-spolvero (graph)
  "The resources of GRAPH: those of each element, and no other.
If a name passes the limits of Kubernetes, or is of two resources, it signals
`cartone-wrong'."
  (cartone-ensure (cartone-limits graph))
  (cartone-ensure (cartone-clashes graph))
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

(defun cartone--annotation (resource name)
  "The annotation NAME of RESOURCE."
  (alist-get name (alist-get 'annotations (alist-get 'metadata resource))))

(defun cartone--path (dotted)
  "The path written DOTTED."
  (seq-map #'intern (split-string dotted "\\.")))

(defun cartone--of-kind (kind resources)
  "The RESOURCES of KIND."
  (seq-filter (lambda (r) (equal (alist-get 'kind r) kind)) resources))

(defun cartone--lift-edge (resource)
  "The edge whose labels RESOURCE has."
  (cl-flet ((end (path port)
              (list (cartone--path (cartone--label resource path)) (intern (cartone--label resource port)))))
    (list 'edge
          (end 'cartone.avit.io/provider 'cartone.avit.io/provider-port)
          (end 'cartone.avit.io/consumer 'cartone.avit.io/consumer-port)
          (intern (cartone--label resource 'cartone.avit.io/protocol)))))

(defun cartone--lift-ingress (ingress resources)
  "The edge to the world that INGRESS is of, among RESOURCES, with its exposure.
From where the world comes is in the NetworkPolicy that lets it in."
  (let* ((labels (lambda (r) (alist-get 'labels (alist-get 'metadata r))))
         (allowance (seq-find (lambda (r) (equal (funcall labels r) (funcall labels ingress)))
                              (cartone--of-kind "NetworkPolicy" resources)))
         (peer (aref (alist-get 'from (aref (alist-get 'ingress (alist-get 'spec allowance)) 0)) 0))
         (spec (alist-get 'spec ingress))
         (tls (alist-get 'tls spec)))
    (append
     (cartone--lift-edge ingress)
     `(((hosts . ,(seq-map (lambda (rule) (alist-get 'host rule)) (alist-get 'rules spec)))
        (namespace . ,(alist-get 'kubernetes.io/metadata.name
                                 (alist-get 'matchLabels (alist-get 'namespaceSelector peer))))
        (class . ,(alist-get 'ingressClassName spec))
        (tls . ,(and tls (alist-get 'secretName (aref tls 0))))
        (annotations . ,(alist-get 'annotations (alist-get 'metadata ingress))))))))

(defun cartone--lift-raws (given bindings)
  "The raws whose resources are GIVEN, and that are told by BINDINGS.
BINDINGS are the ConfigMaps of the wires from no unit."
  (seq-map
   (lambda (dotted)
     (list 'raw (cartone--path dotted)
           (seq-keep (lambda (resource)
                       (when (equal (cartone--label resource 'cartone.avit.io/raw) dotted)
                         (cartone--settle
                          nil
                          (cartone--with-metadata
                           resource
                           (lambda (meta)
                             (seq-map (lambda (field)
                                        (if (eq (car field) 'labels)
                                            (cons 'labels (assq-delete-all 'cartone.avit.io/raw (copy-alist (cdr field))))
                                          field))
                                      (if (assq 'namespace meta) meta (cons '(namespace) meta))))))))
                     given)
           (seq-uniq
            (seq-keep (lambda (binding)
                        (when (equal (cartone--label binding 'cartone.avit.io/provider) dotted)
                          (pcase-let ((`(,host ,number) (split-string (cartone--annotation binding cartone--address-annotation) ":")))
                            (list (intern (cartone--label binding 'cartone.avit.io/provider-port))
                                  (intern (cartone--label binding 'cartone.avit.io/protocol))
                                  (string-to-number number) host))))
                      bindings))))
   (seq-uniq (append (seq-map (lambda (r) (cartone--label r 'cartone.avit.io/raw)) given)
                     (seq-map (lambda (m) (cartone--label m 'cartone.avit.io/provider)) bindings)))))

(defun cartone-lift (resources)
  "The graph that RESOURCES are of: what is read back from the cluster.
It reads the fields that Kubernetes reads, and what they cannot say from the
labels and the annotations of Cartone: it is the graph as `cartone-seen' gives
it."
  (let* ((given (seq-filter (lambda (r) (cartone--label r 'cartone.avit.io/raw)) resources))
         (resources (seq-difference resources given #'eq))
         (services (cartone--of-kind "Service" resources))
         (maps (cartone--of-kind "ConfigMap" resources))
         (deployments (cartone--of-kind "Deployment" resources)))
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
                             (cl-list* (intern (cartone--label binding 'cartone.avit.io/consumer-port))
                                   (intern (cartone--label binding 'cartone.avit.io/protocol))
                                   (car (read-from-string (cartone--annotation binding cartone--tells-annotation))))))
                         (alist-get 'envFrom container))
                (cartone-lift-settings container pod beside))))
      deployments)
     (append (seq-map #'cartone--lift-edge maps)
             (seq-map (lambda (r) (cartone--lift-ingress r resources)) (cartone--of-kind "Ingress" resources)))
     (seq-map (lambda (ns)
                (let ((asked (assq-delete-all 'cartone.avit.io/box
                                              (copy-alist (alist-get 'labels (alist-get 'metadata ns))))))
                  `(boundary ,(cartone--path (cartone--label ns 'cartone.avit.io/box)) ,@(and asked (list asked)))))
              (cartone--of-kind "Namespace" resources))
     (cartone--lift-raws
      given
      (let ((units (seq-map (lambda (d) (cartone--label d 'cartone.avit.io/node)) deployments)))
        (seq-remove (lambda (m) (member (cartone--label m 'cartone.avit.io/provider) units)) maps))))))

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
pod and its namespace, on a port of the pod.  The pods are those of the units:
a raw may run others, and Cartone does not know them."
  (let* ((pods (seq-map (lambda (d)
                          (let ((meta (alist-get 'metadata d)))
                            (list (alist-get 'namespace meta)
                                  (alist-get 'labels (alist-get 'metadata (alist-get 'template (alist-get 'spec d))))
                                  (seq-map (lambda (p) (alist-get 'name p))
                                           (alist-get 'ports (aref (alist-get 'containers (alist-get 'spec (alist-get 'template (alist-get 'spec d)))) 0))))))
                        (seq-filter (lambda (d) (cartone--label d 'cartone.avit.io/node))
                                    (cartone--of-kind "Deployment" resources))))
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
  "Who is wired to whom in GRAPH, among the units: as `cartone-reach' says it."
  (seq-sort-by #'prin1-to-string #'string<
               (seq-uniq
                (seq-keep (pcase-lambda (`(edge (,ppath ,pport) (,cpath ,_) ,_))
                            (unless (or (equal cpath '(world)) (cartone-raw-at graph ppath))
                              (list (cartone--dotted cpath) (cartone--dotted ppath) (symbol-name pport))))
                          (nth 2 graph)))))

;;;; Other readings

(defun cartone-mermaid (graph)
  "GRAPH as a flowchart of Mermaid.
The boxes are nested, the raws have another shape, and the edges go from who
provides."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries ,raws) graph))
    (let ((id (lambda (path) (replace-regexp-in-string "[^a-z0-9]" "_" (cartone--dotted path)))))
      (cl-labels ((inside (path depth)
                    (let ((pad (make-string (* 2 depth) ?\s)))
                      (append
                       (list (format "%ssubgraph %s[\"%s\"]" pad (funcall id path) (car (last path))))
                       (seq-map (pcase-lambda (`(node ,npath ,image . ,_))
                                  (format "%s  %s[\"%s<br/><small>%s</small>\"]"
                                          pad (funcall id npath) (cartone--leaf npath) image))
                                (seq-filter (lambda (n) (equal (butlast (nth 1 n)) path)) nodes))
                       (seq-map (pcase-lambda (`(raw ,rpath . ,_))
                                  (format "%s  %s[(\"%s\")]" pad (funcall id rpath) (cartone--leaf rpath)))
                                (seq-filter (lambda (r) (equal (butlast (nth 1 r)) path)) raws))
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
  "Whether VALUE is a map: a list of (KEY . VALUE), the key a symbol or a string."
  (and (consp value) (consp (car value)) (or (symbolp (caar value)) (stringp (caar value)))))

(defconst cartone--yaml-words '("true" "false" "null" "yes" "no" "on" "off" "y" "n")
  "The words that YAML 1.1 reads as something else than a string, in any case.")

(defun cartone--scalar (value)
  "VALUE as a scalar of YAML.
A string stays a string; t is true, :false is false, nil the empty map.
What is not a scalar, a list in a list, is written as JSON, on one line."
  (cond ((null value) "{}")
        ((eq value t) "true")
        ((eq value :false) "false")
        ((numberp value) (number-to-string value))
        ((not (stringp value)) (cartone--json value))
        ((and (string-match-p "\\`[A-Za-z/][-A-Za-z0-9./_]*\\(:[-A-Za-z0-9./_]+\\)?\\'" value)
              (not (member (downcase value) cartone--yaml-words)))
         value)
        ;; YAML reads the strings of JSON, escapes and all.
        (t (json-encode-string value))))

(defun cartone--key (key)
  "KEY of a map, as YAML reads it: a string, whatever it looks like."
  (cartone--scalar (format "%s" key)))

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
                           (cons (format "%s%s:" pad (cartone--key key)) (cartone--yaml-lines item (+ indent 2))))
                          ((and (vectorp item) (> (length item) 0))
                           (if (seq-some #'cartone--alist-p item)
                               (cons (format "%s%s:" pad (cartone--key key)) (cartone--yaml-lines item indent))
                             (list (format "%s%s: [%s]" pad (cartone--key key) (mapconcat #'cartone--scalar item ", ")))))
                          ((vectorp item) (list (format "%s%s: []" pad (cartone--key key))))
                          (t (list (format "%s%s: %s" pad (cartone--key key) (cartone--scalar item))))))
                  value))))

(provide 'cartone-spolvero)
;;; cartone-spolvero.el ends here
