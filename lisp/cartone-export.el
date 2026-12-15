;;; cartone-export.el --- The resources for who applies them without a plan  -*- lexical-binding: t; -*-

;;; Commentary:
;; A GitOps controller, as Argo CD, is given resources and not a plan.  Two things a plan says
;; it has to find in the resources themselves:
;;
;;   the order       a wave for each layer.  The wires to the world come last, after the
;;                   workloads: a controller waits for an Ingress to be well, and it may not be
;;                   before there is someone to answer.
;;   the restarts    a pod reads its bindings and its account once.  The template of its
;;                   workload carries a fingerprint of them, and changes when they do.
;;
;; What is taken away, the controller finds by itself.

;;; Code:

(require 'seq)
(require 'cartone-spolvero)

(defconst cartone-wave-annotation 'argocd.argoproj.io/sync-wave
  "The annotation that says the wave of a resource.")

(defun cartone--wave (element)
  "The wave of ELEMENT, a number."
  (pcase element
    (`(edge ((world) ,_) . ,_) 5)
    (`(,kind . ,_) (seq-position '(boundary raw address edge workload) kind))))

(defun cartone--annotated (resource annotation text)
  "RESOURCE with ANNOTATION, if it does not say it by itself, as TEXT."
  (cartone--with-metadata
   resource
   (lambda (meta)
     (let ((annotations (alist-get 'annotations meta)))
       (if (assq annotation annotations) meta
         (append (seq-remove (lambda (field) (eq (car field) 'annotations)) meta)
                 `((annotations . (,@annotations (,annotation . ,text))))))))))

(defun cartone--fingerprint (elements workload)
  "What the pods of WORKLOAD, among ELEMENTS, read when they start, in short."
  (pcase-let ((`(workload ,path ,resources) workload))
    (secure-hash
     'sha256
     (let (print-length print-level)
       (prin1-to-string
        (list (seq-remove (lambda (r) (member (alist-get 'kind r) cartone-pod-kinds)) resources)
              (seq-sort-by #'prin1-to-string #'string<
                           (seq-filter (lambda (e) (and (eq (car e) 'edge) (equal (car (cadr e)) path)))
                                       elements))))))))

(defun cartone--with-fingerprint (resource fingerprint)
  "RESOURCE, if it runs pods, with FINGERPRINT in their template."
  (if (not (member (alist-get 'kind resource) cartone-pod-kinds)) resource
    (cl-labels ((within (path value)
                  (if (null path) (cartone--annotated value 'cartone.avit.io/reads fingerprint)
                    (seq-map (lambda (field)
                               (if (eq (car field) (car path)) (cons (car field) (within (cdr path) (cdr field))) field))
                             value))))
      (within '(spec template) resource))))

(defun cartone-export (graph)
  "The resources of GRAPH, for a controller that applies them by itself."
  (cartone-spolvero graph)              ; for what it signals
  (let ((elements (cartone-elements graph)))
    (seq-mapcat
     (lambda (element)
       (let ((wave (number-to-string (cartone--wave element)))
             (fingerprint (and (eq (car element) 'workload) (cartone--fingerprint elements element))))
         (seq-map (lambda (resource)
                    (cartone--annotated (if fingerprint (cartone--with-fingerprint resource fingerprint) resource)
                                        cartone-wave-annotation wave))
                  (caddr element))))
     elements)))

(provide 'cartone-export)
;;; cartone-export.el ends here
