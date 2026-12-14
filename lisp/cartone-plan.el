;;; cartone-plan.el --- The plan from one graph to another  -*- lexical-binding: t; -*-

;;; Commentary:
;; Two graphs are compared element by element, by kind and path, and an edge by the port it
;; feeds.  The plan applies what is new or changed in the order of the layers, waits for the
;; workloads, restarts the workloads that did not change but whose bindings did (a pod reads its
;; environment once: this is what no manifest can say), waits for them, and deletes what is gone,
;; in the opposite order, with what a changed element no longer makes.
;;
;; A plan is a value.  `cartone-perform' is a cluster that does what it is told, for the laws.

;;; Code:

(require 'seq)
(require 'cartone-spolvero)


(defun cartone-plan (old new)
  "The steps that bring the resources of the graph OLD to those of NEW.
Each is (apply REFS RESOURCES), (restart REFS), (wait REFS) or (delete REFS).
What is new or changed is applied in the order of the elements, and its
workloads are waited for.  Then a workload whose binding changed, and itself
did not, is restarted, since a pod reads its environment once, and waited for.
Last, what is gone is deleted, in the opposite order."
  (let* ((before (cartone-elements old))
         (after (cartone-elements new))
         (key (lambda (e) (list (car e) (cadr e))))
         (find (lambda (e elements) (seq-find (lambda (x) (equal (funcall key x) (funcall key e))) elements)))
         (changed (seq-remove (lambda (e) (equal (funcall find e before) e)) after))
         (gone (seq-remove (lambda (e) (funcall find e after)) before))
         ;; An element that changed may have moved: what it made before, and no longer
         ;; makes, is gone too (an edge rewired to a provider in another namespace).
         (left (seq-mapcat (lambda (e)
                             (let ((now (seq-map #'cartone-ref (caddr (funcall find e after)))))
                               (seq-remove (lambda (r) (member (cartone-ref r) now)) (caddr e))))
                           (seq-filter (lambda (e) (memq (funcall find e after) changed)) before)))
         (deployments (lambda (elements)
                        (seq-map #'cartone-ref (seq-mapcat #'caddr (seq-filter (lambda (e) (eq (car e) 'workload)) elements)))))
         (restarted (seq-filter
                     (lambda (e)
                       (and (eq (car e) 'workload)
                            (not (memq e changed))
                            (seq-some (lambda (c) (and (eq (car c) 'edge) (equal (car (cadr c)) (cadr e))))
                                      changed)))
                     after))
         (resources (seq-mapcat #'caddr changed))
         (removed (append (reverse left) (reverse (seq-mapcat #'caddr gone)))))
    (seq-keep (pcase-lambda (`(,what . ,refs)) (and (car refs) (cons what refs)))
              (list (list 'apply (seq-map #'cartone-ref resources) resources)
                    (list 'wait (funcall deployments (seq-filter (lambda (e) (eq (car e) 'workload)) changed)))
                    (list 'restart (funcall deployments restarted))
                    (list 'wait (funcall deployments restarted))
                    (list 'delete (seq-map #'cartone-ref removed))))))

(defun cartone-perform (plan resources)
  "RESOURCES after PLAN, as a cluster that does what it is told."
  (let ((store (seq-map (lambda (r) (cons (cartone-ref r) r)) resources)))
    (pcase-dolist (`(,what ,refs . ,rest) plan)
      (pcase what
        ('apply (seq-mapn (lambda (ref r) (setf (alist-get ref store nil nil #'equal) r))
                          refs (car rest)))
        ('delete (setq store (seq-remove (lambda (entry) (member (car entry) refs)) store)))))
    (seq-map #'cdr store)))


(provide 'cartone-plan)
;;; cartone-plan.el ends here
