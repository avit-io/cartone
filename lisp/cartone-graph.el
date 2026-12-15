;;; cartone-graph.el --- The first reading of a term: its graph, flat  -*- lexical-binding: t; -*-

;;; Commentary:
;; The graph of a system is its nodes, the units with their paths; its edges, from the port
;; of a node that provides to the port of a node that requires; its boundaries, the boxes; and
;; its raws, which are not run here: an edge may start from one, as from a node.
;; What the system provides goes to the world, the path (world).
;;
;; It is a fold.  Each term says, besides its nodes and edges, how it meets who holds it: :outs,
;; where each port it provides comes from, (at PATH PORT) a node or (from PORT) a port it
;; requires, passed on; and :ins, who inside consumes each port it requires.  A box joins its
;; wires by following :outs to a node: that is the composition of the wires across boundaries.
;;
;; Only a well wired system has a graph: `cartone-graph' signals `cartone-wrong' with the
;; problems otherwise, and with an `open' problem if the system still requires something.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'cartone)
(require 'cartone-check)
(require 'cartone-setting)
(require 'cartone-world)

(defun cartone--unit-reading (path term)
  "The reading of the unit TERM at PATH."
  (pcase-let ((`(unit ,name ,image ,replicas ,provides ,requires ,settings) term))
    (list :nodes (list (list 'node path image replicas provides requires
                             (cartone-canonical-settings settings name)))
          :edges nil
          :boundaries nil
          :outs (seq-map (lambda (provide) (list (car provide) 'at path (car provide))) provides)
          :ins (seq-map (pcase-lambda (`(,port ,protocol . ,_)) (list port (list path port protocol)))
                        requires))))

(defun cartone--raw-reading (path term)
  "The reading of the raw TERM at PATH.
The units it names are said by their paths."
  (pcase-let ((`(raw ,_ ,resources ,provides) term))
    (list :raws (list (list 'raw path
                            (cartone-map-names (lambda (part) (append (butlast path) (list part))) resources)
                            provides))
          :outs (seq-map (lambda (provide) (list (car provide) 'at path (car provide))) provides))))

(defun cartone--box-reading (path term readings)
  "The reading of the box TERM at PATH, from the READINGS of its parts."
  (pcase-let ((`(box ,_ ,_ ,_ ,_ ,wires) term))
    (cl-labels ((part (name key) (plist-get (alist-get name readings) key))
                (source (from)
                  (pcase from
                    (`(self ,port) (list 'from port))
                    (`(,name ,port)
                     (pcase (alist-get port (part name :outs))
                       (`(from ,inner)
                        (source (car (seq-find (lambda (wire) (equal (cadr wire) (list name inner)))
                                               wires))))
                       (at at))))))
      (let (edges ins outs)
        (pcase-dolist (`(,from ,to) wires)
          (let ((source (source from)))
            (pcase to
              (`(self ,port) (push (cons port source) outs))
              (`(,name ,port)
               (let ((consumers (alist-get port (part name :ins))))
                 (pcase source
                   (`(at ,ppath ,pport)
                    (pcase-dolist (`(,cpath ,cport ,protocol) consumers)
                      (push (list 'edge (list ppath pport) (list cpath cport) protocol) edges)))
                   (`(from ,outer)
                    (setf (alist-get outer ins) (append (alist-get outer ins) consumers)))))))))
        (list :nodes (seq-mapcat (lambda (r) (plist-get (cdr r) :nodes)) readings)
              :edges (append (seq-mapcat (lambda (r) (plist-get (cdr r) :edges)) readings)
                             (nreverse edges))
              :boundaries (cons (list 'boundary path)
                                (seq-mapcat (lambda (r) (plist-get (cdr r) :boundaries)) readings))
              :raws (seq-mapcat (lambda (r) (plist-get (cdr r) :raws)) readings)
              :outs (nreverse outs)
              :ins ins)))))

(defun cartone--reading (term)
  "The reading of TERM for its graph."
  (cartone-fold #'cartone--unit-reading #'cartone--box-reading #'cartone--raw-reading term))

(defun cartone-open (term)
  "The problem of TERM if, well wired, it still requires something.
It says who inside needs it."
  (let ((requires (cdr (cartone-interface term))))
    (when requires
      (let ((ins (plist-get (cartone--reading term) :ins)))
        (list (cartone-problem 'open :at (list (cartone-name term))
                               :requires (seq-map (pcase-lambda (`(,port ,protocol))
                                                    (list port protocol
                                                          (seq-map (pcase-lambda (`(,p ,q ,_)) (list p q))
                                                                   (alist-get port ins))))
                                                  requires)))))))

(defun cartone-graph (term &optional wall boxes)
  "The graph of the system TERM on WALL: (graph NODES EDGES BOUNDARIES RAWS).
BOXES is what the cluster asks of every box, a plist of `cartone-box-words':
a boundary then is (boundary PATH LABELS).
A node is (node PATH IMAGE REPLICAS PROVIDES REQUIRES SETTINGS), an edge
\(edge (PATH PORT) (PATH PORT) PROTOCOL) from who provides to who consumes, a
boundary (boundary PATH), a raw
(raw PATH RESOURCES PROVIDES).  What TERM provides is consumed by the world, the
path (world), and its edge has one more, the exposure: how WALL shows it, or
`cartone-plain-wall'.  A box at the top is needed: it is the namespace of its
units."
  (cartone-ensure (cartone-check term))
  (cartone-ensure (and (not (eq (car term) 'box))
                       (list (cartone-problem 'not-a-box :at (list (cartone-name term))))))
  (cartone-ensure (cartone-open term))
  (cartone-ensure (cartone--words-problems '(wall) "the boxes" boxes cartone-box-words))
  (let* ((reading (cartone--reading term)) (raws (plist-get reading :raws))
         (exposures (cartone-exposures term (or wall cartone-plain-wall))))
    (cartone-ensure
     (seq-keep (pcase-lambda (`(,port at ,path ,_))
                 (when (assoc path (seq-map #'cdr raws))
                   (cartone-problem 'raw-to-world :at path :port port)))
               (plist-get reading :outs)))
    (list 'graph
          (plist-get reading :nodes)
          (append (plist-get reading :edges)
                  (seq-map (pcase-lambda (`(,port at ,ppath ,pport))
                             (list 'edge (list ppath pport) (list '(world) port)
                                   (cadr (assq port (car (cartone-interface term))))
                                   (alist-get port exposures)))
                           (plist-get reading :outs)))
          (let ((labels (seq-map (pcase-lambda (`(,key ,text)) (cons key text)) (plist-get boxes :labels))))
            (seq-map (lambda (boundary) (append boundary (and labels (list labels))))
                     (plist-get reading :boundaries)))
          raws)))

(defconst cartone-nothing '(graph nil nil nil nil)
  "The graph of an empty cluster.")

(defun cartone-graph-canonical (graph)
  "GRAPH with what it has in one order: to compare two."
  (pcase-let ((`(graph ,nodes ,edges ,boundaries ,raws) graph))
    (let ((sorted (lambda (list) (seq-sort-by #'prin1-to-string #'string< list))))
      (list 'graph (funcall sorted nodes) (funcall sorted edges) (funcall sorted boundaries)
            (funcall sorted raws)))))

(defun cartone-node (graph path)
  "The node of GRAPH at PATH."
  (seq-find (lambda (n) (equal (nth 1 n) path)) (nth 1 graph)))

(defun cartone-raw-at (graph path)
  "The raw of GRAPH at PATH."
  (seq-find (lambda (r) (equal (nth 1 r) path)) (nth 4 graph)))

(cartone-deftext raw-to-world "a raw shown to the world" (at port)
  (format "The port %s of the system comes straight from %s, which is a raw: there are no pods here to send the world to."
          port (cartone-path-text at))
  "Put a unit between the two, or let the raw show itself, with resources of its own.")

(cartone-deftext open "a system that still requires" (at requires)
  (format "%s is lowered as a system, and it requires %s. Outside a system there is no one to feed it."
          (cartone-path-text at)
          (cartone--list (seq-map (pcase-lambda (`(,port ,protocol ,_)) (format "%s (%s)" port protocol))
                                  requires)))
  "Inside, it is needed by:"
  (cons 'code (seq-mapcat (pcase-lambda (`(,port ,_ ,consumers))
                            (seq-map (pcase-lambda (`(,path ,p))
                                       (format "%-12s %s, port %s" port (cartone-path-text path) p))
                                     consumers))
                          requires))
  "Put the system in a box with a part that provides it, and a wire between them.")

(cartone-deftext not-a-box "a part alone" (at)
  (format "%s is not a box, and a system is one: the box at the top is the namespace of what is inside."
          (cartone-path-text at))
  (format "Put it in a box: (cartone-box* 'NAME :parts (list ...) :wires ...)."))

(provide 'cartone-graph)
;;; cartone-graph.el ends here
