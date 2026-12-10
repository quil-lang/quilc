;;;; compile.lisp
;;;;
;;;; Author: Yarin Heffes

(defpackage #:cl-quil.foust/compile
  (:documentation
   "This package defines the functions that compile `Circuit`s to `Graph`s and `Graph`s to `Circuit`s,

including the compilation of `Frame`s into single-qubit Clifford `Gate`s and `TQE`s.")
  (:use
   #:coalton
   #:coalton-prelude)
  (:use
   #:cl-quil.foust/pauli
   #:cl-quil.foust/frame
   #:cl-quil.foust/assignments
   #:cl-quil.foust/node
   #:cl-quil.foust/gate
   #:cl-quil.foust/circuit
   #:cl-quil.foust/graph
   #:cl-quil.foust/cost
   #:cl-quil.foust/reduce
   #:cl-quil.foust/optimize)
  (:local-nicknames
   (#:iter #:coalton/iterator)
   (#:map #:coalton/ordmap)
   (#:tree #:coalton/ordtree))
  (:local-nicknames
   (#:fraction #:coalton/math/fraction))
  (:export
   #:circuit->graph
   #:graph->circuit))

(in-package #:cl-quil.foust/compile)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (declare add-node (Node * Graph -> Graph))
  (define (add-node n g)
    "Add any `Node` to the end of a `Graph`."
    (match n
      ((FrameNode f) (map-graph-frame (fn (f-prime) (<> f-prime f)) g))
      ((AssignmentsNode a) (map-graph-assignments (fn (a-prime) (<> a a-prime)) g))
      (_
       ;; If the new `Node` merges with a previously-terminating `Node`,
       ;; remove the old `Node`, and re-add the merged `Node`.
       (let ((terminal-tuples (get-terminal-tuples g)))
         (for ()
           (match (iter:next! terminal-tuples)
             ((Some #[n0-index n0])
              (match (merge-nodes n0 n)
                ((Some #[n0-prime a0])
                 (return (add-node n0-prime
                                   (map-graph-assignments (fn (a) (<> a0 a))
                                                          (remove-vertex g n0-index)))))
                ((None) (continue))))
             ((None) (break)))))
       ;;
       ;; Draw edges to new node from all nodes which do not commute
       ;; with it.
       ;;
       ;; TODO: Efficiently reduce the number of edges drawn. This is
       ;; a nontrivial problem. Consider the following graph.
       ;;
       ;; ->-1->-2->-3->-4
       ;;         \   \       <- 7
       ;;          5->-6
       ;;
       ;; It may be the case that 7 commutes with 3, 4 and 6, but not
       ;; with 1, 2, or 5. In this case, we need to draw an edge from
       ;; 5 to 7, but we don't want to draw it twice. The result that
       ;; we want is
       ;;
       ;; ->-1->-2->-3->-4
       ;;         \   \
       ;;          5->-6
       ;;           \
       ;;            7
       ;;
       ;; Currently, the algorithm *will* draw the edge from 1 and 2 to 7.
       ;;
       (let ((node-index (get-graph-fresh-node-index g)))
         (iter:fold! (fn (g-prime #[n0-index #[n0 _]])
                       (if (commute? n n0) g-prime (add-edge g-prime n0-index node-index)))
                     (add-vertex g n)
                     (map:entries (get-graph-node-map g)))))))

  (declare circuit->graph (Circuit -> Graph))
  (define (circuit->graph c)
    "Compile a `Circuit` to a `Graph`."
    (fold (fn (g n)
            (match n
              ((FrameNode f) (map-graph-frame (fn (f-prime) (<> f f-prime)) g))
              ((MeasurementNode (Measurement p v))
               (add-node (frame-node->
                          (get-graph-frame g)
                          (MeasurementNode (Measurement p (get-assignments-next-fresh-index (get-graph-assignments g)))))
                         (map-graph-assignments (fn (a) (assign-fresh a v)) g)))
              (_ (add-node (frame-node-> (get-graph-frame g) n) g))))
          (map-graph-assignments (fn (a) (<> (get-circuit-assignments c) a)) (default))
          (map gate->node (get-circuit-gates c)))))

(coalton-toplevel

  ;; The following protocol is used to reconstruct a `Graph` as a
  ;; `Circuit`, except the terminal `Frame` in the case where the quantum
  ;; state is to be preserved, or the terminal `Measurement`s in the
  ;; case where the quantum state is to be released.

  (declare keep-if-not-preserve? (Graph * #[UFix Node] -> Boolean))
  (define (keep-if-not-preserve? g #[node-index n])
    "Should `n` be processed in the case where `preserve-state? = False`?"
    (not (and (measurement-node? n) (is-terminal-at? g node-index))))

  (declare continue-search? (Boolean * Graph -> Boolean))
  (define (continue-search? preserve-state? g)
    "Should we continue compiling non-Clifford `Node`s?"
    (not (if preserve-state? (graph-empty? g) (graph-empty-except-terminal-measurements? g))))

  (declare process-zero-cost ((Gate -> #[(List Gate) Frame])
                              * #[Circuit Graph]
                              * #[UFix Node]
                              -> #[Circuit Graph]))
  (define (process-zero-cost corrections #[c g] #[node-index n])
    "Remove a free `Node` from the `Graph` and add it as a `Gate` to the `Circuit`."
    (let ((correct-and-add-gate
            (fn (gate)
              (bimap (fn (gates) (fold add-gate c gates))
                     (fn (f) (push-frame (remove-vertex g node-index) f))
                     (corrections gate)))))
      (match n
        ((MeasurementNode (Measurement p v))
         (if (== Minus (get-pauli-sign p))
             (process-zero-cost corrections
                                #[c (map-graph-assignments
                                     (fn (a) (add-instruction a #[v (classical-bit-flip (ClassicalVariable v))]))
                                     g)]
                                #[node-index (MeasurementNode (Measurement (pauli-* p (make-pauli-i Minus)) v))])
             (correct-and-add-gate (node->gate n))))
        (_ (correct-and-add-gate (node->gate n))))))

  (declare fold-zero-cost (Boolean
                           * (Gate -> #[(List Gate) Frame])
                           * #[Circuit Graph] -> #[Circuit Graph]))
  (define (fold-zero-cost preserve-state? corrections #[c g])
    "Transfer all free entry `Node`s from the `Graph` to the `Circuit`."
    (let ((zero-cost-tuples (iter:filter! (fn (#[_ n]) (== 0 (node-cost n))) (get-entry-tuples g))))
      (iter:fold! (fn (tuple-cg entry) (process-zero-cost corrections tuple-cg entry))
                  #[c g]
                  (if preserve-state?
                      zero-cost-tuples
                      (iter:filter! (fn (entry) (keep-if-not-preserve? g entry)) zero-cost-tuples)))))

  (declare process-min-cost (Boolean
                             * (Gate -> #[(List Gate) Frame])
                             * (Gate -> IFix)
                             * (UFix * UFix -> Boolean)
                             * #[Circuit Graph]
                             * #[UFix Node]
                             -> #[Circuit Graph]))
  (define (process-min-cost preserve-state? corrections clifford-costs then-swap?? #[c gr] #[node-index n])
    "Process the cheapest entry `Node` by adding a `TQE` to the `Circuit` and pushing it through the `Graph`."
    (if (== 0 (node-cost n))
        (process-zero-cost corrections #[c gr] #[node-index n])
        (match (iter:minimize-by! (fn (g)
                                    (+ (clifford-costs g) (gate-cost preserve-state? gr g)))
                                  (reduce-node then-swap?? n))
          ((Some g) #[(add-gate c g) (push-frame gr (gate->frame (dagger-tqe g)))])
          ((None) (error "Unable to reduce `Node`!")))))

  (declare reduce-min-cost (Boolean
                            * (Gate -> #[(List Gate) Frame])
                            * (Gate -> IFix)
                            * (UFix * UFix -> Boolean)
                            * #[Circuit Graph] -> #[Circuit Graph]))
  (define (reduce-min-cost preserve-state? corrections clifford-costs then-swap?? #[c g])
    "Reduce the cost of the cheapest entry `Node` of the `Graph` by adding a `TQE` to the `Circuit`."
    (let ((entry-tuples (get-entry-tuples g)))
      (unwrap-or-else (fn (entry)
                        (process-min-cost preserve-state? corrections clifford-costs then-swap?? #[c g] entry))
                      (fn () #[c g])
                      (iter:minimize-by! (fn (#[_ n]) (node-cost n))
                                         (if preserve-state?
                                             entry-tuples
                                             (iter:filter! (fn (entry) (keep-if-not-preserve? g entry))
                                                           entry-tuples))))))

  (declare search-non-clifford (Boolean
                                * (Gate -> #[(List Gate) Frame])
                                * (Gate -> IFix)
                                * (UFix * UFix -> Boolean)
                                * #[Circuit Graph]
                                -> #[Circuit Graph]))
  (define (search-non-clifford preserve-state? corrections clifford-costs then-swap?? #[c g])
    "Transpile all `Node`s from the `Graph` to the `Circuit`, ignoring terminal `Measurement`s if `hold? = False`."
    (if (not (continue-search? preserve-state? g))
        #[c g]
        (search-non-clifford preserve-state? corrections clifford-costs then-swap??
                             (reduce-min-cost preserve-state? corrections clifford-costs then-swap??
                                              (fold-zero-cost preserve-state? corrections #[c g]))))))

(coalton-toplevel

  ;; The following protocol is used to generate a sequences of `TQE`s
  ;; single-qubit Clifford `Gate`s that is equivalent to a particular
  ;; `Frame`. Within the Foust pipeline, it is used exclusively to
  ;; reconstruct the terminal `Frame` when the quantum state is to be
  ;; preserved.

  (declare process-zero-cost-row (#[Circuit Frame] * #[UFix #[Pauli Pauli]] -> #[Circuit Frame]))
  (define (process-zero-cost-row #[c f] row)
    "Remove a free row from the `Frame` and add it as a `Gate` to the `Circuit`."
    #[(add-gate c (row->gate False row))
      (<> f (gate->frame (row->gate True row)))])

  (declare fold-zero-cost-rows ((map:OrdMap UFix UFix) * #[Circuit Frame] -> #[Circuit Frame]))
  (define (fold-zero-cost-rows row-costs #[c f])
    "Compile all free rows into single-qubit Clifford `Gate`s."
    (iter:fold! process-zero-cost-row
                #[c f]
                (iter:filter! (fn (#[row _])
                                (== 0 (unwrap (map:lookup row-costs row))))
                              (map:entries (get-frame-row-map f)))))

  (declare process-min-cost-row ((Gate -> IFix)
                                 * (UFix * UFix -> Boolean)
                                 * #[Circuit Frame]
                                 * #[UFix #[Pauli Pauli]]
                                 -> #[Circuit Frame]))
  (define (process-min-cost-row  clifford-costs then-swap?? #[c f] row)
    "Process the cheapest row with a `TQE`."
    (match (iter:minimize-by! (fn (g) (+ (clifford-costs g) (delta-frame-cost g f)))
                              (reduce-row then-swap?? row))
      ((Some g) #[(add-gate c g) (<> f (gate->frame (dagger-tqe g)))])
      ((None) (error "Unable to reduce row!"))))

  (declare reduce-min-cost-row ((Gate -> IFix)
                                * (UFix * UFix -> Boolean)
                                * (map:OrdMap UFix UFix)
                                * #[Circuit Frame]
                                -> #[Circuit Frame]))
  (define (reduce-min-cost-row clifford-costs then-swap?? row-costs #[c f])
    "Reduce the cost of the cheapest row."
    (match (iter:minimize-by! (fn (#[row _]) (unwrap (map:lookup row-costs row)))
                              (map:entries (get-frame-row-map f)))
      ((Some row)
       (if (== 0 (unwrap (map:lookup row-costs (fst row))))
           (process-zero-cost-row #[c f] row)
           (process-min-cost-row clifford-costs then-swap?? #[c f] row)))
      ((None) #[c f])))

  (declare synthesize-frame ((Gate -> IFix)
                             * (UFix * UFix -> Boolean)
                             * #[Circuit Frame]
                             -> #[Circuit Frame]))
  (define (synthesize-frame clifford-costs then-swap?? #[c f])
    "Convert a `Frame` to a series of `TQE`s and single-qubit Clifford `Gate`s."
    (if (== f (default))
        #[c f]
        (let ((row-costs (get-row-costs f)))
          (synthesize-frame clifford-costs then-swap??
                            (reduce-min-cost-row clifford-costs then-swap?? row-costs
                                                 (fold-zero-cost-rows row-costs #[c f])))))))

(coalton-toplevel

  (declare add-measurement-with-corrections ((Gate -> #[(List Gate) Frame])
                                             * Circuit
                                             * Gate
                                             -> Circuit))
  (define (add-measurement-with-corrections corrections c m)
    "Assuming `measurement-m` is a single-qubit `Measurement`, after which the qubit will not be operated on,

correct and add the `Measurement` to the `Circuit`."
    (fold add-gate c (fst (corrections m))))

  (declare synthesize-measurements ((Gate -> #[(List Gate) Frame])
                                    * (Gate -> IFix)
                                    * (UFix * UFix -> Boolean)
                                    * #[Circuit Graph]
                                    -> Circuit))
  (define (synthesize-measurements corrections clifford-costs then-swap?? #[c g])
    "Synthesize terminal `Measurement`s as single-qubit `Measurement`s, and a correcting `Assignments`."
    (let ((terminal-measurements (map (fn (#[node-index n])
                                        (if (is-terminal-at? g node-index)
                                            (match n
                                              ((MeasurementNode m) m)
                                              (_ (error "Expected only `MeasurementNodes`.")))
                                            (error "Expected only terminal `Nodes`.")))
                                      (iter:collect! (map:entries (map fst (get-graph-node-map g))))))
          (tuple-cf (search-measurements True
                                         clifford-costs
                                         then-swap??
                                         (get-circuit-next-fresh-index c)
                                         terminal-measurements))
          (assignments-mu-prime (map-measurements terminal-measurements (fst tuple-cf) (snd tuple-cf))))
      (fold (fn (c-prime m) (add-measurement-with-corrections corrections c-prime m))
            (map-circuit-assignments (fn (a) (assignments-compose assignments-mu-prime a)) c)
            (get-circuit-gates (fst tuple-cf))))))

(coalton-toplevel

  (declare graph->circuit (Boolean
                           * (Gate -> #[(List Gate) Frame])
                           * (Gate -> IFix)
                           * (UFix * UFix -> Boolean)
                           * Graph
                           -> Circuit))
  (define (graph->circuit preserve-state? corrections clifford-costs then-swap?? g)
    "Make a `Circuit` from a `Graph`."
    (match (search-non-clifford preserve-state? corrections clifford-costs then-swap?? #[(default) g])
      (#[c-prime g-prime]
       (let ((tuple-cg #[(map-circuit-assignments
                          (fn (a) (assignments-compose (get-graph-assignments g-prime) a))
                          c-prime)
                         g-prime]))
         (if preserve-state?
             (map-circuit-assignments
              simplify-assignments
              (fst (synthesize-frame clifford-costs then-swap?? (map-snd get-graph-frame tuple-cg))))
             (map-circuit-assignments
              simplify-assignments
              (synthesize-measurements corrections clifford-costs then-swap?? tuple-cg))))))))
