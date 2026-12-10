;;;; optimize.lisp
;;;;
;;;; Author: Yarin Heffes

(defpackage #:cl-quil.foust/optimize
  (:documentation
   "This package defines functions for compiling commuting multi-qubit measurements into single-qubit measurements,

and (TODO:) for preparation-based optimizations applied before compiling a Graph to a Circuit.")
  (:use
   #:coalton
   #:coalton-prelude)
  (:use
   #:cl-quil.foust/pauli
   #:cl-quil.foust/frame
   #:cl-quil.foust/assignments
   #:cl-quil.foust/gate
   #:cl-quil.foust/node
   #:cl-quil.foust/circuit
   #:cl-quil.foust/graph
   #:cl-quil.foust/cost
   #:cl-quil.foust/reduce)
  (:local-nicknames
   (#:iter #:coalton/iterator)
   (#:list #:coalton/list))
  (:export
   #:search-measurements
   #:map-measurements
   #:optimize-graph))

(in-package #:cl-quil.foust/optimize)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (declare pauli-agreement-at ((iter:IntoIterator :a Pauli) => UFix * :a -> (Optional PauliOperator)))
  (define (pauli-agreement-at qubit ps)
    "Check if all `Pauli`s in a collection commute at a particular index, and return the nontrivial `PauliOperator` if so."
    ;; Take all of the pauli operators at some index.
    (let ((operators (map (fn (p) (get-pauli-operator-at qubit p)) (iter:into-iter ps))))
      ;; find the first non-identity operator.
      (match (iter:next! (iter:filter! (fn (operator) (/= I operator)) operators))
        ;; if all remaining operators commute with the found operator
        ;; then each is either identity or the same as that operator
        ;; so that operator can be returned as the agreement of the
        ;; `Pauli`s at the specified index. Otherwise, they do not
        ;; agree.
        ((Some p) (if (iter:every! (fn (operator) (commute? p operator)) operators) (Some p) None))
        ;; Otherwise, all `Pauli`s are identity on this qubit, so no
        ;; non-trivial operator is agreed on.
        ((None) None))))

  (declare mask-support ((List UFix) * Pauli -> (List UFix)))
  (define (mask-support support p)
    "Return the support of `p` which is also included in `support`."
    (list:intersection support (get-pauli-support p))))

(coalton-toplevel

  (declare process-zero-cost-measurements (#[(List Pauli) (List UFix) Frame Circuit] ->
                                           #[(List Pauli) (List UFix) Frame Circuit]))
  (define (process-zero-cost-measurements tuple4-sqfc)
    "Take all free `Measurement`s to `Meas`s in the `Circuit`."
    (fold (fn (#[ps support f c] p)
            (match (mask-support support p)
              ((Cons qubit (Nil))
               #[(list:remove p ps) (list:remove qubit support) f
                 (map-circuit-assignments
                  assignments-increment
                  (add-gate c (Meas Plus (get-pauli-operator-at qubit p) qubit (get-circuit-next-fresh-index c))))])
              ((Cons _ _) #[ps support f c])
              ((Nil) #[(list:remove p ps) support f c])))
          tuple4-sqfc
          (.first tuple4-sqfc)))

  (declare process-min-cost-measurement ((Gate -> IFix)
                                         * (UFix * UFix -> Boolean)
                                         * #[(List Pauli) (List UFix) Frame Circuit]
                                         -> #[(List Pauli) (List UFix) Frame Circuit]))
  (define (process-min-cost-measurement clifford-costs then-swap?? #[ps support f c])
    "Find the cheapest `Measurement` and reduce it's cost."
    (match (iter:minimize-by! (fn (p) (length (mask-support support p))) (iter:into-iter ps))
      ((Some p)
       (if (== 0 (singlet-cost (subpauli support p)))
           (process-zero-cost-measurements #[ps support f c])
           (match (iter:minimize-by! (fn (g)
                                       (+ (clifford-costs g)
                                          (sum (map (fn (p-prime) (delta-singlet-cost g p-prime)) ps))))
                                     (reduce-singlet-node then-swap?? p))
             ((Some g)
              (let ((f-prime (gate->frame (dagger-tqe g))))
                #[(map (fn (p-prime) (frame-> f-prime p-prime)) ps) support (<> f-prime f) (add-gate c g)]))
             ((None) (error "Unable to reduce Pauli.")))))
      ((None) #[ps support f c])))

  (declare fold-measurements ((Gate -> IFix)
                              * (UFix * UFix -> Boolean)
                              * #[(List Pauli) (List UFix) Frame Circuit]
                              -> #[(List Pauli) (List UFix) Frame Circuit]))
  (define (fold-measurements clifford-costs then-swap?? tuple4-sqfc)
    "Process all free `Measurement`s and then one cheap `Measurement`, and repeat until all `Measurement`s

are processed into the `Circuit`."
    (if (list:null? (.first tuple4-sqfc))
        tuple4-sqfc
        (fold-measurements clifford-costs
                           then-swap??
                           (process-min-cost-measurement clifford-costs
                                                         then-swap??
                                                         (process-zero-cost-measurements tuple4-sqfc)))))

  (declare fold-general (#[(List Pauli) (List UFix) Frame Circuit] ->
                         #[(List Pauli) (List UFix) Frame Circuit]))
  (define (fold-general tuple4-sqfc)
    "Implement all `PauliOperator`s which are agreed upon as single-qubit `Measurement`s."
    (fold (fn (#[ps support f c] qubit)
            (match (pauli-agreement-at qubit ps)
              ((Some p)
               #[ps (list:remove qubit support) f
                 (map-circuit-assignments
                  assignments-increment
                  (add-gate c (Meas Plus p qubit (get-circuit-next-fresh-index c))))])
              ((None) #[ps support f c])))
          tuple4-sqfc
          (.second tuple4-sqfc)))

  (declare search-measurements (Boolean * (Gate -> IFix) * (UFix * UFix -> Boolean)
                                        * UFix * (List Measurement) -> #[Circuit Frame]))
  (define (search-measurements general? clifford-costs then-swap?? fresh-index measurements)
    "Collect a `List` of `Measurement`s as single-qubit `Measurement`s and `TQE`s in a `Circuit` and a `Frame` which

encodes the `Assignments`."
    (let ((ps (remove-duplicates (map singlet->pauli measurements)))
          (initial #[ps
                     (remove-duplicates (concatmap get-pauli-support ps))
                     (default)
                     (set-circuit-assignments (default) (null-assignments fresh-index))]))
      (match (fold-measurements clifford-costs
                                then-swap??
                                (if general? (fold-general initial) initial))
        (#[_ _ f c]
         #[c (frame-inverse f)])))))

(coalton-toplevel

  (declare get-measurement-pairs-from-measurements ((List Measurement) -> (List #[Pauli UFix])))
  (define (get-measurement-pairs-from-measurements measurements)
    "Get the `Measurement`s in a `List` as an `Iterator` of `Pauli`s and classical variable indices."
    (map (fn ((Measurement p v)) #[p v]) measurements))

  (declare get-measurement-pairs-from-circuit (Circuit -> (List #[Pauli UFix])))
  (define (get-measurement-pairs-from-circuit (Circuit gs _))
    "Get the `Meas` `Gate`s in a `Circuit` as an `Iterator` of `Pauli`s and classical variable indices."
    (map (fn (n)
           (match n
             ((MeasurementNode (Measurement p v)) #[p v])
             (_ (error "A `Node` that is not a `MeasurementNode` was missed by the filter."))))
         (filter measurement-node? (map gate->node gs))))

  (declare map-single-measurement (#[Pauli UFix] * (List #[Pauli UFix]) * Frame ->
                                   #[UFix ClassicalExpression]))
  (define (map-single-measurement #[measurement-pauli v] measurement-pairs f)
    "Recover a `Measurement` via a classical instruction, given a `Frame` from the `measurement-search` function."
    (match (fold (fn (expression-assignment measurement-pair)
                   (match (get-pauli-support (fst measurement-pair))
                     ((Cons qubit (Nil))
                      (if (== (get-pauli-operator-at qubit measurement-pauli)
                              (get-pauli-operator-at qubit (frame-> f (fst measurement-pair))))
                          (bimap (fn (p) (pauli-* (frame-> f (fst measurement-pair)) p))
                                 (fn (e) (classical-xor (ClassicalVariable (snd measurement-pair)) e))
                                 expression-assignment)
                          expression-assignment))
                     (_ (error "Encountered non-single-qubit `Measurement`."))))
                 #[(default) (default)]
                 measurement-pairs)
      (#[p e]
       (if (== (get-pauli-sign measurement-pauli) (get-pauli-sign p))
           #[v e]
           #[v (classical-bit-flip e)]))))

  (declare map-measurements ((List Measurement) * Circuit * Frame -> Assignments))
  (define (map-measurements measurements c f)
    "Given the output of the `measurement-search` function, provide the `Assignments` object that recovers

the intended measurement statistics."
    (let ((measurement-pairs (get-measurement-pairs-from-circuit c)))
      (fold (fn (a measurement-pair)
              (add-instruction a (map-single-measurement measurement-pair measurement-pairs f)))
            (default)
            (get-measurement-pairs-from-measurements measurements)))))

(coalton-toplevel

  (declare optimize-graph (Boolean * (Gate -> IFix) * Graph -> Graph))
  (define (optimize-graph _preserve-state? _clifford-costs g)
    "TODO: Add on-preparation intermediary optimization steps."
    g))
