;;;; Author: Yarin Heffes

(defpackage #:cl-quil-tests/foust-tests
  (:documentation
   "This package defines a series of test to validate the stability of Foust in the event of

any change to the repository.")
  (:use #:coalton
        #:coalton-prelude
        #:coalton-testing)
  (:use #:cl-quil.foust/pauli
        #:cl-quil.foust/frame
        #:cl-quil.foust/assignments
        #:cl-quil.foust/node
        #:cl-quil.foust/gate
        #:cl-quil.foust/circuit
        #:cl-quil.foust/graph
        #:cl-quil.foust/cost
        #:cl-quil.foust/reduce)
  (:import-from
   #:coalton/list
   #:nth
   #:combsof)
  (:local-nicknames
   (#:iter #:coalton/iterator)
   (#:list #:coalton/list)
   (#:map #:coalton/ordmap)
   (#:result #:coalton/result)
   (#:quil #:coalton-quil)
   (#:foust-quil #:cl-quil.foust-quil))
  (:export #:run-tests))

(in-package #:cl-quil-tests/foust-tests)

(named-readtables:in-readtable coalton:coalton)

(fiasco:define-test-package #:cl-quil-tests.foust/fiasco-test-package)

(coalton-fiasco-init #:cl-quil-tests.foust/fiasco-test-package)

(cl:defun run-tests (cl:&key (headless cl:nil))
  "Run the Foust tests. If HEADLESS is true, disable debugging and quit with the test status."
  (cl:let ((successp
             (fiasco:run-package-tests
              :packages '(#:cl-quil-tests.foust/fiasco-test-package)
              :describe-failures cl:t
              :interactive (cl:not headless))))
    (cl:when headless
      (uiop:quit (cl:if successp 0 1)))
    successp))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/sign`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-sign-equals ()
  (is (/= Minus Plus))
  (is (/= Plus Minus))
  (is (== Plus Plus))
  (is (== Minus Minus))
  (is (== Plus (default))))

(define-test test-sign-* ()
  (is (== Plus (sign-* Minus Minus)))
  (is (== Minus (sign-* Minus Plus)))
  (is (== Minus (sign-* Plus Minus)))
  (is (== Plus (sign-* Plus Plus)))

  (is (== Plus (msum [Plus Minus Minus Minus Plus Minus])))
  (is (== Minus (msum [Minus Plus Minus Minus Plus Plus]))))

(define-test test-sign-into ()
  (is (== Plus (unwrap (tryinto #\+))))
  (is (== Minus (unwrap (tryinto #\-))))

  (is (== #\+ (into Plus)))
  (is (== #\- (into Minus)))

  (is (== "+" (into Plus)))
  (is (== "-" (into Minus))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/pauli-operator`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare pauli-operators (List PauliOperator))
  (define pauli-operators [I X Y Z])

  (define (both condition? this that)
    (is (condition? this that))
    (is (condition? that this)))

  (define (bothf condition? func this that)
    (is (condition? (func this that)))
    (is (condition? (func that this)))))

(define-test test-pauli-operator-equals ()
  (iter:for-each!
   (fn (p)
     (is (== p p)))
   (iter:into-iter pauli-operators))

  (iter:for-each!
   (fn (pq)
     (both /= (nth 0 pq) (nth 1 pq)))
   (iter:into-iter (combsof 2 pauli-operators))))

(define-test test-pauli-operator-commute ()
  (is (commute? I I))
  (iter:for-each!
   (fn (p)
     (both commute? I p)
     (is (commute? p p)))
   (iter:into-iter (unwrap (tail pauli-operators))))

  (iter:for-each!
   (fn (pq)
     (bothf not commute? (nth 0 pq) (nth 1 pq)))
   (iter:into-iter (combsof 2 (list:cdr pauli-operators)))))

(define-test test-pauli-operator-* ()
  (iter:for-each!
   (fn (p)
     (is (== I (pauli-operator-* p p))))
   (iter:into-iter pauli-operators))
  (bothf (fn (operator) (== X operator)) pauli-operator-* Y Z)
  (bothf (fn (operator) (== Y operator)) pauli-operator-* Z X)
  (bothf (fn (operator) (== Z operator)) pauli-operator-* X Y)

  (is (== X (msum [X Y Z X Z Y X]))))

(define-test test-pauli-operator-levi-civita ()
  (is (== Y (next-pauli-operator X)))
  (is (== Z (next-pauli-operator Y)))
  (is (== X (next-pauli-operator Z)))
  (is (== Z (prev-pauli-operator X)))
  (is (== X (prev-pauli-operator Y)))
  (is (== Y (prev-pauli-operator Z)))

  (is (== 0 (levi-civita I I)))
  (iter:for-each!
   (fn (p)
     (bothf (fn (value) (== 0 value)) levi-civita I p)
     (is (== 0 (levi-civita p p))))
   (iter:into-iter (unwrap (tail pauli-operators))))

  (is (== -1 (levi-civita Y X)))
  (is (== +1 (levi-civita X Y)))

  (is (== -1 (levi-civita Z Y)))
  (is (== +1 (levi-civita Y Z)))

  (is (== -1 (levi-civita X Z)))
  (is (== +1 (levi-civita Z X))))

(define-test test-pauli-operator-into ()
  (is (== i (unwrap (tryinto #\I))))
  (is (== X (unwrap (tryinto #\X))))
  (is (== Y (unwrap (tryinto #\Y))))
  (is (== Z (unwrap (tryinto #\Z))))

  (is (== #\I (into I)))
  (is (== #\X (into X)))
  (is (== #\Y (into Y)))
  (is (== #\Z (into Z)))

  (is (== "I" (into I)))
  (is (== "X" (into X)))
  (is (== "Y" (into Y)))
  (is (== "Z" (into Z))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/pauli`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (define paulis (cons (Pauli Plus [=>])
                       (map (fn (p) (Pauli Plus (map:insert [=>] 0 p)))
                            (list:cdr pauli-operators)))))

(define-test test-pauli-make-pauli ()
  (iter:for-each!
   (fn (pairing)
     (is ((uncurry ==) (map-snd (fn (p)
                                  (Pauli Plus [#[0 p]]))
                                pairing))))
   (iter:into-iter (zip paulis pauli-operators)))

  (is (== (Pauli Minus [#[0 I]
                        #[1 X]
                        #[2 Z]])
          (Pauli Minus (map:insert (map:insert [=>] 1 X) 2 Z)))))

(define-test test-pauli-into ()
  (iter:for-each!
   (fn (pairing)
     (is ((uncurry ==) (map-snd (compose unwrap tryinto) pairing))))
   (iter:into-iter (zip paulis ["+I" "+X" "+Y" "+Z"])))

  (is (== (Pauli Minus (map:insert (map:insert [=>] 1 X) 2 Z))
          (unwrap (tryinto "-IXZ")))))

(define-test test-pauli-commute ()
  (iter:for-each!
   (fn (pairing-one)
     (iter:for-each!
      (fn (pairing-two)
        (is (== (commute? (fst pairing-one) (fst pairing-two))
                (commute? (snd pairing-one) (snd pairing-two)))))
      (iter:into-iter (zip paulis pauli-operators))))
   (iter:into-iter (zip paulis pauli-operators)))

  (is (commute? (Pauli Plus [#[0 X]
                             #[1 Y]
                             #[2 X]
                             #[3 Z]
                             #[4 i]])
                (Pauli Minus [#[0 Y]
                              #[1 Y]
                              #[2 X]
                              #[3 X]
                              #[4 Z]])))

  (is (not (commute? (Pauli Plus [#[0 X]
                                  #[1 Y]
                                  #[2 X]
                                  #[3 Z]
                                  #[4 i]])
                     (Pauli Minus [#[0 Y]
                                   #[1 Y]
                                   #[2 Z]
                                   #[3 X]
                                   #[4 Z]])))))

(define-test test-pauli-* ()
  (iter:for-each!
   (fn (p)
     (is (== (pauli-* p p) (default))))
   (iter:into-iter paulis))

  (is (== (unwrap (tryinto "-YXYIIZZIZZY"))
          (pauli-* (unwrap (tryinto "+XYIIXYZZXIX"))
                   (unwrap (tryinto "+ZZYIXXIZYZZ"))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/frame`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare permsof (UFix * (List :a) -> (List (List :a))))
  (define (permsof n l)
    (concatmap list:perms (combsof n l)))

  (declare single-qubit-paulis (List Pauli))
  (define single-qubit-paulis (concatmap (fn (sign-s)
                                           (map (fn (p) (make-pauli-one p 0 sign-s))
                                                (list:cdr pauli-operators)))
                                         [Minus Plus]))

  ;; 24 one-qubit Cliffords.
  (declare single-qubit-frames (List Frame))
  (define single-qubit-frames (concatmap
                               (fn (pq)
                                 [(Frame [#[0 #[(nth 0 pq) (nth 1 pq)]]])
                                  (Frame [#[0 #[(nth 1 pq) (nth 0 pq)]]])])
                               (filter (fn (pq) (not (commute? (nth 0 pq) (nth 1 pq))))
                                       (combsof 2 single-qubit-paulis))))

  (declare two-qubit-paulis (List Pauli))
  (define two-qubit-paulis (concatmap
                            (fn (sign-s)
                              (concatmap
                               (fn (p)
                                 (map
                                  (fn (q)
                                    (make-pauli-two p q 0 1 sign-s))
                                  pauli-operators))
                               pauli-operators))
                            [Minus Plus]))

  ;; 11520 two-qubit Cliffords.
  (declare two-qubit-frames (List Frame))
  (define two-qubit-frames (map (fn (pqpq)
                                  (match pqpq
                                    ((Cons p1 (Cons q1 (Cons p2 (Cons q2 (Nil)))))
                                     (Frame [#[0 #[p1 q1]]
                                             #[1 #[p2 q2]]]))
                                    (_ (error ""))))
                                (filter (fn (pqpq)
                                          (match pqpq
                                            ((Cons p1 (Cons q1 (Cons p2 (Cons q2 (Nil)))))
                                             (and (not (commute? p1 q1))
                                                  (not (commute? p2 q2))
                                                  (commute? p1 p2)
                                                  (commute? p1 q2)
                                                  (commute? q1 p2)
                                                  (commute? q1 q2)))
                                            (_ (error ""))))
                                        (permsof 4 two-qubit-paulis)))))

(coalton-toplevel

  (declare random-from (UFix * (List :a) -> (List :a)))
  (define (random-from n xs)
    (let ((l (length xs)))
      (map (fn (index) (nth index xs))
           (lisp (-> (List UFix)) (n l)
             (cl:loop :repeat n :collect (cl:random l)))))))

(define-test test-frame-><- ()
  (iter:for-each!
   (fn (frame-f)
     (iter:for-each!
      (fn (p)
        (is (== p (frame-> frame-f (frame<- frame-f p))))
        (is (== p (frame<- frame-f (frame-> frame-f p))))
        (is (== (frame-> frame-f p) (frame<- (frame-inverse frame-f) p)))
        (is (== (frame<- frame-f p) (frame-> (frame-inverse frame-f) p))))
      (iter:into-iter (random-from 8 two-qubit-paulis)))
     (is (== (default) (frame-compose frame-f (frame-inverse frame-f))))
     (is (== (default) (frame-compose (frame-inverse frame-f) frame-f))))
   (iter:into-iter (random-from 288 two-qubit-frames))))

(define-test test-single-qubit-frames ()
  (iter:for-each!
   (fn (p)
     (is (== (frame-from-pauli-gate p 0)
             (frame-inverse (frame-from-pauli-gate p 0))))
     (iter:for-each!
      (fn (sign-s)
        (is (== (frame-from-h sign-s p 0) (frame-inverse (frame-from-h sign-s p 0)))))
      (iter:into-iter [Minus Plus]))
     (is (== (frame-from-s False p 0)
             (frame-inverse (frame-from-s True p 0))))
     (is (== (frame-from-s True p 0)
             (frame-inverse (frame-from-s False p 0)))))
   (iter:into-iter (list:cdr pauli-operators)))
  (iter:for-each!
   (fn (s-one)
     (iter:for-each!
      (fn (s-two)
        (iter:for-each!
         (fn (s-three)
           (is (== (frame-from-permute s-one s-two s-three 0)
                   (frame-inverse (frame-from-permute (sign-* Minus s-one)
                                                      (sign-* Minus s-two)
                                                      (sign-* Minus s-three)
                                                      0)))))
         (iter:into-iter [Plus Minus])))
      (iter:into-iter [Plus Minus])))
   (iter:into-iter [Plus Minus])))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/assignments`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-classical-xor ()
  (let ((expr1 (ClassicalExpression [0 1 2 5   9 18    34] False))
        (expr2 (ClassicalExpression [0   2 5 7   18 22   ] True))
        (expr3 (classical-xor expr1 expr2)))
    (is (== [1 7 9 22 34] (list:sort (get-classical-expression-variables expr3))))
    (is (== True (get-classical-expression-bit expr3)))
    (is (== "c1 + c7 + c9 + c22 + c34 + 1" (into expr3)))))

(define-test test-simplify-assignments ()
  (let ((mu1 (fold add-instruction
                   (null-assignments 4)
                   [#[0 (ClassicalVariable 5)]
                    #[1 (ClassicalVariable 6)]
                    #[2 (ClassicalVariable 4)]
                    #[3 (ClassicalVariable 7)]
                    #[6 (fold classical-xor
                              (ClassicalBit True)
                              (map ClassicalVariable [4 5 7]))]
                    #[8 (classical-xor (ClassicalVariable 6)
                                       (ClassicalVariable 5))]
                    #[7 (ClassicalBit True)]]))
        (mu2 (simplify-assignments mu1)))
    (is (== [#[0 (ClassicalVariable 5)]
             #[1 (classical-xor (ClassicalVariable 4)
                                (ClassicalVariable 5))]
             #[2 (ClassicalVariable 4)]
             #[3 (ClassicalBit True)]]
            (get-assignments-instructions mu2)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/angle`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-angle-equals ()
  (is (== (Angle 0/1) (default)))
  (is (== (Angle 0/1) (Angle 1/1))))

(define-test test-make-angle ()
  (is (== (Angle 0/1) (Angle 1/1)))
  (is (== (Angle 1/8) (Angle 9/8)))
  (is (== (Angle 1/8) (Angle -7/8))))

(define-test test-angle-ops ()
  (is (== (Angle 0/1) (+ (Angle 7/4) (Angle -6/8))))
  (is (== (Angle 1/2) (- (Angle 2/3) (Angle 2/12))))
  (is (== (Angle 7/8) (negate (Angle 9/8)))))

(define-test test-angle-order ()
  (is (== (Some 0) (angle-order (Angle 0/1))))
  (is (== (Some 0) (angle-order (Angle 7/7))))
  (is (== (Some 1) (angle-order (Angle 9/4))))
  (is (== (Some 2) (angle-order (Angle -4/8))))
  (is (== (Some 3) (angle-order (Angle 9/12))))
  (is (none? (angle-order (Angle 1/3))))
  (is (none? (angle-order (Angle 1/7)))))

(define-test test-angle-into ()
  (is (== "0" (into (Angle 1/1))))
  (is (== "2π/3" (into (Angle 1/3))))
  (is (== "π/2" (into (Angle -3/4)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/node`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/gate`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel
  (define +x (the Pauli (unwrap (tryinto "+X"))))
  (define +y (the Pauli (unwrap (tryinto "+Y"))))
  (define +z (the Pauli (unwrap (tryinto "+Z"))))
  (define -x (the Pauli (unwrap (tryinto "-X"))))
  (define -y (the Pauli (unwrap (tryinto "-Y"))))
  (define -z (the Pauli (unwrap (tryinto "-Z")))))


(define-test test-gate->frame ()
  (iter:for-each!
   (fn (p)
     (is (== (gate->frame (PauliGate p 0))
             (frame-from-pauli-gate p 0)))
     (iter:for-each!
      (fn (sign-s)
        (is (== (gate->frame (H sign-s p 0)) (frame-from-h sign-s p 0))))
      (iter:into-iter [Minus Plus]))
     (is (== (gate->frame (S p 0))
             (frame-from-s False p 0)))
     (is (== (gate->frame (Sdag p 0))
             (frame-from-s True p 0))))
   (iter:into-iter (unwrap (tail pauli-operators))))
  (iter:for-each!
   (fn (s-one)
     (iter:for-each!
      (fn (s-two)
        (iter:for-each!
         (fn (s-three)
           (is (== (gate->frame (Permute s-one s-two s-three 0))
                   (frame-from-permute s-one s-two s-three 0))))
         (iter:into-iter [Plus Minus])))
      (iter:into-iter [Plus Minus])))
   (iter:into-iter [Plus Minus])))

(define-test test-row->gate ()
  (let ((test-row (fn (b p q gate-g)
                    (is (== (gate->frame gate-g) (gate->frame (row->gate b #[0 #[p q]])))))))

    (test-row False +x +z (H Plus y 0))
    (test-row False -x -z (H Minus y 0))
    (test-row False +y -x (H Plus x 0))
    (test-row False -y -x (H Minus x 0))
    (test-row False -z +y (H Plus Z 0))
    (test-row False -z -y (H Minus Z 0))
    (test-row False +z -y (S Z 0))
    (test-row False +y +x (S x 0))
    (test-row False -x +z (S y 0))
    (test-row False +Z +y (SDag z 0))
    (test-row False -y +x (SDag x 0))
    (test-row False +x -z (SDag y 0))
    (test-row False -z +x (PauliGate x 0))
    (test-row False -z -x (PauliGate y 0))
    (test-row False +z -x (PauliGate Z 0))
    (test-row False +x +y (Permute Plus Plus Plus 0))
    (test-row False -y -z (Permute Plus Plus Minus 0))
    (test-row False -y +z (Permute Plus Minus Plus 0))
    (test-row False -x -y (Permute Plus Minus Minus 0))
    (test-row False +y -z (Permute Minus Plus Plus 0))
    (test-row False +x -y (Permute Minus Plus Minus 0))
    (test-row False -x +y (Permute Minus Minus Plus 0))
    (test-row False +y +z (Permute Minus Minus Minus 0))

    (test-row True +x +z (H Plus y 0))
    (test-row True -x -z (H Minus y 0))
    (test-row True +y -x (H Plus x 0))
    (test-row True -y -x (H Minus x 0))
    (test-row True -z +y (H Plus Z 0))
    (test-row True -z -y (H Minus Z 0))
    (test-row True +z -y (SDag Z 0))
    (test-row True +y +x (SDag x 0))
    (test-row True -x +z (SDag y 0))
    (test-row True +z +y (S Z 0))
    (test-row True -y +x (S x 0))
    (test-row True +x -z (S y 0))
    (test-row True -z +x (PauliGate x 0))
    (test-row True -z -x (PauliGate y 0))
    (test-row True +z -x (PauliGate Z 0))
    (test-row True +x +y (Permute Minus Minus Minus 0))
    (test-row True -y -z (Permute Minus Minus Plus 0))
    (test-row True -y +z (Permute Minus Plus Minus 0))
    (test-row True -x -y (Permute Minus Plus Plus 0))
    (test-row True +y -z (Permute Plus Minus Minus 0))
    (test-row True +x -y (Permute Plus Minus Plus 0))
    (test-row True -x +y (Permute Plus Plus Minus 0))
    (test-row True +y +z (Permute Plus Plus Plus 0))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/circuit`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-make-circuit ()

  (let ((circuit-c (make-circuit
                    [(R Z (Angle 1/3) 0)
                     (Controlled x 0 1)
                     (Meas Plus x 0 0)
                     (MeasMult -x 1)
                     (Meas Plus z 1 3)])))
    (is (== 4 (get-assignments-next-fresh-index
               (get-circuit-assignments
                circuit-c))))
    (is (== 4 (get-assignments-first-fresh-index
               (get-circuit-assignments
                circuit-c))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/graph`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/cost`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(coalton-toplevel

  (declare single-qubit-cliffords (List (UFix -> Gate)))
  (define single-qubit-cliffords
    [(fn (qubit) (PauliGate X qubit))
     (fn (qubit) (PauliGate Y qubit))
     (fn (qubit) (PauliGate Z qubit))
     (fn (qubit) (S X qubit))
     (fn (qubit) (S Y qubit))
     (fn (qubit) (S Z qubit))
     (fn (qubit) (SDag X qubit))
     (fn (qubit) (SDag Y qubit))
     (fn (qubit) (SDag Z qubit))
     (fn (qubit) (H Plus X qubit))
     (fn (qubit) (H Plus Y qubit))
     (fn (qubit) (H Plus Z qubit))
     (fn (qubit) (H Minus X qubit))
     (fn (qubit) (H Minus Y qubit))
     (fn (qubit) (H Minus Z qubit))
     (fn (qubit) (Permute Plus Plus Plus qubit))
     (fn (qubit) (Permute Plus Plus Minus qubit))
     (fn (qubit) (Permute Plus Minus Plus qubit))
     (fn (qubit) (Permute Plus Minus Minus qubit))
     (fn (qubit) (Permute Minus Plus Plus qubit))
     (fn (qubit) (Permute Minus Plus Minus qubit))
     (fn (qubit) (Permute Minus Minus Plus qubit))
     (fn (qubit) (Permute Minus Minus Minus qubit))])

  (declare random-boolean (Void -> Boolean))
  (define (random-boolean)
    (== 1 (lisp (-> UFix) () (cl:random 2))))

  (declare randn (UFix -> UFix))
  (define (randn n)
    (lisp (-> UFix) (n) (cl:random n)))

  (declare randt (UFix -> #[UFix UFix]))
  (define (randt n)
    (match #[(randn n) (randn n)]
      (#[n1 n2] (if (== n1 n2)
                    (randt n)
                    #[n1 n2]))))

  (declare random-pauli-operator (Void -> PauliOperator))
  (define (random-pauli-operator)
    (list:car (random-from 1 (list:cdr pauli-operators))))

  (declare tqes (UFix * UFix * Boolean -> (List Gate)))
  (define (tqes min-index max-index then-swap?)
    (do
     (p1 <- [x y Z])
     (p2 <- [x y Z])
     (index-one <- (range min-index max-index))
     (index-two <- (filter (fn (index) (< index-one index)) (range min-index max-index)))
      (pure (make-tqe p1 p2 index-one index-two then-swap?))))

  (declare random-two-qubit-clifford (UFix * UFix -> Frame))
  (define (random-two-qubit-clifford index-one index-two)
    (match (random-from 2 single-qubit-cliffords)
      ((Cons s1 (Cons s2 (Nil)))
       (pipe (gate->frame (s1 index-one))
             (fn (f) (frame-compose (gate->frame (s2 index-two)) f))
             (fn (f)
               (if (random-boolean)
                   (frame-compose
                    (gate->frame (make-tqe (random-pauli-operator)
                                           (random-pauli-operator)
                                           index-one
                                           index-two
                                           False))
                    f)
                   f))
             (fn (f)
               (if (random-boolean)
                   (frame-compose (frame-from-swap index-one index-two) f)
                   f))))
      (_ (error "Unexpected error."))))

  (declare random-n-qubit-clifford (UFix * UFix -> Frame))
  (define (random-n-qubit-clifford m n)
    (msum (map (fn (_) ((uncurry random-two-qubit-clifford) (randt n))) (range 0 (1- m)))))

  (declare random-npauli (UFix -> Pauli))
  (define (random-npauli n)
    (let ((p (Pauli (list:car (random-from 1 [Plus Minus]))
                         (zip (range 0 (1- n))
                              (random-from n pauli-operators)))))
      (if (== 0 (length (get-pauli-support p)))
          (random-npauli n)
          p)))

  (declare random-anticommuting-npauli (UFix -> #[Pauli Pauli]))
  (define (random-anticommuting-npauli n)
    (let ((pq #[(random-npauli n) (random-npauli n)]))
      (if ((uncurry commute?) pq)
          (random-anticommuting-npauli n)
          pq)))

  (declare random-singlet-nodes (UFix * UFix -> (List Node)))
  (define (random-singlet-nodes num-nodes n)
    (map (fn (p)
           (if (list:car (random-from 1 [True False]))
               (MeasurementNode (Measurement p 0))
               (RotationNode (Rotation p (Angle 1/3)))))
         (map (fn (_) (random-npauli n)) (range 0 (1- num-nodes)))))

  (declare random-factor-nodes (UFix * UFix -> (List Node)))
  (define (random-factor-nodes num-nodes n)
    (map (fn (pq)
           (match pq
             (#[p q]
              (if (list:car (random-from 1 [True False]))
                  (PreparationNode (Preparation p q))
                  (Rotation2Node (Rotation2 p q (Angle 1/3) (Angle 2/3)))))))
         (map (fn (_) (random-anticommuting-npauli n)) (range 0 (1- num-nodes))))))

(define-test test-delta-singlet-cost-no-swap ()
  (iter:for-each!
   (fn (n)
     (iter:for-each!
      (fn (t)
        (is (== (delta-node-cost t n)
                (- (into (node-cost (frame-node-> (gate->frame (dagger-tqe t)) n)))
                    (into (node-cost n))))))
      (iter:into-iter (tqes 0 4 False))))
   (iter:into-iter (random-singlet-nodes 30 5))))

(define-test test-delta-singlet-cost-with-swap ()
  (iter:for-each!
   (fn (n)
     (iter:for-each!
      (fn (t)
        (is (== (delta-node-cost t n)
                (- (into (node-cost (frame-node-> (gate->frame (dagger-tqe t)) n)))
                    (into (node-cost n))))))
      (iter:into-iter (tqes 0 4 True))))
   (iter:into-iter (random-singlet-nodes 30 5))))

(define-test test-delta-factor-cost-no-swap ()
  (iter:for-each!
   (fn (n)
     (iter:for-each!
      (fn (t)
        (is (== (delta-node-cost t n)
                (- (into (node-cost (frame-node-> (gate->frame (dagger-tqe t)) n)))
                    (into (node-cost n))))))
      (iter:into-iter (tqes 0 4 False))))
   (iter:into-iter (random-factor-nodes 30 5))))

(define-test test-delta-factor-cost-with-swap ()
  (iter:for-each!
   (fn (n)
     (iter:for-each!
      (fn (t)
        (is (== (delta-node-cost t n)
                (- (into (node-cost (frame-node-> (gate->frame (dagger-tqe t)) n)))
                    (into (node-cost n))))))
      (iter:into-iter (tqes 0 4 True))))
   (iter:into-iter (random-factor-nodes 30 5))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/reduce`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-singlet-nodes-reduce-no-swap ()
  (iter:for-each!
   (fn (n)
     (when (positive? (node-cost n))
       (let ((reductions (the (List Frame)
                              (iter:collect!
                               (map gate->frame (reduce-node (fn (_ _) False) n)))))
             (ts (tqes 0 4 False)))
         (iter:for-each!
          (fn (t)
            (is (== (list:member (gate->frame t) reductions)
                    (negative? (delta-node-cost t n)))))
          (iter:into-iter ts)))))
   (iter:into-iter (random-singlet-nodes 30 5))))

(define-test test-singlet-nodes-reduce-with-swap ()
  (iter:for-each!
   (fn (n)
     (when (positive? (node-cost n))
       (let ((reductions (the (List Frame)
                              (iter:collect!
                               (map gate->frame (reduce-node (fn (_ _) True) n)))))
             (ts (tqes 0 4 True)))
         (iter:for-each!
          (fn (t)
            (is (== (list:member (gate->frame t) reductions)
                    (negative? (delta-node-cost t n)))))
          (iter:into-iter ts)))))
   (iter:into-iter (random-singlet-nodes 30 5))))

(define-test test-factor-nodes-reduce-no-swap ()
  (iter:for-each!
   (fn (n)
     (when (positive? (node-cost n))
       (let ((reductions (the (List Frame)
                              (iter:collect!
                               (map gate->frame (reduce-node (fn (_ _) False) n)))))
             (ts (tqes 0 4 False)))
         (iter:for-each!
          (fn (t)
            (is (== (list:member (gate->frame t) reductions)
                    (negative? (delta-node-cost t n)))))
          (iter:into-iter ts)))))
   (iter:into-iter (random-factor-nodes 30 5))))

(define-test test-factor-nodes-reduce-with-swap ()
  (iter:for-each!
   (fn (n)
     (when (positive? (node-cost n))
       (let ((reductions (the (List Frame)
                              (iter:collect!
                               (map gate->frame (reduce-node (fn (_ _) True) n)))))
             (ts (tqes 0 4 True)))
         (iter:for-each!
          (fn (t)
            (is (== (list:member (gate->frame t) reductions)
                    (negative? (delta-node-cost t n)))))
          (iter:into-iter ts)))))
   (iter:into-iter (random-factor-nodes 30 5))))

(define-test test-row-reduce-no-swap ()
  (iter:for-each!
   (fn (frame-f)
     (iter:for-each!
      (fn (row-r)
        (when (positive? (row-cost row-r))
          (let ((reductions (iter:collect! (map gate->frame (reduce-row (fn (_ _) False) row-r))))
                (ts (tqes 0 3 False)))
            (iter:for-each!
             (fn (t)
               (is (== (negative? (delta-row-cost t row-r))
                       (list:member (gate->frame t) reductions))))
             (iter:into-iter ts)))))
      (iter:into-iter (map:entries (get-frame-row-map frame-f)))))
   (iter:into-iter (iter:take! 10 (iter:new (fn () (Some (random-n-qubit-clifford 40 4))))))))

(define-test test-row-reduce-with-swap ()
  (iter:for-each!
   (fn (frame-f)
     (iter:for-each!
      (fn (row-r)
        (when (positive? (row-cost row-r))
          (let ((reductions (iter:collect! (map gate->frame (reduce-row (fn (_ _) True) row-r))))
                (ts (tqes 0 3 True)))
            (iter:for-each!
             (fn (t)
               (is (== (negative? (delta-row-cost t row-r))
                       (list:member (gate->frame t) reductions))))
             (iter:into-iter ts)))))
      (iter:into-iter (map:entries (get-frame-row-map frame-f)))))
   (iter:into-iter (iter:take! 10 (iter:new (fn () (Some (random-n-qubit-clifford 40 4))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/optimize`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/compile`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  `foust/foust-quil`
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-test test-dag-distance ()
  (let ((links (quil:get-chip-specification-links
                (lisp (-> quil:QuilChipSpecification) ()
                  (cl-quil::build-nq-linear-chip 5)))))
    (is (== 1 (foust-quil::dag-distance links 0 1)))
    (is (== 2 (foust-quil::dag-distance links 2 0)))
    (is (== 3 (foust-quil::dag-distance links 1 4)))
    (is (== 4 (foust-quil::dag-distance links 4 0)))))

(define-test test-chip-aware-foust ()
  (let ((program (quil:parse-quil "H 0
CNOT 0 5
T 5
CNOT 3 10
T 10
CNOT 0 10
RZ(0.3) 0
CNOT 8 1
T 1")))
    (is (== program
            (foust-quil:foust-parsed-program program (Some (quil:build-IBM-Qx5)) True False)))))
