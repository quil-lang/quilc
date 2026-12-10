;;;; pauli-operator-lisp
;;;;
;;;; Author: Yarin Heffes

(defpackage #:cl-quil.foust/pauli-operator
  (:documentation
  "This package represents Pauli Operators, I, X, Y, and Z.")
  (:use
   #:coalton
   #:coalton-prelude)
  (:export
   #:Commute
   #:commute?
   #:mcommute?
   #:PauliOperator
   #:I
   #:X
   #:Y
   #:Z
   #:pauli-operator-*
   #:next-pauli-operator
   #:prev-pauli-operator
   #:levi-civita))

(in-package #:cl-quil.foust/pauli-operator)

(named-readtables:in-readtable coalton:coalton)

(coalton-toplevel

  (define-class (Commute :a)
    "A class of types whose objects may or may not commute with one another."
    (commute? (:a * :a -> Boolean))))

(coalton-toplevel

  (repr :enum)
  (define-type PauliOperator
    "This type represents the single-qubit Pauli Operators, I, X, Y, and Z, without storing their phases."
    I X Y Z)

  (define-instance (Eq PauliOperator)
    (define (== p q)
      (match #[p q]
        (#[(I) (I)] True)
        (#[(X) (X)] True)
        (#[(Y) (Y)] True)
        (#[(Z) (Z)] True)
        (_ False))))

  (define-instance (Default PauliOperator)
    (define (default) I)))

(coalton-toplevel

  (declare pauli-operator-* (PauliOperator * PauliOperator -> PauliOperator))
  (define (pauli-operator-* p q)
    "The product of two `PauliOperator`s, ignoring its phase."
    (match #[p q]
      (#[(I) _] q)
      (#[_ (I)] p)
      (#[(X) (X)] I)
      (#[(Y) (Y)] I)
      (#[(Z) (Z)] I)
      (#[(X) (Z)] Y)
      (#[(Z) (X)] Y)
      (#[(X) (Y)] Z)
      (#[(Y) (X)] Z)
      (#[(Y) (Z)] X)
      (#[(Z) (Y)] X)))

  (define-instance (Semigroup PauliOperator)
    (define <> pauli-operator-*))

  (define-instance (Monoid PauliOperator)
    (define mempty I)))

(coalton-toplevel

  (define-instance (Commute PauliOperator)
    (define (commute? p q)
      ;; Two `PauliOperator`s commute if and only if either at least
      ;; one of them is `I` or if they are the same `PauliOperator`.
      (match #[p q]
        (#[(I) _] True)
        (#[_ (I)] True)
        (#[(X) (X)] True)
        (#[(Y) (Y)] True)
        (#[(Z) (Z)] True)
        (_ False))))

  (declare next-pauli-operator (PauliOperator -> PauliOperator))
  (define (next-pauli-operator p)
    "Return the next `PauliOperator`, cyclically: `X` -> `Y` -> `Z`. `I` emits an error."
    (match p
      ((I) (error "`I` has no next pauli operator."))
      ((X) Y)
      ((Y) Z)
      ((Z) X)))

  (declare prev-pauli-operator (PauliOperator -> PauliOperator))
  (define (prev-pauli-operator p)
    "Return the previous `PauliOperator`, cyclically: `X` <- `Y` <- `Z`. `I` emits an error."
    (match p
      ((I) (error "`I` has no previous pauli operator."))
      ((X) Z)
      ((Y) X)
      ((Z) Y)))

  (declare levi-civita (PauliOperator * PauliOperator -> IFix))
  (define (levi-civita p q)
    "Return 0 if `p` and `q` commute, 1 if they are cyclic, and -1 if they are anti-cyclic,

according to the cycle `X` -> `Y` -> `Z`."
    (match #[p q]
      (#[(I) _] 0)
      (#[_ (I)] 0)
      (#[(X) (X)] 0)
      (#[(Y) (Y)] 0)
      (#[(Z) (Z)] 0)
      (#[(X) (Y)] 1)
      (#[(Y) (Z)] 1)
      (#[(Z) (X)] 1)
      (#[(Z) (Y)] -1)
      (#[(Y) (X)] -1)
      (#[(X) (Z)] -1))))

(coalton-toplevel

  (define-instance (Into PauliOperator Char)
    (define (into p)
      (match p
        ((I) #\I)
        ((X) #\X)
        ((Y) #\Y)
        ((Z) #\Z))))

  (define-instance (Into PauliOperator String)
    (define (into p)
      (match p
        ((I) "I")
        ((X) "X")
        ((Y) "Y")
        ((Z) "Z"))))

  (define-instance (TryInto Char PauliOperator)
    (define (tryinto char)
      (match char
        (#\I (Some I))
        (#\X (Some X))
        (#\Y (Some Y))
        (#\Z (Some Z))
        (_ None)))))
