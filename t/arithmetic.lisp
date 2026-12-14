;;;; t/arithmetic.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; Known answers, carried over from the Prove suite of 1.0.4.

(deftest arithmetic-known-answers (:suite arithmetic :claim "The arithmetic functions give the 1.0.4 answers")
  (expect-equal #*00001010 (bit+ #*0010 #*1000))
  (expect-equal #*00000110 (bit- #*1000 #*0010))
  (expect-equal #*00010000 (bit* #*1000 #*0010))
  (expect-equal #*00000100 (bit/ #*1000 #*0010))
  (expect-equal #*00000100 (bit-floor #*1000 #*0010))
  (expect-equal #*00000100 (bit-ceiling #*1000 #*0010))
  (expect-equal #*00000010 (bit- #*0000 #*0010) :description "README: +2, not -2"))

(deftest shift-known-answers (:suite arithmetic :claim "The shifts give the 1.0.4 answers")
  (expect-equal #*00001000 (<< #*0010 2))
  (expect-equal #*0000001111111100 (<< "FF" 2))
  (expect-equal #*0000001111111100 (<< (octets<- 255) 2))
  (expect-equal #*0000001111111100 (<< 255 2))
  (expect-signals type-error (<< #(255) 2))
  (expect-equal #*00000010 (>> #*1000 2))
  (expect-equal #*00111111 (>> "FF" 2))
  (expect-equal #*00111111 (>> (octets<- 255) 2))
  (expect-equal #*00111111 (>> 255 2))
  (expect-signals type-error (>> #(255) 2)))

;;; The arithmetic against CL's own, over drawn operands.

(deftest arithmetic-matches-cl (:suite arithmetic :trials 300
                                :claim "BIT+, BIT-, BIT* and BIT-FLOOR give the absolute ceiling of CL's +, -, * and FLOOR")
  (with-factors ((a (sized-naturals)) (b (sized-naturals)))
    (expect-equal (+ a b) (int<- (bit-sum a (bits<- b))))
    (expect-equal (abs (- a b)) (int<- (bit-difference (hex<- a) b)))
    (expect-equal (* a b) (int<- (bit-product (octets<- a) b)))
    (unless (zerop b)
      (expect-equal (floor a b) (int<- (bit-floor a b)))
      (expect-equal (ceiling a b) (int<- (bit-ceiling a b)))
      (expect-equal (floor a b) (int<- (bit-quotient a b))))))

(deftest bit-quotient-remainder
    (:suite arithmetic :trials 100
     :pending "In 1.0.4 the second value is 1 when the division is inexact, not the remainder; whether to change it (a breaking change) is the maintainer's call"
     :claim "BIT-QUOTIENT's second value is the remainder, as FLOOR's is")
  (with-factors ((a (integers 0 10000)) (b (integers 1 100)))
    (expect-equal (mod a b) (int<- (nth-value 1 (bit-quotient a b))))))

(deftest shifts-match-ash (:suite arithmetic :trials 300
                           :claim "LSHIFT and RSHIFT are ASH, by any count, on every kind of input")
  (with-factors ((n (sized-naturals)) (count (integers 0 70)))
    (expect-equal (ash n count) (int<- (lshift n count)))
    (expect-equal (ash n (- count)) (int<- (rshift n count)))
    (expect-equal (ash n count) (int<- (<< (bits<- n) count)))
    (expect-equal (ash n (- count)) (int<- (>> (hex<- n) count)))))

(deftest aliases (:suite arithmetic :claim "The short names are the same functions as the long ones")
  (expect (eq (fdefinition 'bit+) (fdefinition 'bit-sum)))
  (expect (eq (fdefinition 'bit-) (fdefinition 'bit-difference)))
  (expect (eq (fdefinition 'bit*) (fdefinition 'bit-product)))
  (expect (eq (fdefinition 'bit/) (fdefinition 'bit-quotient)))
  (expect (eq (fdefinition '<<) (fdefinition 'lshift)))
  (expect (eq (fdefinition '>>) (fdefinition 'rshift))))
