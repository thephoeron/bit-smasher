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
                                :claim "BIT+, BIT*, BIT-FLOOR, BIT-CEILING and BIT/ agree with CL's +, *, FLOOR and CEILING, and BIT- is the absolute value of CL's -")
  (with-factors ((a (sized-naturals)) (b (sized-naturals)))
    (expect-equal (+ a b) (int<- (bit-sum a (bits<- b))))
    (expect-equal (abs (- a b)) (int<- (bit-difference (hex<- a) b)))
    (expect-equal (* a b) (int<- (bit-product (octets<- a) b)))
    (unless (zerop b)
      (expect-equal (floor a b) (int<- (bit-floor a b)))
      (expect-equal (ceiling a b) (int<- (bit-ceiling a b)))
      (expect-equal (floor a b) (int<- (bit-quotient a b))))))

(deftest bit-quotient-remainder (:suite arithmetic :trials 300
                                 :claim "BIT-QUOTIENT's two values are FLOOR's quotient and remainder")
  ;; In 1.0.4 the second value was 1 for any inexact division, not the remainder.
  (with-factors ((a (sized-naturals)) (b (integers 1 100000)))
    (multiple-value-bind (q r) (floor a b)
      (expect-values (list (bits<- q) (bits<- r)) (bit-quotient a b))
      (expect-equal r (int<- (nth-value 1 (bit/ (bits<- a) (hex<- b))))))))

(deftest bit-quotient-known-answers (:suite arithmetic :claim "BIT/ gives the quotient and remainder by hand")
  (expect-values (list #*00000001 #*00000011) (bit/ 7 4))
  (expect-values (list #*00000010 #*00000001) (bit/ 9 4))
  (expect-values (list #*00000010 #*00000000) (bit/ 8 4))
  (expect-values (list #*00000100 #*00000000) (bit/ #*1000 #*0010))
  (expect-values (list #*00001000 #*00000100) (bit/ 100 3 4) :description "100 divided by 3 x 4")
  (expect-values (list #*00000000 #*00000001) (bit/ 4) :description "(/ 4): 1 divided by 4")
  (expect-signals division-by-zero (bit/ 7 0)))

(deftest shifts-match-ash (:suite arithmetic :trials 300
                           :claim "LSHIFT and RSHIFT are ASH, by 0 to 70 bits, on integers, bit-vectors and hex strings")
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
