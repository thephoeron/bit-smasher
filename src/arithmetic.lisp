;;;; arithmetic.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

(defun bit-vector-integer-value-and-place (bit-vector)
  "Return the bits of BIT-VECTOR, most significant first, as an integer as
the primary value, and the number of bits as the secondary value."
  (declare (type bit-vector bit-vector))
  (let ((value 0))
    (loop for bit across bit-vector
          do (setf value (logior (ash value 1) bit)))
    (values value (length bit-vector))))

(defun bit-sum (&rest rest)
  "Addition for bit-vectors.  Return result SUM forced to absolute ceiling value."
  (let* ((intlist (loop for i in rest collect (int<- i)))
         (sum (apply #'+ intlist)))
    (bits<- (abs (ceiling sum)))))

(defun bit-difference (&rest rest)
  "Subtraction for bit-vectors.  Return result DIFFERENCE forced to absolute ceiling value."
  (let* ((intlist (loop for i in rest collect (int<- i)))
         (difference (apply #'- intlist)))
    (bits<- (abs (ceiling difference)))))

(defun bit-product (&rest rest)
  "Multiplication for bit-vectors.  Return result PRODUCT forced to absolute ceiling value."
  (let* ((intlist (loop for i in rest collect (int<- i)))
         (prod (apply #'* intlist)))
    (bits<- (abs (ceiling prod)))))

(defun bit-quotient (number &rest more)
  "Division for bit-vectors.  Return the QUOTIENT and REMAINDER of FLOOR,
each forced to its absolute value: NUMBER is divided by the product of
MORE, and with no MORE it is read as (/ NUMBER), so the dividend is 1."
  (let ((dividend (int<- number))
        (divisors (loop for i in more collect (int<- i))))
    (multiple-value-bind (quotient remainder)
        (if divisors
            (floor dividend (reduce #'* divisors))
            (floor 1 dividend))
      (values (bits<- (abs quotient)) (bits<- (abs remainder))))))

(defun bit-floor (&rest rest)
  "Floor division for bit-vectors.  Return result FLOOR forced to absolute ceiling value."
  (let* ((intlist (loop for i in rest collect (int<- i)))
         (the-floor (floor (apply #'/ intlist))))
    (bits<- (abs (ceiling the-floor)))))

(defun bit-ceiling (&rest rest)
  "Ceiling division for bit-vectors.  Return result CEILING forced to absolute ceiling value."
  (let* ((intlist (loop for i in rest collect (int<- i)))
         (the-ceiling (ceiling (apply #'/ intlist))))
    (bits<- (abs (ceiling the-ceiling)))))

(defun lshift (n count)
  "Return a bit vector of N left-shifted by COUNT. N may be an integer, bit-vector, octet-vector, or hex-string."
  (etypecase n
    (integer
     (bits<- (ash n count)))
    (bit-vector
     (bits<- (ash (int<- n) count)))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (bits<- (ash (int<- n) count)))
    (string
     (bits<- (ash (int<- n) count)))))

(defun rshift (n count)
  "Return a bit vector of N right-shifted by COUNT. N may be an integer, bit-vector, octet-vector, or hex-string."
  (etypecase n
    (integer
     (bits<- (ash n (- count))))
    (bit-vector
     (bits<- (ash (int<- n) (- count))))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (bits<- (ash (int<- n) (- count))))
    (string
     (bits<- (ash (int<- n) (- count))))))

