;;;; utils.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

;; open coding allows SBCL to remove unsatisfiable branches; Also detects type mismatch in compile time
(declaim (inline byte-length wide-bit-length min-bit-length twos-complement-p))

(defun byte-length (n)
  "Return the number of octets that OCTETS<- gives for N, an integer, bit-vector,
octet-vector, or hex-string.  Leading zeros count in an octet-vector or a
hex-string, and not in a bit-vector, so a bit-vector of zeros gives 0 where the
integer 0 gives 1."
  (etypecase n
    (integer
     (length (octets<- n)))
    (bit-vector
     (length (octets<- n)))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (length n))
    (string
     (length (octets<- n)))))

(defun wide-bit-length (n)
  "Return the length of the bit-vector that the library makes for the value N:
the fewest whole octets that hold an integer, or the value of a bit-vector, and
at least one; eight bits for each octet of an octet-vector; and four bits for
each digit of a hex-string."
  (etypecase n
    (integer
     (length (bits<- n)))
    (bit-vector
     (length (bits<- (int<- n))))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (length (bits<- n)))
    (string
     (length (bits<- n)))))

(defun min-bit-length (n)
  "Return the minimum number of bits required to represent an integer, bit-vector,
octet-vector, or hex-string value N, as INTEGER-LENGTH gives it: leading zeros
do not count, and 0 gives 0."
  (etypecase n
    (integer
     (integer-length n))
    (bit-vector
     (integer-length (int<- n)))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (integer-length (int<- n)))
    (string
     (integer-length (int<- n)))))

(defun %own-width (n)
  "Return the width in bits of the data N as it stands: the length of a
bit-vector, 8 bits for each octet, 4 bits for each hexadecimal digit, and for
an integer the whole octets that its INTEGER-LENGTH fills, at least one."
  (etypecase n
    (integer
     (* 8 (max 1 (ceiling (integer-length n) 8))))
    (bit-vector
     (length n))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (* 8 (length n)))
    (string
     (* 4 (length n)))))

(defun twos-complement-p (n &optional width)
  "Return true when the value of N fits a two's complement word of WIDTH bits,
which holds the integers from -2^(WIDTH-1) to 2^(WIDTH-1)-1.
N may be an integer, negative ones included, or a bit-vector, octet-vector or
hex-string, which are read as non-negative.  WIDTH is a positive integer, and
any other WIDTH signals a TYPE-ERROR.  When it is NIL or left out, it is the
width of N itself: the length of a bit-vector, 8 bits for each octet, 4 bits
for each hexadecimal digit, and whole octets, at least one, for an integer."
  (check-type width (or null (integer 1)))
  (< (min-bit-length n) (or width (%own-width n))))
