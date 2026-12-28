;;;; utils.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

;; open coding allows SBCL to remove unsatisfiable branches; Also detects type mismatch in compile time
(declaim (inline byte-length wide-bit-length min-bit-length twos-complement-p))

(defun byte-length (n)
  "Return the number of bytes required to represent an integer, bit-vector, or hex-string value; or the actual length of an octet-vector, N."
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
  "Return the maximum number of bits required to represent an integer, bit-vector, octet-vector, or hex-string value N."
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
  "Return the minimum number of bits required to represent an integer, bit-vector, octet-vector, or hex-string value N."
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
