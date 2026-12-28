;;;; conversion.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

;; open coding allows SBCL to remove unsatisfiable branches; Also detects type mismatch in compile time
(declaim (inline hex<- octets<- int<- bits<-
                 hex->bits
                 hex->octets
                 octets->hex
                 octets->bits
                 int->hex
                 int->bits
                 bits->hex
                 bits->int
                 bits->octets))

(defun hex->bits (x)
  "Return the bit-vector for hexadecimal string X, four bits per digit."
  (declare (type string x))
  (let ((result (make-array (* 4 (length x)) :element-type 'bit)))
    (declare (type simple-bit-vector result))
    (loop for c across x
          for i from 0 by 4
          for bv = (hex-to-bit-lookup/unsafe c)
          do
       (locally
           (declare (optimize (safety 0)))
         (replace result bv :start1 i)))
    result))

(defun hex->octets (x)
  "Return the octet-vector for hexadecimal string X."
  (hex-string-to-byte-array x))

(defun hex->int (x)
  "Return the integer value for hexadecimal string X."
  (octets->int (hex->octets x)))

(defun octets->hex (o)
  "Return the hexadecimal string for octet-vector O."
  (byte-array-to-hex-string o))

(defun octets->int (o)
  "Return the integer value for octet-vector O."
  (octets-to-integer o))

(defun octets->bits (o)
  "Return the bit-vector for octet-vector O."
  (hex->bits (octets->hex o)))

(defun int->octets (n)
  "Return the octet-vector for integer N."
  (integer-to-octets n))

(defun int->hex (n)
  "Return the hexadecimal string for integer N."
  (octets->hex (int->octets n)))

(defun int->bits (n)
  "Return the bit-vector for integer N."
  (hex->bits (int->hex n)))

(defun bits->hex (data)
  "Return the hexadecimal string for bit-vector DATA."
  (format nil "~X" (bit-vector-integer-value-and-place data)))

(defun bits->int (data)
  "Return the integer value for bit-vector DATA."
  (bit-vector-integer-value-and-place data))

(defun bits->octets (data)
  "Return the octet-vector for bit-vector DATA."
  (integer-to-octets (bits->int data)))

;;;; generalized

(defun hex<- (data)
  "Return the hexadecimal string for DATA: a non-negative integer, bit-vector,
octet-vector or hexadecimal string (returned as it is, once checked).
Signal a TYPE-ERROR for a string with a character that is not a hexadecimal
digit."
  (etypecase data
    ((integer 0 0) "00")
    (integer    (int->hex data))
    (bit-vector (bits->hex data))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (octets->hex data))
    (string
     (%check-hex-string data))))

(defun octets<- (data)
  "Return the octet-vector for DATA: a non-negative integer, bit-vector,
octet-vector (returned as it is) or hexadecimal string."
  (etypecase data
    ((integer 0 0)
     (hex->octets "00"))
    (integer
     (int->octets data))
    (bit-vector
     (bits->octets data))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     data)
    (string
     (hex->octets data))))

(defun int<- (data)
  "Return the integer value of DATA: an integer (returned as it is),
bit-vector, octet-vector or hexadecimal string."
  (etypecase data
    (integer
     data)
    (bit-vector
     (bits->int data))
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (octets->int data))
    (string
     (hex->int data))))

(defun bits<- (data)
  "Return the bit-vector for DATA: a non-negative integer, bit-vector
(returned as it is), octet-vector or hexadecimal string."
  (etypecase data
    ((integer 0 0)
     (hex->bits "00"))
    (integer
     (int->bits data))
    (bit-vector
     data)
    ((or (vector (unsigned-byte 8))
         (simple-array (unsigned-byte 8) (*)))
     (octets->bits data))
    (string
     (hex->bits data))))

