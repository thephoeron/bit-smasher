;;;; from-ironclad.lisp

;;;; Adapted from the hex and octet utilities of Ironclad, by Nathan Froyd.
;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

(declaim (inline hex-string-to-byte-array
                 byte-array-to-hex-string
                 octets-to-integer
                 integer-to-octets))

;; since these functions are inlined, optimization settings follows the one in the inlined context

(defun hex-string-to-byte-array (string)
  "Parse STRING, hexadecimal digits, into a fresh octet vector, most
significant octet first.  A string of odd length is read as if it had a
leading 0, so \"abc\" gives #(10 188), the same number as \"0abc\".
Signal a TYPE-ERROR for any character that is not a hexadecimal digit."
  (declare (type string string))
  (let* ((end (length string))
         (odd (logand end 1))
         (length (ash (+ end odd) -1))
         (key (make-array length :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 8) (*)) key))
    (when (= odd 1)
      (setf (aref key 0) (hexchar->int (char string 0))))
    (loop for i from odd below length
          for j from odd by 2
          do (setf (aref key i)
                   (+ (* (hexchar->int (char string j)) 16)
                      (hexchar->int (char string (1+ j))))))
    key))

(defun byte-array-to-hex-string (vector)
  "Return a lowercase string of two hexadecimal digits for each octet of VECTOR."
  (declare (type (vector (unsigned-byte 8)) vector))
  (let* ((length (length vector))
         (hexdigits #.(coerce "0123456789abcdef" 'simple-base-string)))
    (loop with string = (make-string (* length 2) :element-type 'base-char)
       for i from 0 below length
       for j from 0 by 2
       do (let ((byte (aref vector i)))
            (declare (optimize (safety 0)))
            (setf (aref string j)
                  (aref hexdigits (ldb (byte 4 4) byte))
                  (aref string (1+ j))
                  (aref hexdigits (ldb (byte 4 0) byte))))
       finally (return string))))

(defun octets-to-integer (octet-vec)
  "Return the integer whose big-endian octets are OCTET-VEC, which may be
any vector of (UNSIGNED-BYTE 8), simple or not."
  (declare (type (vector (unsigned-byte 8)) octet-vec))
  (let ((sum 0))
    (loop for octet across octet-vec
          do (setf sum (logior (ash sum 8) octet)))
    sum))

(defun integer-to-octets (bignum &aux (n-bits (integer-length bignum)))
  "Return the big-endian octets of the integer BIGNUM, as few as hold it:
#() for 0.  A negative BIGNUM gives the low octets of its two's complement."
  (let* ((n-bytes (ceiling n-bits 8))
         (octet-vec (make-array n-bytes :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 8) (*)) octet-vec))
    (loop for i from (1- n-bytes) downto 0
          for index from 0
          do (setf (aref octet-vec index) (ldb (byte 8 (* i 8)) bignum))
          finally (return octet-vec))))
