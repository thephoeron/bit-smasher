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
  "Return the bit-vector for hexadecimal string X, four bits per digit, so a
string of odd length does not give whole octets.  Signal a TYPE-ERROR for a
character that is not a hexadecimal digit."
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
  "Return the octet-vector for hexadecimal string X, one octet for each two
digits.  A string of odd length is read as if it had a leading 0.  Signal a
TYPE-ERROR for a character that is not a hexadecimal digit."
  (hex-string-to-byte-array x))

(defun hex->int (x)
  "Return the integer value for hexadecimal string X, 0 when it is empty.  Signal
a TYPE-ERROR for a character that is not a hexadecimal digit."
  (octets->int (hex->octets x)))

(defun octets->hex (octets)
  "Return the hexadecimal string for octet-vector OCTETS: two lowercase digits
for each octet."
  (byte-array-to-hex-string octets))

(defun octets->int (octets)
  "Return the integer value for octet-vector OCTETS, most significant octet
first."
  (octets-to-integer octets))

(defun octets->bits (octets)
  "Return the bit-vector for octet-vector OCTETS, eight bits for each octet."
  (hex->bits (octets->hex octets)))

(defun int->octets (n)
  "Return the octet-vector for non-negative integer N, most significant octet
first: as few octets as hold N, and none for 0."
  (integer-to-octets n))

(defun int->hex (n)
  "Return the hexadecimal string for non-negative integer N: two lowercase digits
for each of the octets that hold N, and the empty string for 0."
  (octets->hex (int->octets n)))

(defun int->bits (n)
  "Return the bit-vector for non-negative integer N: eight bits for each of the
octets that hold N, and an empty bit-vector for 0."
  (hex->bits (int->hex n)))

(defun bits->hex (data)
  "Return the hexadecimal string for the value of bit-vector DATA: uppercase
digits with no leading zeros, or \"0\"."
  (format nil "~X" (bit-vector-integer-value-and-place data)))

(defun bits->int (data)
  "Return the integer value for bit-vector DATA, most significant bit first, as
the primary value, and the number of bits in DATA as the secondary value."
  (bit-vector-integer-value-and-place data))

(defun bits->octets (data)
  "Return the octet-vector for the value of bit-vector DATA: as few octets as
hold it, without leading zeros, and none when every bit is 0."
  (integer-to-octets (bits->int data)))

;;;; generalized

(defun hex<- (data)
  "Return the hexadecimal string for DATA: a non-negative integer, bit-vector,
octet-vector or hexadecimal string (returned as it is, once checked).
An integer or octet-vector gives two lowercase digits for each octet, \"00\"
for the integer 0; a bit-vector gives uppercase digits with no leading zeros.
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
octet-vector (returned as it is) or hexadecimal string.
An integer or bit-vector gives as few octets as hold its value: one for the
integer 0, but none for a bit-vector of zeros.  A string gives one octet for
each two digits, as HEX->OCTETS does."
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
bit-vector, octet-vector or hexadecimal string.
For a bit-vector, also return the number of bits in it as the secondary value."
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
(returned as it is), octet-vector or hexadecimal string.
An integer gives as few whole octets as hold it, one for 0; an octet-vector
gives eight bits for each octet, and a string four bits for each digit."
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

;;;; octal strings

(defun octal->int (octal)
  "Return the integer value for octal string OCTAL, 0 when it is empty.  Signal a
TYPE-ERROR for a character that is not an octal digit, spaces and signs included."
  (declare (type string octal))
  (let ((value 0))
    (loop for char across octal
          do (setf value (logior (ash value 3) (%octalchar->int char))))
    value))

(defun octal->bits (octal)
  "Return the bit-vector for octal string OCTAL, three bits per digit, leading
zeros included, so its length is not always a multiple of 8.  Signal a
TYPE-ERROR for a character that is not an octal digit."
  (declare (type string octal))
  (let ((result (make-array (* 3 (length octal)) :element-type 'bit)))
    (loop for char across octal
          for start from 0 by 3
          for digit = (%octalchar->int char)
          do (loop for position from 2 downto 0
                   for index from start
                   do (setf (aref result index) (ldb (byte 1 position) digit))))
    result))

(defun octal->octets (octal)
  "Return the octet-vector for the value of octal string OCTAL: as few octets as
hold it, without leading zeros, and none for 0.  Signal a TYPE-ERROR for a
character that is not an octal digit."
  (int->octets (octal->int octal)))

(defun octal->hex (octal)
  "Return the hexadecimal string for the value of octal string OCTAL: two
lowercase digits for each of the octets that hold it, and \"00\" for 0.  Signal a
TYPE-ERROR for a character that is not an octal digit."
  (hex<- (octal->int octal)))

(defun int->octal (n)
  "Return the octal string for non-negative integer N: its digits with no leading
zeros, or \"0\"."
  (declare (type integer n))
  (format nil "~O" n))

(defun bits->octal (data)
  "Return the octal string for the value of bit-vector DATA: its digits with no
leading zeros, or \"0\"."
  (int->octal (bits->int data)))

(defun octets->octal (octets)
  "Return the octal string for the value of octet-vector OCTETS: its digits with
no leading zeros, or \"0\"."
  (int->octal (octets->int octets)))

(defun hex->octal (x)
  "Return the octal string for the value of hexadecimal string X: its digits with
no leading zeros, or \"0\".  Signal a TYPE-ERROR for a character that is not a
hexadecimal digit."
  (int->octal (hex->int x)))

(defun octal<- (data)
  "Return the octal string for DATA: a non-negative integer, bit-vector,
octet-vector or hexadecimal string.  Its digits have no leading zeros, and 0
gives \"0\".  A string is always read as hexadecimal, as in the other general
functions: an octal string is converted with OCTAL->INT and its relatives."
  (int->octal (int<- data)))
