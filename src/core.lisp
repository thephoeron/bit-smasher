;;;; core.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher)

(declaim (type (simple-array (simple-bit-vector 4) (16)) *bit-map*))
(defvar *bit-map* #(#*0000
                    #*0001
                    #*0010
                    #*0011
                    #*0100
                    #*0101
                    #*0110
                    #*0111
                    #*1000
                    #*1001
                    #*1010
                    #*1011
                    #*1100
                    #*1101
                    #*1110
                    #*1111)
  "The 4-bit vector for each hexadecimal digit, indexed by the digit's value.
Its elements are literal and shared, so nothing may modify them.")

(deftype hex-char ()
  "A character that is a hexadecimal digit, in either case."
  `(member #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9
           #\a #\b #\c #\d #\e #\f
           #\A #\B #\C #\D #\E #\F))

(declaim (ftype (function (t) nil) invalid-hex-char))
(defun invalid-hex-char (datum)
  "Signal a TYPE-ERROR for DATUM, which is not a hexadecimal digit character."
  (error 'type-error :datum datum :expected-type 'hex-char))

(declaim (ftype (function (t) (integer 0 15)) hexchar->int)
         (inline hexchar->int))
(defun hexchar->int (char)
  "Return the value, 0 to 15, of the hexadecimal digit CHAR.
Signal a TYPE-ERROR when CHAR is not one of 0-9, a-f or A-F.

The check is explicit, not left to a type declaration, so that it holds
whatever the caller's SAFETY: callers index *BIT-MAP* and build octets
with the result, and an unchecked character read past the end of
*BIT-MAP* on implementations that honour (SAFETY 0)."
  (if (characterp char)
      (cond ((char<= #\0 char #\9) (- (char-code char) #.(char-code #\0)))
            ((char<= #\a char #\f) (- (char-code char) #.(- (char-code #\a) 10)))
            ((char<= #\A char #\F) (- (char-code char) #.(- (char-code #\A) 10)))
            (t (invalid-hex-char char)))
      (invalid-hex-char char)))

(declaim (ftype (function (t) (simple-bit-vector 4)) hex-to-bit-lookup/unsafe))
(defun hex-to-bit-lookup/unsafe (char)
  "Return the bit vector for the hexadecimal digit CHAR from *BIT-MAP* itself,
not a copy: callers must not modify it."
  (declare (optimize (speed 2)))
  (aref *bit-map* (hexchar->int char)))

(defun hex-to-bit-lookup (char)
  "Return a fresh bit vector for the hexadecimal digit CHAR."
  (declare (optimize (speed 2)))
  (copy-seq (hex-to-bit-lookup/unsafe char)))

(defun %check-hex-string (string)
  "Return STRING itself, or signal a TYPE-ERROR when it holds a character
that is not a hexadecimal digit."
  (declare (type string string))
  (loop for char across string
        do (hexchar->int char))
  string)

(deftype octal-char ()
  "A character that is an octal digit."
  '(member #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7))

(declaim (ftype (function (t) (integer 0 7)) %octalchar->int))
(defun %octalchar->int (char)
  "Return the value, 0 to 7, of the octal digit CHAR.
Signal a TYPE-ERROR when CHAR is not one of 0-7, whatever the caller's SAFETY."
  (if (and (characterp char) (char<= #\0 char #\7))
      (- (char-code char) #.(char-code #\0))
      (error 'type-error :datum char :expected-type 'octal-char)))
