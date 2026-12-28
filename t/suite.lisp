;;;; t/suite.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :bit-smasher-test)

;;; The cl-falsify suites for BIT-SMASHER.  Run them with
;;; (asdf:test-system :bit-smasher), or (cl-falsify:run 'bit-smasher-test:all).

(defsuite all :documentation "Every test of BIT-SMASHER.")
(defsuite conversion :parent all :documentation "Conversions between integers, bit-vectors, octet-vectors and hex strings.")
(defsuite arithmetic :parent all :documentation "Arithmetic and shifts on bit-vectors.")
(defsuite measurement :parent all :documentation "BYTE-LENGTH, WIDE-BIT-LENGTH, MIN-BIT-LENGTH and TWOS-COMPLEMENT-P.")
(defsuite hardening :parent all :documentation "Bad input, odd-length hex strings, non-simple vectors and shared state.")

(defparameter +max-bits+ 256
  "The widest integer, in bits, that the property tests draw.")

(defun sized-naturals ()
  "A generator of non-negative integers of every width from 0 to +MAX-BITS+ bits,
so that small numbers are drawn about as often as large ones."
  (let ((sizes (integers 0 +max-bits+))
        (raw (integers 0 (1- (expt 2 +max-bits+)))))
    (make-generator (lambda (prng) (ldb (byte (draw sizes prng) 0) (draw raw prng)))
                    "naturals of 0 to 256 bits")))

(defun bits-from-list (list)
  "A simple bit-vector holding the bits in LIST, in order."
  (make-array (length list) :element-type 'bit :initial-contents list))

(defun reference-bits->int (bits)
  "The value of BITS, most significant first, worked out with PARSE-INTEGER."
  (if (zerop (length bits))
      0
      (parse-integer (map 'string (lambda (b) (if (= b 1) #\1 #\0)) bits) :radix 2)))

(defun octets (&rest bytes)
  "A simple (UNSIGNED-BYTE 8) vector of BYTES."
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes))

(defun adjustable-octets (&rest bytes)
  "An adjustable, so non-simple, (UNSIGNED-BYTE 8) vector of BYTES."
  (make-array (length bytes) :element-type '(unsigned-byte 8) :initial-contents bytes
                             :adjustable t :fill-pointer t))

(defun adjustable-string (string)
  "An adjustable, so non-simple, copy of STRING."
  (make-array (length string) :element-type 'character :initial-contents string
                              :adjustable t :fill-pointer t))

(defparameter +hex-digits+ "0123456789abcdefABCDEF"
  "Every character that is a hexadecimal digit, in both cases.")

(defparameter +octal-digits+ "01234567"
  "Every character that is an octal digit.")

(defparameter +not-hex-digits+
  (concatenate 'string "ghijklmnopqrstuvwxyzGHIJKLMNOPQRSTUVWXYZ !\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"
               (string (code-char 955)) (string (code-char 8364)))
  "Printable characters that are not hexadecimal digits, two of them outside ASCII.")

(defparameter +not-octal-digits+
  (concatenate 'string "89abcdefABCDEF" +not-hex-digits+)
  "Printable characters that are not octal digits, hexadecimal ones included.")
