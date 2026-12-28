;;;; src/packages.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :cl-user)

(defpackage #:bit-smasher
  (:nicknames #:bitsmash)
  (:use :cl)
  (:documentation "Conversions between bit-vectors, octet-vectors, hexadecimal
strings and non-negative integers, and between each of them and octal strings.
Arithmetic on any mix of the first four, and measures of the bits and bytes that
a value needs.")
  (:export #:hex<- #:hex->bits #:hex->octets #:hex->int
           #:octets<- #:octets->hex #:octets->bits #:octets->int
           #:int<- #:int->hex #:int->octets #:int->bits
           #:bits<- #:bits->hex #:bits->octets #:bits->int
           #:octal<- #:octal->bits #:octal->octets #:octal->int #:octal->hex
           #:int->octal #:bits->octal #:octets->octal #:hex->octal
           #:bit-sum #:bit+
           #:bit-difference #:bit-
           #:bit-product #:bit*
           #:bit-quotient #:bit/
           #:bit-floor #:bit-ceiling
           #:<< #:lshift
           #:>> #:rshift
           #:byte-length #:wide-bit-length #:min-bit-length
           #:twos-complement-p))
