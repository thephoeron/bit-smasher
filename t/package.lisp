;;;; t/package.lisp

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(in-package :cl-user)

(defpackage bit-smasher-test
  (:use cl bit-smasher cl-falsify)
  (:documentation "The cl-falsify test suite for BIT-SMASHER.")
  (:export #:all))
