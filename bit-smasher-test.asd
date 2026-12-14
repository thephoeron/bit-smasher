;;;; file: bit-smasher-test.asd

;;;; Copyright (c) 2014--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; See LICENSE for additional information.

(defsystem bit-smasher-test
  :description "The cl-falsify test suite for BIT-SMASHER."
  :author "\"the Phoeron\" Colin J.E. Lupton"
  :mailto "thephoeron@protonmail.com"
  :homepage "https://thephoeron.common-lisp.dev/bit-smasher/"
  :source-control (:git "https://gitlab.common-lisp.net/thephoeron/bit-smasher/")
  :bug-tracker "https://gitlab.common-lisp.net/thephoeron/bit-smasher/-/issues/"
  :version (:read-file-form "VERSION")
  :license "MIT"
  :depends-on (bit-smasher
               cl-falsify)
  :serial t
  :components ((:module "t"
                :serial t
                :components ((:file "package")
                             (:file "suite")
                             (:file "conversion")
                             (:file "arithmetic")
                             (:file "measurement")
                             (:file "hardening"))))
  :perform (test-op (op c)
             (uiop:symbol-call :cl-falsify :test-system "BIT-SMASHER-TEST:ALL")))
