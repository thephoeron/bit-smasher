;;;; .github/ci/run-tests.lisp

;;;; Load BIT-SMASHER from this checkout through Quicklisp and run its
;;;; cl-falsify suite.  Print BIT-SMASHER-TESTS-PASSED and exit 0 only when
;;;; it passes; exit 1 on any failure, compile warnings included.  The
;;;; workflow looks for the line as well as the exit code, because on ECL
;;;; an internal error can end the run with exit code 0.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(format t "~&IMPLEMENTATION: ~A ~A~%"
        (lisp-implementation-type) (lisp-implementation-version))

(push (uiop:getcwd) asdf:*central-registry*)

(handler-case
    (progn
      (ql:quickload :bit-smasher-test)
      (asdf:test-system :bit-smasher)
      (format t "~&BIT-SMASHER-TESTS-PASSED~%")
      (finish-output)
      (uiop:quit 0))
  (serious-condition (condition)
    (format *error-output* "~&Test run failed: ~A~%" condition)
    (finish-output *error-output*)
    (uiop:quit 1)))
