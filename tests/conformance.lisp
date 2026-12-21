(in-package #:unicode-backend-cl-unicode/tests)

(defun run-conformance ()
  "Run the shared unicode-protocol/conformance suite against this backend."
  (setf unicode-protocol/conformance:*test-backend-maker*
        (lambda () (make-instance 'cl-unicode-backend)))
  (rove:run (asdf:find-system "unicode-protocol/conformance")))
