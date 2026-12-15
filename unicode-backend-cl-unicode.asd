(defsystem "unicode-backend-cl-unicode"
  :version "0.2.5"
  :description "unicode-protocol backend over cl-unicode (properties, normalize, case, IDNA)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("unicode-protocol" (:version "cl-unicode" "0.3.1"))

  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "util")
               (:file "backend")
               (:file "properties")
               (:file "normalize")
               (:file "words")
               (:file "case")
               (:file "idna"))
  :in-order-to ((test-op (test-op "unicode-backend-cl-unicode/tests"))))

(defsystem "unicode-backend-cl-unicode/tests"
  :depends-on ("unicode-backend-cl-unicode" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:static-file "fixtures/titlecase-icu.sexp")
               (:static-file "fixtures/case-icu.sexp")
               (:static-file "fixtures/property-icu.sexp"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
