(defsystem "unicode-backend-cl-unicode"
  :version "0.6.2"
  :description "unicode-protocol backend over cl-unicode (properties, normalize, case, IDNA)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "unicode-protocol" "0.2.1")
               (:version "cl-unicode" "0.3.5")
               ;; UTS #46 (IdnaTestV2.txt 18.0.0 conformant)
               (:version "cl-idna" "0.2.0"))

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
  :depends-on ("unicode-backend-cl-unicode" "unicode-protocol/conformance" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "conformance")
               (:file "backend-test")
               (:static-file "fixtures/titlecase-icu.sexp")
               (:static-file "fixtures/case-icu.sexp")
               (:static-file "fixtures/property-icu.sexp")
               (:static-file "fixtures/simple-case-ucd.sexp")
               (:static-file "fixtures/IdnaTestV2-18.0.0.txt"))
  :perform (test-op (o c)
                    (unless (symbol-call :unicode-backend-cl-unicode/tests :run-conformance)
                      (error "unicode-protocol/conformance failed for unicode-backend-cl-unicode"))
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
