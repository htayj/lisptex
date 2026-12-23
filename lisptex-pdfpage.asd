(defsystem "lisptex-pdfpage"
  :description "PDF page content streams, positioned as LuaTeX positions them."
  :depends-on ("lisptex-arith" "lisptex-pdfobj")
  :pathname "src/pdfpage/"
  :serial t
  :components ((:file "package")
               (:file "model")
               (:file "writer")
               (:file "position")
               (:file "matrix")
               (:file "literal")
               (:file "text")
               (:file "graphics")
               (:file "color")
               (:file "page"))
  :in-order-to ((test-op (test-op "lisptex-pdfpage/tests"))))

(defsystem "lisptex-pdfpage/tests"
  :depends-on ("lisptex-pdfpage" "lisptex-pdfobj" "parachute" "check-it")
  :pathname "tests/pdfpage/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "reference")
               (:file "properties")
               (:file "examples"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdfpage.tests)))
               (error "lisptex-pdfpage tests failed"))))
