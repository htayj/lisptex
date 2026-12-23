(defsystem "lisptex-pdfobj"
  :description "Low-level PDF object model, incremental writer, zlib/CFFI, and tolerant parser."
  :depends-on ("cffi")
  :pathname "src/pdfobj/"
  :serial t
  :components ((:file "package")
               (:file "buffer")
               (:file "zlib")
               (:file "md5")
               (:file "numbers")
               (:file "objects")
               (:file "writer")
               (:file "parser"))
  :in-order-to ((test-op (test-op "lisptex-pdfobj/tests"))))

(defsystem "lisptex-pdfobj/tests"
  :depends-on ("lisptex-pdfobj" "parachute" "check-it")
  :pathname "tests/pdfobj/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdfobj.tests)))
               (error "lisptex-pdfobj tests failed"))))
