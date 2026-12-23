(defsystem "lisptex-pdffont-t1"
  :description "Type 1 font map, encoding and subset embedding with LuaTeX's output layout."
  :depends-on ("lisptex-pdfobj")
  :pathname "src/pdffont-t1/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "scan")
               (:file "map")
               (:file "encoding")
               (:file "descriptor")
               (:file "reader")
               (:file "charstring")
               (:file "embed"))
  :in-order-to ((test-op (test-op "lisptex-pdffont-t1/tests"))))

(defsystem "lisptex-pdffont-t1/tests"
  :depends-on ("lisptex-pdffont-t1" "lisptex-fonts" "parachute" "check-it")
  :pathname "tests/pdffont-t1/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "type1-reader")
               (:file "generators")
               (:file "properties")
               (:file "map")
               (:file "pinned")
               (:file "oracle"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdffont-t1.tests)))
               (error "lisptex-pdffont-t1 tests failed"))))
