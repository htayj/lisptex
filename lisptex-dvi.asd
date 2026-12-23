(defsystem "lisptex-dvi"
  :description "DVI writer and interpreter."
  :pathname "src/dvi/"
  :serial t
  :components ((:file "package")
               (:file "model")
               (:file "writer")
               (:file "parser"))
  :in-order-to ((test-op (test-op "lisptex-dvi/tests"))))

(defsystem "lisptex-dvi/tests"
  :depends-on ("lisptex-dvi" "parachute" "check-it")
  :pathname "tests/dvi/"
  :serial t
  :components ((:file "package")
               (:file "properties")
               (:file "movement")
               (:file "reference"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.dvi.tests)))
               (error "lisptex-dvi tests failed"))))
