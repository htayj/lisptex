(defsystem "lisptex-arith"
  :description "TeX/LuaTeX scaled-point arithmetic"
  :pathname "src/arith/"
  :serial t
  :components ((:file "package")
               (:file "arithmetic")
               (:file "random")
               (:file "expression")
               (:file "dimension")
               (:file "glue"))
  :in-order-to ((test-op (test-op "lisptex-arith/tests"))))

(defsystem "lisptex-arith/tests"
  :depends-on ("lisptex-arith" "parachute" "check-it")
  :pathname "tests/arith/"
  :serial t
  :components ((:file "support")
               (:file "properties")
               (:file "pinned")
               (:file "random")
               (:file "oracle")
               (:file "engine-oracle"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call :parachute :status
                                                   (uiop:symbol-call :parachute :test :lisptex.arith.tests)))
               (error "lisptex-arith tests failed"))))
