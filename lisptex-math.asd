(defsystem "lisptex-math"
  :description "LuaTeX's conversion of math lists to horizontal lists."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-fonts" "lisptex-pack")
  :pathname "src/math/"
  :serial t
  :components ((:file "package")
               (:file "arithmetic")
               (:file "fonts")
               (:file "parameters")
               (:file "state")
               (:file "fixup")
               (:file "boxes")
               (:file "delimiters")
               (:file "spacing")
               (:file "atoms")
               (:file "radicals")
               (:file "accents")
               (:file "fractions")
               (:file "operators")
               (:file "scripts")
               (:file "mlist")
               (:file "surround"))
  :in-order-to ((test-op (test-op "lisptex-math/tests"))))

(defsystem "lisptex-math/tests"
  :depends-on ("lisptex-math" "lisptex-nodes/tests" "parachute" "check-it")
  :pathname "tests/math/"
  :serial t
  :components ((:file "package")
               (:file "opentype") (:file "setup")
               (:file "mlists")
               (:file "reference")
               (:file "properties")
               (:file "formulas")
              
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.math.tests)))
               (error "lisptex-math tests failed"))))
