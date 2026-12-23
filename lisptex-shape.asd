(defsystem "lisptex-shape"
  :description "LuaTeX's node list passes before line breaking: hyphenation, ligatures, kerns."
  :depends-on ("lisptex-nodes" "lisptex-fonts" "lisptex-hyph")
  :pathname "src/shape/"
  :serial t
  :components ((:file "package")
               (:file "shaper")
               (:file "hyphenation")
               (:file "ligatures")
               (:file "kerns")
               (:file "passes"))
  :in-order-to ((test-op (test-op "lisptex-shape/tests"))))

(defsystem "lisptex-shape/tests"
  :depends-on ("lisptex-shape" "lisptex-nodes/tests" "parachute" "check-it")
  :pathname "tests/shape/"
  :serial t
  :components ((:file "package")
               (:file "fonts")
               (:file "cases")
               (:file "dump")
               (:file "oracle")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.shape.tests)))
               (error "lisptex-shape tests failed"))))
