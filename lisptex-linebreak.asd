(defsystem "lisptex-linebreak"
  :description "LuaTeX's paragraph builder: optimal line breaking and line assembly."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-pack")
  :pathname "src/linebreak/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "parameters")
               (:file "builder")
               (:file "protrusion")
               (:file "state")
               (:file "trace")
               (:file "break")
               (:file "post"))
  :in-order-to ((test-op (test-op "lisptex-linebreak/tests"))))

(defsystem "lisptex-linebreak/tests"
  :depends-on ("lisptex-linebreak" "lisptex-fonts" "lisptex-pack" "parachute" "check-it")
  :pathname "tests/linebreak/"
  :serial t
  :components ((:file "package")
               (:file "paragraphs")
               (:file "model")
               (:file "properties")
               (:file "oracle")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.linebreak.tests)))
               (error "lisptex-linebreak tests failed"))))
