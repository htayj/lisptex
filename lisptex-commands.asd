(defsystem "lisptex-commands"
  :description "LuaTeX command codes, primitives and their printed meanings"
  :depends-on ("lisptex-eqtb")
  :pathname "src/commands/"
  :serial t
  :components ((:file "package")
               (:file "table")
               (:file "commands"))
  :in-order-to ((test-op (test-op "lisptex-commands/tests"))))

(defsystem "lisptex-commands/tests"
  :depends-on ("lisptex-commands" "parachute" "check-it")
  :pathname "tests/commands/"
  :serial t
  :components ((:file "support")
               (:file "properties")
               (:file "oracle"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call :parachute :status
                                                   (uiop:symbol-call :parachute :test :lisptex.commands.tests)))
               (error "lisptex-commands tests failed"))))
