(defsystem "lisptex-engine"
  :description "LuaTeX macro processor: expansion, conditionals, scanning, assignments, main control."
  :depends-on ("lisptex-arith" "lisptex-tokens" "lisptex-eqtb" "lisptex-commands" "lisptex-print")
  :pathname "src/engine/"
  :serial t
  :components ((:file "package")
               (:file "state")
               (:file "print")
               (:file "errors")
               (:file "input")
               (:file "scan")
               (:file "expand")
               (:file "convert")
               (:file "cond")
               (:file "assign")
               (:file "io")
               (:file "main"))
  :in-order-to ((test-op (test-op "lisptex-engine/tests"))))

(defsystem "lisptex-engine/tests"
  :depends-on ("lisptex-engine" "lisptex-harness" "parachute" "check-it" (:require "sb-posix"))
  :pathname "tests/engine/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "generators")
               (:file "unit")
               (:file "pinned")
               (:file "parity"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.engine.tests)))
               (error "lisptex-engine tests failed"))))
