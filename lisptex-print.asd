(asdf:defsystem "lisptex-print"
  :description "LuaTeX's output and error layer: selectors, line breaking, diagnostics, error recovery, write files."
  :depends-on ("lisptex-arith" "lisptex-tokens" "lisptex-eqtb")
  :pathname "src/print/"
  :serial t
  :components ((:file "package")
               (:file "host")
               (:file "printer")
               (:file "chars")
               (:file "numbers")
               (:file "tokens")
               (:file "context")
               (:file "errors")
               (:file "files")
               (:file "commands")
               (:file "adapters"))
  :in-order-to ((asdf:test-op (asdf:test-op "lisptex-print/tests"))))

(asdf:defsystem "lisptex-print/tests"
  :depends-on ("lisptex-print" "lisptex-harness" "parachute" "check-it")
  :pathname "tests/print/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "line-tests")
               (:file "number-tests")
               (:file "context-tests")
               (:file "error-tests")
               (:file "file-tests")
               (:file "adapter-tests")
               (:file "oracle-tests"))
  :perform (asdf:test-op (op c)
             (unless (eq :passed
                         (uiop:symbol-call
                          :parachute :status
                          (uiop:symbol-call :parachute :test :lisptex.print.tests)))
               (error "lisptex-print tests failed"))))
