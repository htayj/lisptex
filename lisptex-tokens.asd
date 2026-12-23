(asdf:defsystem "lisptex-tokens"
  :description "LuaTeX input side: tokens, catcode tables, line reading, tokenizer, input stack."
  :pathname "src/tokens/"
  :serial t
  :components ((:file "package")
               (:file "utf8")
               (:file "token")
               (:file "catcodes")
               (:file "env")
               (:file "lines")
               (:file "input")
               (:file "print"))
  :in-order-to ((asdf:test-op (asdf:test-op "lisptex-tokens/tests"))))

(asdf:defsystem "lisptex-tokens/tests"
  :depends-on ("lisptex-tokens" "parachute" "check-it")
  :pathname "tests/tokens/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "model")
               (:file "catcode-tests")
               (:file "line-tests")
               (:file "tokenizer-tests")
               (:file "stack-tests")
               (:file "print-tests")
               (:file "oracle-tests"))
  :perform (asdf:test-op (op c)
             (unless (eq :passed
                         (uiop:symbol-call
                          :parachute :status
                          (uiop:symbol-call :parachute :test :lisptex.tokens.tests)))
               (error "lisptex-tokens tests failed"))))
