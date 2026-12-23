(defsystem "lisptex-hyph"
  :description "LuaTeX-parity per-language Liang hyphenation patterns and exceptions."
  :pathname "src/hyph/"
  :serial t
  :components ((:file "package")
               (:file "utf8")
               (:file "patterns")
               (:file "language"))
  :in-order-to ((test-op (test-op "lisptex-hyph/tests"))))

(defsystem "lisptex-hyph/tests"
  :depends-on ("lisptex-hyph" "parachute" "check-it")
  :pathname "tests/hyph/"
  :serial t
  :components ((:file "package")
               (:file "properties")
               (:file "unit")
               (:file "oracle"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.hyph.tests)))
               (error "lisptex-hyph tests failed"))))
