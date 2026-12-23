(defsystem "lisptex-eqtb"
  :description "LuaTeX table of equivalents, control-sequence hash and save stack"
  :depends-on ("lisptex-arith")
  :pathname "src/eqtb/"
  :serial t
  :components ((:file "package")
               (:file "codes")
               (:file "operations")
               (:file "host")
               (:file "sparse")
               (:file "table")
               (:file "hash")
               (:file "primitives")
               (:file "show")
               (:file "groups")
               (:file "mag")
               (:file "save")
               (:file "charcodes")
               (:file "init"))
  :in-order-to ((test-op (test-op "lisptex-eqtb/tests"))))

(defsystem "lisptex-eqtb/tests"
  :depends-on ("lisptex-eqtb" "parachute" "check-it")
  :pathname "tests/eqtb/"
  :serial t
  :components ((:file "support")
               (:file "model")
               (:file "properties")
               (:file "pinned")
               (:file "oracle")
               (:file "groups"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call :parachute :status
                                                   (uiop:symbol-call :parachute :test :lisptex.eqtb.tests)))
               (error "lisptex-eqtb tests failed"))))
