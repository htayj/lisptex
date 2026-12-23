(defsystem "lisptex-pack"
  :description "LuaTeX's packaging of node lists into boxes."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-fonts")
  :pathname "src/pack/"
  :serial t
  :components ((:file "package")
               (:file "fonts")
               (:file "packer")
               (:file "extent")
               (:file "expansion")
               (:file "report")
               (:file "hpack")
               (:file "sizes")
               (:file "vpack")
               (:file "finish"))
  :in-order-to ((test-op (test-op "lisptex-pack/tests"))))

(defsystem "lisptex-pack/tests"
  :depends-on ("lisptex-pack" "lisptex-nodes/tests" "parachute" "check-it")
  :pathname "tests/pack/"
  :serial t
  :components ((:file "package")
               (:file "lists")
               (:file "reference")
               (:file "properties")
               (:file "engine")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pack.tests)))
               (error "lisptex-pack tests failed"))))
