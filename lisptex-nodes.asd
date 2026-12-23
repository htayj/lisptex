(defsystem "lisptex-nodes"
  :description "LuaTeX's node model: types, attribute lists, copying, flushing and box display."
  :depends-on ("lisptex-arith")
  :pathname "src/nodes/"
  :serial t
  :components ((:file "package")
               (:file "types")
               (:file "model")
               (:file "attributes")
               (:file "memory")
               (:file "fields")
               (:file "printer")
               (:file "show")
               (:file "show-math")
               (:file "show-whatsit"))
  :in-order-to ((test-op (test-op "lisptex-nodes/tests"))))

(defsystem "lisptex-nodes/tests"
  :depends-on ("lisptex-nodes" "parachute" "check-it")
  :pathname "tests/nodes/"
  :serial t
  :components ((:file "package")
               (:file "luatex")
               (:file "log")
               (:file "trees")
               (:file "tables")
               (:file "show")
               (:file "attributes")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.nodes.tests)))
               (error "lisptex-nodes tests failed"))))
