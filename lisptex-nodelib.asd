(defsystem "lisptex-nodelib"
  :description "LuaTeX's node and node.direct Lua libraries."
  :depends-on ("cffi" "lisptex-nodes" "lisptex-tokens" "lisptex-lua" "lisptex-pack"
               "lisptex-shape" "lisptex-linebreak")
  :pathname "src/nodelib/"
  :serial t
  :components ((:file "package")
               (:file "library")
               (:file "numbers")
               (:file "stack")
               (:file "data")
               (:file "fields")
               (:file "define")
               (:file "types")
               (:file "accessors")
               (:file "lists")
               (:file "attributes")
               (:file "properties")
               (:file "engine")
               (:file "wiring")
               (:file "install"))
  :in-order-to ((test-op (test-op "lisptex-nodelib/tests"))))

(defsystem "lisptex-nodelib/tests"
  :depends-on ("lisptex-nodelib" "parachute" "check-it" "sb-posix")
  :pathname "tests/nodelib/"
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "bench")
               (:file "generators")
               (:file "properties")
               (:file "keys")
               (:file "traceback")
               (:file "tables")
               (:file "unit"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.nodelib.tests)))
               (error "lisptex-nodelib tests failed"))))
