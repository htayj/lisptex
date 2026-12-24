(defsystem "lisptex-fontlib"
  :description "LuaTeX's font table and the Lua library font."
  :depends-on ("cffi" "lisptex-fonts" "lisptex-lua" "lisptex-nodes" "lisptex-nodelib" "lisptex-pack"
               "lisptex-math" "lisptex-pdfbackend" "lisptex-pdfpage" "lisptex-shipout")
  :pathname "src/fontlib/"
  :serial t
  :components ((:file "package")
               (:file "names")
               (:file "table")
               (:file "access")
               (:file "load")
               (:file "packets")
               (:file "read")
               (:file "write")
               (:file "vf-table")
               (:file "library")
               (:file "vf-library")
               (:file "uses"))
  :in-order-to ((test-op (test-op "lisptex-fontlib/tests"))))

(defsystem "lisptex-fontlib/tests"
  :depends-on ("lisptex-fontlib" "lisptex-math/tests" "lisptex-pdfbackend/tests"
               "parachute" "check-it" "sb-posix")
  :pathname "tests/fontlib/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "bench")
               (:file "properties")
               (:file "real")
               (:file "unit")
               (:file "virtual"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.fontlib.tests)))
               (error "lisptex-fontlib tests failed"))))
