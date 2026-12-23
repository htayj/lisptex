(defsystem "lisptex-page"
  :description "LuaTeX's page builder: page breaks, insertions, marks, \\vsplit and the output trigger."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-pack")
  :pathname "src/page/"
  :serial t
  :components ((:file "package")
               (:file "host")
               (:file "marks")
               (:file "builder")
               (:file "split")
               (:file "contribute")
               (:file "output"))
  :in-order-to ((test-op (test-op "lisptex-page/tests"))))

(defsystem "lisptex-page/tests"
  :depends-on ("lisptex-page" "lisptex-nodes/tests" "parachute" "check-it")
  :pathname "tests/page/"
  :serial t
  :components ((:file "package")
               (:file "material")
               (:file "model")
               (:file "engine")
               (:file "properties")
               (:file "oracle")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.page.tests)))
               (error "lisptex-page tests failed"))))
