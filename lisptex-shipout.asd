(defsystem "lisptex-shipout"
  :description "LuaTeX's ship_out: the box traversal shared by the back ends, and the DVI back end."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-fonts" "lisptex-pack" "lisptex-dvi")
  :pathname "src/shipout/"
  :serial t
  :components ((:file "package")
               (:file "host")
               (:file "backend")
               (:file "geometry")
               (:file "glyphs")
               (:file "lists")
               (:file "ship")
               (:file "dvi"))
  :in-order-to ((test-op (test-op "lisptex-shipout/tests"))))

(defsystem "lisptex-shipout/tests"
  :depends-on ("lisptex-shipout" "lisptex-nodes/tests" "parachute" "check-it")
  :pathname "tests/shipout/"
  :serial t
  :components ((:file "package")
               (:file "material")
               (:file "model")
               (:file "properties")
               (:file "oracle")
               (:file "pinned"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.shipout.tests)))
               (error "lisptex-shipout tests failed"))))
