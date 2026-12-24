(defsystem "lisptex-fonts"
  :description "TFM, OFM and VF readers with LuaTeX semantics."
  :pathname "src/fonts/"
  :serial t
  :components ((:file "package")
               (:file "scaled")
               (:file "tfm-file")
               (:file "font")
               (:file "load")
               (:file "ligkern")
               (:file "vf")
               (:file "texfont"))
  :in-order-to ((test-op (test-op "lisptex-fonts/tests"))))

(defsystem "lisptex-fonts/tests"
  :depends-on ("lisptex-fonts" "parachute" "check-it")
  :pathname "tests/fonts/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties")
               (:file "validity")
               (:file "vf")
               (:file "oracle")
               (:file "real"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.fonts.tests)))
               (error "lisptex-fonts tests failed"))))
