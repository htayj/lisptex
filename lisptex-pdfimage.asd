(defsystem "lisptex-pdfimage"
  :description "PDF image inclusion (PNG, JPEG, JPEG 2000, JBIG2, PDF/EPDF) and LuaTeX img library state."
  :depends-on ("lisptex-pdfobj")
  :pathname "src/pdfimage/"
  :serial t
  :components ((:file "package")
               (:file "binary")
               (:file "image")
               (:file "png")
               (:file "jpeg")
               (:file "jp2")
               (:file "jbig2")
               (:file "epdf")
               (:file "dispatch"))
  :in-order-to ((test-op (test-op "lisptex-pdfimage/tests"))))

(defsystem "lisptex-pdfimage/tests"
  :depends-on ("lisptex-pdfimage" "lisptex-pdfobj" "parachute" "check-it")
  :pathname "tests/pdfimage/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdfimage.tests)))
               (error "lisptex-pdfimage tests failed"))))
