(defsystem "lisptex-pdffont-sfnt"
  :description "TrueType and CFF/OpenType SFNT parsing, subsetting, ToUnicode CMap, and PDF font embedding."
  :depends-on ("lisptex-pdfobj")
  :pathname "src/pdffont-sfnt/"
  :serial t
  :components ((:file "package")
               (:file "sfnt")
               (:file "tt-tables")
               (:file "tt-glyf")
               (:file "tt-simple")
               (:file "cff")
               (:file "tounicode")
               (:file "pdf-embed"))
  :in-order-to ((test-op (test-op "lisptex-pdffont-sfnt/tests"))))

(defsystem "lisptex-pdffont-sfnt/tests"
  :depends-on ("lisptex-pdffont-sfnt" "lisptex-pdfobj" "parachute" "check-it")
  :pathname "tests/pdffont-sfnt/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdffont-sfnt.tests)))
               (error "lisptex-pdffont-sfnt tests failed"))))
