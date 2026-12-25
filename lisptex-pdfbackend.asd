(defsystem "lisptex-pdfbackend"
  :description "LuaTeX's PDF back end: the document around the pages, fonts, images and annotations."
  :depends-on ("lisptex-arith" "lisptex-nodes" "lisptex-fonts" "lisptex-pack" "lisptex-shipout"
               "lisptex-pdfobj" "lisptex-pdfpage" "lisptex-pdffont-t1" "lisptex-pdffont-sfnt"
               "lisptex-pdfimage")
  :pathname "src/pdfbackend/"
  :serial t
  :components ((:file "package")
               (:file "host")
               (:file "document")
               (:file "resources")
               (:file "foreign")
               (:file "page-tree")
               (:file "backend")
               (:file "actions")
               (:file "marks")
               (:file "links")
               (:file "threads")
               (:file "outlines")
               (:file "names")
               (:file "objects")
               (:file "forms")
               (:file "images")
               (:file "fonts")
               (:file "wide-fonts")
               (:file "type3")
               (:file "pages")
               (:file "place")
               (:file "finish"))
  :in-order-to ((test-op (test-op "lisptex-pdfbackend/tests"))))

(defsystem "lisptex-pdfbackend/tests"
  :depends-on ("lisptex-pdfbackend" "lisptex-shipout/tests"
               "lisptex-pdfimage/tests" "lisptex-fontlib" "parachute" "check-it")
  :pathname "tests/pdfbackend/"
  :serial t
  :components ((:file "package")
               (:file "document")
               (:file "material")
               (:file "parser")
               (:file "images")
               (:file "oracle")
               (:file "properties")
               (:file "examples")
               (:file "fonts")
               (:file "packets"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdfbackend.tests)))
               (error "lisptex-pdfbackend tests failed"))))
