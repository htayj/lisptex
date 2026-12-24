(defsystem "lisptex-pdfe"
  :description "LuaTeX's Lua libraries pdfe and pdfscanner, which read PDF files."
  :depends-on ("lisptex-lua" "lisptex-pdfobj" "lisptex-nodelib")
  :pathname "src/pdfe/"
  :serial t
  :components ((:file "package")
               (:file "library")
               (:file "push")
               (:file "documents")
               (:file "getters")
               (:file "streams")
               (:file "tokens")
               (:file "scanner")
               (:file "install"))
  :in-order-to ((test-op (test-op "lisptex-pdfe/tests"))))

(defsystem "lisptex-pdfe/tests"
  :depends-on ("lisptex-pdfe" "lisptex-pdfbackend/tests" "parachute" "check-it" "sb-posix")
  :pathname "tests/pdfe/"
  :serial t
  :components ((:file "package")
               (:file "bench")
               (:file "corpus")
               (:file "programs")
               (:file "properties"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.pdfe.tests)))
               (error "lisptex-pdfe tests failed"))))
