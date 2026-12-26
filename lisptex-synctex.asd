(defsystem "lisptex-synctex"
  :description "LuaTeX's SyncTeX writer, file tagger and node synchronization state."
  :depends-on ("lisptex-nodes" "cffi" (:require "sb-posix"))
  :pathname "src/synctex/"
  :serial t
  :components ((:file "package")
               (:file "gzip")
               (:file "context")
               (:file "records"))
  :in-order-to ((test-op (test-op "lisptex-synctex/tests"))))

(defsystem "lisptex-synctex/tests"
  :depends-on ("lisptex-synctex" "parachute" "check-it" (:require "sb-posix"))
  :pathname "tests/synctex/"
  :serial t
  :components ((:file "package")
               (:file "unit"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.synctex.tests)))
               (error "lisptex-synctex tests failed"))))
