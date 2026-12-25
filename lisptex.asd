(defsystem "lisptex"
  :description "LuaLaTeX-parity TeX engine: umbrella system and command line."
  :version "0.0.1"
  :depends-on ("lisptex-engine" "lisptex-texlib" "lisptex-pdfe" "cffi" (:require "sb-posix")
               (:require "sb-cltl2"))
  :pathname "src/main/"
  :serial t
  :components ((:file "package")
               (:file "options")
               (:file "recorder")
               (:file "libraries")
               (:file "engine")
               (:file "cli")
               (:file "warm"))
  :in-order-to ((test-op (test-op "lisptex/tests"))))

(defsystem "lisptex/tests"
  :depends-on ("lisptex" "lisptex-harness" "parachute" "check-it" (:require "sb-posix"))
  :pathname "tests/main/"
  :serial t
  :components ((:file "package")
               (:file "options")
               (:file "cli")
               (:file "differential"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.main.tests)))
               (error "lisptex tests failed"))))
