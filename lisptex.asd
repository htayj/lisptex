(defsystem "lisptex"
  :description "LuaLaTeX-parity TeX engine: umbrella system and command line."
  :version "0.0.1"
  :depends-on ("lisptex-engine" "lisptex-texlib" "lisptex-pdfe")
  :pathname "src/main/"
  :serial t
  :components ((:file "package")
               (:file "options")
               (:file "libraries")
               (:file "engine")
               (:file "cli"))
  :in-order-to ((test-op (test-op "lisptex/tests"))))

(defsystem "lisptex/tests"
  :depends-on ("lisptex" "parachute" "check-it" (:require "sb-posix"))
  :pathname "tests/main/"
  :serial t
  :components ((:file "package")
               (:file "options")
               (:file "cli"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.main.tests)))
               (error "lisptex tests failed"))))
