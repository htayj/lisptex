(defsystem "lisptex-lua"
  :description "CFFI binding to Lua 5.3 for lisptex"
  :version "0.1.0"
  :depends-on ("cffi" (:require "sb-posix"))
  :pathname "src/lua"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "octets")
               (:file "ffi")
               (:file "trampoline")
               (:file "state")
               (:file "stack")
               (:file "registry")
               (:file "callbacks")
               (:file "convert")
               (:file "userdata")
               (:file "eval")
               (:file "library"))
  :in-order-to ((test-op (test-op "lisptex-lua/tests"))))

(defsystem "lisptex-lua/tests"
  :description "Property and unit tests for lisptex-lua"
  :depends-on ("lisptex-lua" "parachute" "check-it")
  :pathname "tests/lua"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties")
               (:file "unit-tests"))
  :perform (test-op (o c)
             (declare (ignore o c))
             (let ((report (uiop:symbol-call :parachute :test :lisptex.lua.tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "lisptex-lua/tests failed")))))
