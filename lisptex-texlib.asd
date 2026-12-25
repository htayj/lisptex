(defsystem "lisptex-texlib"
  :description "LuaTeX's tex, token, callback, status and texio libraries for the lisptex engine."
  :depends-on ("lisptex-engine")
  :pathname "src/texlib/"
  :serial t
  :components ((:static-file "common.lua")
               (:static-file "tex.lua")
               (:static-file "token.lua")
               (:static-file "callback.lua")
               (:static-file "status.lua")
               (:static-file "texio.lua")
               (:static-file "pdf.lua")
               (:static-file "img.lua")
               (:file "package")
               (:file "support")
               (:file "tex")
               (:file "token")
               (:file "callback")
               (:file "status")
               (:file "texio")
               (:file "pdf")
               (:file "img")
               (:file "install"))
  :in-order-to ((test-op (test-op "lisptex-texlib/tests"))))

(defsystem "lisptex-texlib/tests"
  :depends-on ("lisptex-texlib" "lisptex-harness" "parachute" "check-it" (:require "sb-posix"))
  :pathname "tests/texlib/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "generators")
               (:file "keys")
               (:file "pinned")
               (:file "parity"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.texlib.tests)))
               (error "lisptex-texlib tests failed"))))
