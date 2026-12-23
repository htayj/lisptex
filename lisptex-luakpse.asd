(defsystem "lisptex-luakpse"
  :description "LuaTeX's kpse and lang Lua libraries and kpse package searchers"
  :version "0.1.0"
  :depends-on ("lisptex-lua" "lisptex-lualibs" "lisptex-kpse" "lisptex-hyph")
  :pathname "src/luakpse"
  :serial t
  :components ((:file "package")
               (:static-file "kpse.lua")
               (:static-file "lang.lua")
               (:file "support")
               (:file "kpse")
               (:file "lang"))
  :in-order-to ((test-op (test-op "lisptex-luakpse/tests"))))

(defsystem "lisptex-luakpse/tests"
  :description "Oracle properties for lisptex-luakpse against texlua and luatex"
  :depends-on ("lisptex-luakpse" "parachute" "check-it" (:feature :sbcl "sb-posix"))
  :pathname "tests/luakpse"
  :serial t
  :components ((:file "package")
               (:file "oracle")
               (:file "kpse")
               (:file "lang")
               (:file "lua"))
  :perform (test-op (o c)
             (declare (ignore o c))
             (let ((report (uiop:symbol-call :parachute :test :lisptex.luakpse.tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "lisptex-luakpse/tests failed")))))
