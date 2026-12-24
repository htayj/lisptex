(defsystem "lisptex-lualibs"
  :description "LuaTeX's non-TeX Lua libraries for lisptex Lua states"
  :version "0.1.0"
  :depends-on ("cffi" "lisptex-lua")
  :pathname "src/lualibs"
  :serial t
  :components ((:file "package")
               (:static-file "support.lua")
               (:static-file "string.lua")
               (:static-file "fio.lua")
               (:static-file "os.lua")
               (:static-file "lua.lua")
               (:static-file "searchers.lua")
               (:static-file "core.lua")
               (:file "system")
               (:file "libraries"))
  :in-order-to ((test-op (test-op "lisptex-lualibs/tests"))))

(defsystem "lisptex-lualibs/tests"
  :description "Oracle properties for lisptex-lualibs against texlua"
  :depends-on ("lisptex-lualibs" "lisptex-fontlib" "lisptex-pdfe" "parachute" "check-it" (:feature :sbcl "sb-posix"))
  :pathname "tests/lualibs"
  :serial t
  :components ((:file "package")
               (:file "oracle")
               (:file "generators")
               (:file "properties")
               (:file "modules")
               (:file "mplib")
               (:file "harfbuzz")
               (:file "keys")
               (:file "gating")
               (:file "traceback")
               (:file "unit"))
  :perform (test-op (o c)
             (declare (ignore o c))
             (let ((report (uiop:symbol-call :parachute :test :lisptex.lualibs.tests)))
               (unless (eq (uiop:symbol-call :parachute :status report) :passed)
                 (error "lisptex-lualibs/tests failed")))))
