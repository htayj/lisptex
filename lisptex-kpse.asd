(defsystem "lisptex-kpse"
  :description "Pure Common Lisp reimplementation of Kpathsea and LuaTeX kpse lookup."
  :version "0.1.0"
  :depends-on ("alexandria" (:require "sb-posix"))
  :pathname "src/kpse/"
  :serial t
  :components ((:file "package")
               (:file "types")
               (:file "formats")
               (:file "fs")
               (:file "cnf")
               (:file "expand")
               (:file "db")
               (:file "search")
               (:file "api"))
  :in-order-to ((test-op (test-op "lisptex-kpse/tests"))))

(defsystem "lisptex-kpse/tests"
  :description "Property, oracle, and regression tests for lisptex-kpse."
  :depends-on ("lisptex-kpse" "parachute" "check-it")
  :pathname "tests/kpse/"
  :serial t
  :components ((:file "package")
               (:file "generators")
               (:file "properties")
               (:file "oracle")
               (:file "unit"))
  :perform (test-op (o c)
             (declare (ignore o c))
             (let ((report (uiop:symbol-call :parachute :test :lisptex.kpse.tests)))
               (unless (eq :passed (uiop:symbol-call :parachute :status report))
                 (error "lisptex-kpse/tests failed")))))
