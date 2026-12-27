(defsystem "lisptex-harness"
  :description "Differential runner comparing lisptex with the reference luatex."
  :version "0.0.1"
  :depends-on ("check-it" (:require "sb-posix") (:require "sb-md5"))
  :serial t
  :components ((:file "package")
               (:file "engine")
               (:file "cache")
               (:file "normalize")
               (:file "diff")
               (:file "tools")
               (:file "json")
               (:file "pdf")
               (:file "dvi")
               (:file "pixels")
               (:file "level3")
               (:file "compare")
               (:file "property")
               (:file "cli")
               (:file "corpus")
               (:static-file "nodedump.lua"))
  :in-order-to ((test-op (test-op "lisptex-harness/tests"))))

(defsystem "lisptex-harness/tests"
  :depends-on ("lisptex-harness" "parachute" "check-it")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "normalize")
               (:file "diff")
               (:file "engine")
               (:file "nodedump")
               (:file "gate")
               (:file "level3")
               (:file "cache")
               (:file "tools"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.harness.tests)))
               (error "lisptex-harness tests failed"))))
