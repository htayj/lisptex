(defsystem "lisptex-engine"
  :description "LuaTeX macro processor: expansion, conditionals, scanning, assignments, main control."
  :depends-on ("lisptex-arith" "lisptex-tokens" "lisptex-eqtb" "lisptex-commands" "lisptex-print"
               "lisptex-lua" "lisptex-lualibs" "lisptex-kpse" "lisptex-luakpse"
               "lisptex-nodes" "lisptex-fonts" "lisptex-hyph" "lisptex-pack" "lisptex-shape"
               "lisptex-linebreak" "lisptex-nodelib" "lisptex-math" "lisptex-page" "lisptex-shipout"
               "lisptex-synctex"
               "lisptex-fontlib" "lisptex-pdfbackend" "lisptex-pdfimage" "lisptex-pdfpage")
  :pathname "src/engine/"
  :serial t
  :components ((:file "package")
               (:file "state")
               (:file "pdf-state")
               (:file "print")
               (:file "errors")
               (:file "nest")
               (:file "fonts")
               (:static-file "traceback.lua")
               (:file "lua")
               (:file "input")
               (:file "scan")
               (:file "expand")
               (:file "convert")
               (:file "cond")
               (:file "assign")
               (:file "io")
               (:file "build")
               (:file "page")
               (:file "shipout")
               (:file "synctex")
               (:file "pdf")
               (:file "pdfext")
               (:file "paragraph")
               (:file "align")
               (:file "math")
               (:file "main")
               (:file "dump")
               (:file "nodelua"))
  :in-order-to ((test-op (test-op "lisptex-engine/tests"))))

(defsystem "lisptex-engine/tests"
  :depends-on ("lisptex-engine" "lisptex-texlib" "lisptex-harness" "parachute" "check-it"
               (:require "sb-posix"))
  :pathname "tests/engine/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "generators")
               (:file "unit")
               (:file "pinned")
               (:file "parity")
               (:file "builder")
               (:file "align")
               (:file "token-runs")
               (:file "pages")
               (:file "fonts-families")
               (:file "math")
               (:file "pdf")
               (:file "plain")
               (:file "latex")
               (:file "synctex")
               (:file "otf")
               (:file "vertical"))
  :perform (test-op (o c)
             (unless (eq :passed (uiop:symbol-call
                                  :parachute :status
                                  (uiop:symbol-call :parachute :test :lisptex.engine.tests)))
               (error "lisptex-engine tests failed"))))
