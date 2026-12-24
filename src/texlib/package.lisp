(defpackage #:lisptex.texlib
  (:use #:cl)
  (:local-nicknames (#:tk #:lisptex.tokens) (#:ar #:lisptex.arith) (#:tb #:lisptex.eqtb)
                    (#:cm #:lisptex.commands) (#:pr #:lisptex.print)
                    (#:lua #:lisptex.lua) (#:ll #:lisptex.lualibs) (#:lk #:lisptex.luakpse)
                    (#:kp #:lisptex.kpse) (#:en #:lisptex.engine)
                    (#:nd #:lisptex.nodes) (#:pg #:lisptex.page)
                    (#:so #:lisptex.shipout) (#:pb #:lisptex.pdfbackend)
                    (#:pp #:lisptex.pdfpage) (#:im #:lisptex.pdfimage)
                    (#:nl #:lisptex.nodelib))
  (:export #:install-libraries))
(in-package #:lisptex.texlib)

;;; The libraries are the engine seen from Lua, so this package reads the engine's own names:
;;; every symbol of lisptex.engine, including the symbol macros that stand for its state.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-symbols (symbol '#:lisptex.engine)
    (unless (eq (symbol-package symbol) (find-package '#:common-lisp))
      (handler-case (import symbol '#:lisptex.texlib)
        (package-error () (shadowing-import symbol '#:lisptex.texlib))))))
