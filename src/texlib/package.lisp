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

;;; The libraries are the engine seen from Lua, so this package reads the engine's own names: what
;;; lisptex.engine defines, exports or has from other packages, including the symbol macros that
;;; stand for its state. A symbol that is merely present there is left out. Which of those exist
;;; depends on whether the engine was compiled in this process or loaded from its fasl files, and
;;; a name taken from there in one build and not in the next no longer names the same thing in
;;; files compiled at different times.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun engine-definition-p (symbol)
    (or (fboundp symbol) (fboundp (list 'setf symbol)) (boundp symbol)
        (not (eq :unknown (sb-int:info :variable :kind symbol)))
        (find-class symbol nil)
        (sb-int:info :type :kind symbol)))
  (defun engine-name-p (symbol)
    (let ((engine (find-package '#:lisptex.engine)))
      (and (not (eq (symbol-package symbol) (find-package '#:common-lisp)))
           (or (not (eq (symbol-package symbol) engine))
               (eq :external (nth-value 1 (find-symbol (symbol-name symbol) engine)))
               (engine-definition-p symbol)))))
  (do-symbols (symbol '#:lisptex.engine)
    (when (engine-name-p symbol)
      (handler-case (import symbol '#:lisptex.texlib)
        (package-error () (shadowing-import symbol '#:lisptex.texlib))))))
