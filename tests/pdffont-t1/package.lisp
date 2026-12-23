(defpackage :lisptex.pdffont-t1.tests
  (:use :common-lisp :lisptex.pdffont-t1)
  (:local-nicknames (:p :parachute) (:c :check-it) (:pdf :lisptex.pdfobj)
                    (:fonts :lisptex.fonts) (:t1 :lisptex.pdffont-t1)))
(in-package :lisptex.pdffont-t1.tests)

(defmacro for-all ((var generator &key (trials 200)) &body body)
  `(let ((c:*num-trials* ,trials)
         (c:*size* (ash 1 30))
         (c:*list-size* 24)
         (c:*check-it-output* *error-output*))
     (p:true (c:check-it ,generator (lambda (,var) ,@body) :random-state t)
             "property failed, see the shrunk case above")))
