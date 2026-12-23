(defpackage :lisptex.fonts.tests
  (:use :common-lisp :lisptex.fonts)
  (:local-nicknames (:p :parachute) (:c :check-it)))
(in-package :lisptex.fonts.tests)

(defmacro for-all ((var generator &key (trials 200)) &body body)
  `(let ((c:*num-trials* ,trials)
         (c:*size* (ash 1 30))
         (c:*list-size* 24)
         (c:*check-it-output* *error-output*))
     (p:true (c:check-it ,generator (lambda (,var) ,@body) :random-state t)
             "property failed, see the shrunk case above")))
