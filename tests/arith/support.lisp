(defpackage :lisptex.arith.tests
  (:use :cl :lisptex.arith)
  (:import-from :parachute #:define-test #:true #:is #:skip)
  (:import-from :check-it #:check-it #:generator #:def-generator
                #:tuple))

(in-package :lisptex.arith.tests)

(defparameter *trials* 4000)

(def-generator int32 ()
  (generator (or (integer -10 10)
                 (integer -70000 70000)
                 (integer 1073741800 1073741846)
                 (integer -1073741846 -1073741800)
                 (integer 2147483600 2147483647)
                 (integer -2147483647 2147483647))))

(def-generator dimen ()
  (generator (or (integer -10 10)
                 (integer -70000 70000)
                 (integer 1073741800 1073741823)
                 (integer -1073741823 -1073741800)
                 (integer -1073741823 1073741823))))

(def-generator natural ()
  (generator (or (integer 0 10)
                 (integer 0 70000)
                 (integer 7230570 7230600)
                 (integer 1663480 1663510)
                 (integer 0 1073741823))))

(def-generator digit-list ()
  (generator (list (integer 0 9) :max-length 17)))

(def-generator unit ()
  (generator (or :pt :in :bp :cm :mm :dd :cc :pc :nd :nc)))

(defmacro defproperty (name bindings &body body)
  `(define-test ,name
     (true (let ((check-it:*num-trials* *trials*)
                 (check-it:*size* (expt 2 31))
                 (check-it:*check-it-output* sb-sys:*stderr*))
             (check-it (generator (tuple ,@(mapcar #'second bindings)))
                       (lambda (arguments)
                         (destructuring-bind ,(mapcar #'first bindings) arguments
                           ,@body)))))))

(defun round-half-up (rational)
  (floor (+ rational 1/2)))

(defun round-half-away (rational)
  (* (signum rational) (round-half-up (abs rational))))

(defun decimal-value (digits)
  (loop for digit in digits
        for place = 1/10 then (/ place 10)
        sum (* digit place)))

(defun flagged (thunk)
  (multiple-value-bind (value errorp) (with-arith-error () (funcall thunk))
    (list value errorp)))
