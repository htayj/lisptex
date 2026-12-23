(defpackage :lisptex.harness.tests
  (:use :cl :parachute :lisptex.harness))
(in-package :lisptex.harness.tests)

(define-test harness)

(defun lines-text (lines)
  (format nil "~{~A~%~}" lines))

(defmacro property (generator (value) &body body)
  `(true (check-it:check-it (check-it:generator ,generator) (lambda (,value) ,@body))))
