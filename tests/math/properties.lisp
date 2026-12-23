(in-package :lisptex.math.tests)

(defun trials ()
  (parse-integer (or (uiop:getenv "LISPTEX_MATH_TRIALS") "8")))

(defparameter *batch-size* 250)

(p:define-test mlist-to-hlist-agrees-with-luatex
  (agrees #'cases-agree-p
          (make-instance 'batch-generator :make #'random-case :simplify #'simpler-cases
                                          :size *batch-size*)
          :trials (trials)))
