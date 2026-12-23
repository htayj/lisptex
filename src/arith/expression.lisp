(in-package :lisptex.arith)

(declaim (ftype (function (scaled scaled scaled t) (values scaled &optional)) add-or-sub))
(defun add-or-sub (x y max-answer negative)
  (when negative
    (setf y (- y)))
  (if (if (>= x 0)
          (<= y (- max-answer x))
          (>= y (- (- max-answer) x)))
      (wrap32 (+ x y))
      (arith-failure)))

(declaim (ftype (function (scaled scaled) (values scaled &optional)) quotient))
(defun quotient (n d)
  "N/D rounded to nearest, halves away from zero."
  (if (zerop d)
      (arith-failure)
      (multiple-value-bind (a remainder) (truncate (abs n) (abs d))
        (when (>= (* 2 remainder) (abs d))
          (incf a))
        (if (eq (minusp n) (minusp d)) a (- a)))))

(declaim (ftype (function (scaled scaled scaled scaled) (values scaled &optional)) fract))
(defun fract (x n d max-answer)
  "X*N/D rounded to nearest, halves away from zero, computed without intermediate
overflow; flags results whose magnitude exceeds MAX-ANSWER."
  (if (zerop d)
      (arith-failure)
      (multiple-value-bind (a remainder) (truncate (abs (* x n)) (abs d))
        (when (>= (* 2 remainder) (abs d))
          (incf a))
        (cond ((> a max-answer) (arith-failure))
              ((eq (minusp (* x n)) (minusp d)) a)
              (t (- a))))))
