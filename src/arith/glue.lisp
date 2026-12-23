(in-package :lisptex.arith)

(deftype glue-ratio () 'single-float)

(deftype glue-order () '(member :normal :fi :fil :fill :filll))

(declaim (ftype (function (scaled scaled) (values single-float &optional)) make-glue-ratio))
(defun make-glue-ratio (excess total)
  "EXCESS/TOTAL divided in double precision, then stored as a C float."
  (coerce (/ (coerce excess 'double-float) (coerce total 'double-float)) 'single-float))

(declaim (ftype (function (double-float) (values integer &optional)) c-round))
(defun c-round (x)
  (multiple-value-bind (whole rest) (truncate x)
    (cond ((>= rest 0.5d0) (1+ whole))
          ((<= rest -0.5d0) (1- whole))
          (t whole))))

(declaim (inline float-product))
(defun float-product (ratio amount)
  (coerce (* ratio (coerce amount 'single-float)) 'double-float))

(declaim (ftype (function (single-float scaled) (values integer &optional)) scale-glue vet-glue))
(defun scale-glue (ratio amount)
  "Width contributed by glue set RATIO applied to AMOUNT, as when measuring a list."
  (c-round (float-product ratio amount)))

(defun vet-glue (ratio amount)
  "The glue setting of the output back ends: the product is taken in double
precision, unlike SCALE-GLUE, and clamped to a billion either way."
  (c-round (max -1d9 (min 1d9 (* (coerce ratio 'double-float) amount)))))

(declaim (ftype (function (scaled glue-order &optional stream string) (values &optional))
                print-glue))
(defun print-glue (amount order &optional (stream *standard-output*) (unit ""))
  (print-scaled amount stream)
  (write-string (ecase order
                  (:normal unit)
                  (:fi "fi")
                  (:fil "fil")
                  (:fill "fill")
                  (:filll "filll"))
                stream)
  (values))

(declaim (ftype (function (single-float glue-order) (values string &optional)) format-glue-set))
(defun format-glue-set (ratio order)
  "The text following `glue set ' (and `- ' when shrinking) in box displays."
  (with-output-to-string (stream)
    (cond ((> (abs ratio) 20000.0)
           (write-string (if (plusp ratio) ">" "< -") stream)
           (print-glue (* 20000 +unity+) order stream))
          (t (print-glue (c-round (float-product ratio +unity+)) order stream)))))
