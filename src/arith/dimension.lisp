(in-package :lisptex.arith)

(deftype dimension-unit () '(member :pt :in :bp :cm :mm :dd :cc :pc :nd :nc :sp))

(declaim (ftype (function (dimension-unit)
                          (values (or null (integer 1 65536)) (or null (integer 1 65536)) &optional))
                unit-conversion))
(defun unit-conversion (unit)
  "Numerator and denominator converting UNIT to points; NIL for pt and sp."
  (ecase unit
    ((:pt :sp) (values nil nil))
    (:in (values 7227 100))
    (:bp (values 7227 7200))
    (:cm (values 7227 254))
    (:mm (values 7227 2540))
    (:dd (values 1238 1157))
    (:cc (values 14856 1157))
    (:pc (values 12 1))
    (:nd (values 685 642))
    (:nc (values 1370 107))))

(declaim (ftype (function (scaled (integer 0 65536)) (values scaled &optional)) attach-fraction))
(defun attach-fraction (integer fraction)
  "INTEGER+FRACTION/65536 as scaled, for a nonnegative INTEGER; used for pt and fil units."
  (if (>= integer #x4000)
      (progn (arith-failure) integer)
      (+ (* integer +unity+) fraction)))

(declaim (ftype (function ((integer 0 2147483647) (integer 0 65536) dimension-unit
                           &optional (or null (integer 1 32768)))
                          (values scaled &optional))
                convert-units))
(defun convert-units (integer fraction unit &optional magnification)
  "Value of INTEGER+FRACTION/65536 UNITs before range clamping. MAGNIFICATION is
\\mag when the unit was prefixed by `true' in DVI mode. The result is meaningless
when *ARITH-ERROR* gets set."
  (if (eq unit :sp)
      integer
      (flet ((rescale (numerator denominator fraction-numerator)
               (multiple-value-bind (quotient remainder)
                   (xn-over-d integer numerator denominator)
                 (let ((f (truncate (wrap32 (+ (* fraction-numerator fraction)
                                               (* +unity+ remainder)))
                                    denominator)))
                   (multiple-value-bind (carry rest) (truncate f +unity+)
                     (setf integer (wrap32 (+ quotient carry))
                           fraction rest))))))
        (when (and magnification (/= magnification 1000))
          (rescale 1000 magnification 1000))
        (multiple-value-bind (numerator denominator) (unit-conversion unit)
          (when numerator
            (rescale numerator denominator numerator)))
        (attach-fraction integer fraction))))

(declaim (ftype (function (scaled (integer 0 65536) scaled) (values scaled &optional))
                scale-internal-dimension))
(defun scale-internal-dimension (integer fraction v)
  "INTEGER+FRACTION/65536 times the dimension V: em, ex, px and internal units."
  (nx-plus-y integer v (values (xn-over-d v fraction +unity+))))

(declaim (ftype (function (scaled t) (values scaled boolean &optional)) finish-dimension))
(defun finish-dimension (value negative)
  "Clamp an out-of-range or flagged VALUE to max_dimen and apply the sign. The
second value tells whether `Dimension too large' must be reported."
  (let ((too-large (or *arith-error* (> (abs value) +max-dimen+))))
    (when too-large
      (setf value +max-dimen+))
    (values (if negative (- value) value) too-large)))

(declaim (ftype (function (scaled (integer 0 65536) dimension-unit
                           &key (:negative t) (:magnification (or null (integer 1 32768))))
                          (values scaled boolean &optional))
                dimension))
(defun dimension (integer fraction unit &key negative magnification)
  "Dimension denoted by a scanned constant: its value and whether it was too large.
Does not disturb *ARITH-ERROR*."
  (when (minusp integer)
    (setf negative (not negative)
          integer (- integer)))
  (let ((*arith-error* nil))
    (finish-dimension (convert-units integer fraction unit magnification) negative)))
