(in-package #:lisptex.pdfpage)

(defun space-octet-p (octet)
  (or (= octet 32) (<= 9 octet 13)))

(defun octet-digit (octets position radix)
  (and (< position (length octets))
       (digit-char-p (code-char (aref octets position)) radix)))

(defun octet-at-p (octets position characters)
  (and (< position (length octets))
       (find (code-char (aref octets position)) characters)
       t))

(defun scan-digits (octets start radix)
  "Value of the digit run at START, the number of digits, and the position after it."
  (loop with value = 0
        for position from start
        for digit = (octet-digit octets position radix)
        while digit
        do (setf value (+ (* value radix) digit))
        finally (return (values value (- position start) position))))

(defun scan-exponent (octets position)
  "The signed exponent at POSITION and the position after it, or NIL if it has no digits."
  (let ((negative-p (octet-at-p octets position "-")))
    (when (octet-at-p octets position "+-")
      (incf position))
    (multiple-value-bind (value count end) (scan-digits octets position 10)
      (when (plusp count)
        (values (if negative-p (- value) value) end)))))

(defun scale-to-double (mantissa base exponent)
  (let ((magnitude (+ (integer-length mantissa) (* exponent (if (= base 10) 3.3219280948873623d0 1)))))
    (cond ((zerop mantissa) 0d0)
          ((> magnitude 1100) sb-ext:double-float-positive-infinity)
          ((< magnitude -1100) 0d0)
          (t (let ((value (* mantissa (expt base exponent))))
               (if (>= value (- (expt 2 1024) (expt 2 970)))
                   sb-ext:double-float-positive-infinity
                   (coerce value 'double-float)))))))

(defun scan-word (octets start word)
  (let ((end (+ start (length word))))
    (and (<= end (length octets))
         (loop for i from start below end
               for char across word
               always (char-equal char (code-char (aref octets i))))
         end)))

(defun scan-magnitude (octets start)
  "The unsigned number at START as scanf's %lf reads it, and the position after it, or NIL."
  (let* ((infinity-end (scan-word octets start "inf"))
         (hex-p (and (octet-at-p octets start "0") (octet-at-p octets (1+ start) "xX")))
         (radix (if hex-p 16 10)))
    (if infinity-end
        (values sb-ext:double-float-positive-infinity
                (if (octet-at-p octets infinity-end "iI")
                    (or (scan-word octets infinity-end "inity") (return-from scan-magnitude nil))
                    infinity-end))
        (multiple-value-bind (whole whole-count position)
            (scan-digits octets (if hex-p (+ start 2) start) radix)
          (multiple-value-bind (fraction fraction-count end)
              (if (octet-at-p octets position ".")
                  (scan-digits octets (1+ position) radix)
                  (values 0 0 position))
            (when (plusp (+ whole-count fraction-count))
              (let ((mantissa (+ (* whole (expt radix fraction-count)) fraction))
                    (exponent 0))
                (when (octet-at-p octets end (if hex-p "pP" "eE"))
                  (multiple-value-bind (value after) (scan-exponent octets (1+ end))
                    (unless value
                      (return-from scan-magnitude nil))
                    (setf exponent value
                          end after)))
                (values (if hex-p
                            (scale-to-double mantissa 2 (- exponent (* 4 fraction-count)))
                            (scale-to-double mantissa 10 (- exponent fraction-count)))
                        end))))))))

(defun scan-matrix (octets)
  "The four leading numbers of OCTETS as sscanf \" %lf %lf %lf %lf \" reads them, or NIL."
  (let ((position 0))
    (loop repeat 4
          collect (let ((start (or (position-if-not #'space-octet-p octets :start position)
                                   (return nil))))
                    (let ((negative-p (octet-at-p octets start "-")))
                      (when (octet-at-p octets start "+-")
                        (incf start))
                      (multiple-value-bind (value end) (scan-magnitude octets start)
                        (unless value
                          (return nil))
                        (setf position end)
                        (if negative-p (- value) value)))))))

(defmacro with-c-floats (&body body)
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :underflow :inexact)
     ,@body))

(defun top-matrix (w)
  (let ((matrices (page-writer-matrices w)))
    (when (plusp (length matrices))
      (aref matrices (1- (length matrices))))))

(defun matrix-active-p (w)
  (and (top-matrix w) t))

(defun current-matrix (w)
  "The six entries of the accumulated setmatrix transformation, in sp for the last two."
  (let ((top (top-matrix w)))
    (if top
        (values-list top)
        (values 1d0 0d0 0d0 1d0 0d0 0d0))))

(defun push-matrix (w values x y)
  (with-c-floats
    (destructuring-bind (a b c d) values
      (declare (type double-float a b c d))
      (let* ((x (coerce x 'double-float))
             (y (coerce y 'double-float))
             (e (- (* x (- 1d0 a)) (* y c)))
             (f (- (* y (- 1d0 d)) (* x b)))
             (top (top-matrix w)))
        (vector-push-extend
         (if top
             (destructuring-bind (ta tb tc td te tf) top
               (declare (type double-float ta tb tc td te tf))
               (list (+ (* a ta) (* b tc)) (+ (* a tb) (* b td))
                     (+ (* c ta) (* d tc)) (+ (* c tb) (* d td))
                     (+ (* e ta) (* f tc) te) (+ (* e tb) (* f td) tf)))
             (list a b c d e f))
         (page-writer-matrices w))))))

(defun transform-point (w x y)
  "Where setmatrix takes (X, Y); unchanged without an active matrix or in a form."
  (declare (type position-sp x y))
  (let ((top (and (eq (page-writer-kind w) :page) (top-matrix w))))
    (if (null top)
        (values x y)
        (destructuring-bind (a b c d e f) top
          (declare (type double-float a b c d e f))
          (let ((x (coerce x 'double-float))
                (y (coerce y 'double-float)))
            (flet ((to-sp (value)
                     (unless (< (abs value) 4d18)
                       (fail "transformed coordinate out of range"))
                     (values (truncate (if (plusp value) (+ value 0.5d0) (- value 0.5d0))))))
              (with-c-floats
                (values (to-sp (+ (* x a) (* y c) e))
                        (to-sp (+ (* x b) (* y d) f))))))))))

(defun transform-rectangle (w left bottom right top)
  "Bounding box of the transformed rectangle, for annotation rectangles."
  (loop for (x y) in (list (list left bottom) (list left top) (list right bottom) (list right top))
        for (tx ty) = (multiple-value-list (transform-point w x y))
        minimize tx into min-x
        minimize ty into min-y
        maximize tx into max-x
        maximize ty into max-y
        finally (return (values min-x min-y max-x max-y))))
