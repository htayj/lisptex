(in-package :lisptex.arith)

(deftype scaled () '(integer -2147483647 2147483647))

(defconstant +unity+ 65536)
(defconstant +two+ 131072)
(defconstant +max-dimen+ #x3FFFFFFF)
(defconstant +infinity+ #x7FFFFFFF)
(defconstant +inf-bad+ 10000)

(declaim (type boolean *arith-error*))
(defvar *arith-error* nil)

(defmacro with-arith-error (() &body body)
  "Run BODY with a fresh arithmetic error flag; return its primary value and the flag."
  `(let ((*arith-error* nil))
     (values (progn ,@body) *arith-error*)))

(declaim (inline arith-failure))
(defun arith-failure ()
  (setf *arith-error* t)
  0)

(declaim (ftype (function (scaled) (values scaled &optional)) half))
(defun half (x)
  (if (oddp x)
      (values (truncate (1+ x) 2))
      (values (truncate x 2))))

(declaim (ftype (function (sequence) (values (integer 0 65536) &optional)) round-decimals))
(defun round-decimals (digits)
  "Scaled value of the decimal fraction .d0d1...; digits beyond the 17th are ignored."
  (let ((a 0))
    (declare (type (integer 0 131071) a))
    (loop for i of-type fixnum downfrom (1- (min 17 (length digits))) to 0
          do (let ((digit (elt digits i)))
               (check-type digit (integer 0 9))
               (setf a (truncate (+ a (* digit +two+)) 10))))
    (values (truncate (1+ a) 2))))

(declaim (inline wrap32))
(defun wrap32 (u)
  (- (mod (+ u #x80000000) #x100000000) #x80000000))

(deftype printable-scaled () '(integer -2147483648 2147483647))

(declaim (ftype (function (printable-scaled &optional stream) (values &optional)) print-scaled))
(defun print-scaled (s &optional (stream *standard-output*))
  (when (minusp s)
    (write-char #\- stream)
    (setf s (wrap32 (- s))))
  (multiple-value-bind (integer fraction) (truncate s +unity+)
    (format stream "~D." integer)
    (let ((s (+ (* 10 fraction) 5))
          (delta 10))
      (declare (type (integer 0 700000) s)
               (type (integer 10 1000000) delta))
      (loop
        (when (> delta +unity+)
          (setf s (- (+ s #x8000) 50000)))
        (multiple-value-bind (digit rest) (truncate s +unity+)
          (write-char (digit-char digit) stream)
          (setf s (* 10 rest)))
        (setf delta (* delta 10))
        (unless (> s delta)
          (return)))))
  (values))

(declaim (ftype (function (printable-scaled) (values string &optional)) format-scaled))
(defun format-scaled (s)
  (with-output-to-string (stream)
    (print-scaled s stream)))

(declaim (ftype (function (scaled scaled scaled scaled) (values scaled &optional)) mult-and-add))
(defun mult-and-add (n x y max-answer)
  (cond ((zerop n) y)
        (t (when (minusp n)
             (setf x (- x)
                   n (- n)))
           (if (and (<= x (truncate (- max-answer y) n))
                    (<= (- x) (truncate (+ max-answer y) n)))
               (+ (* n x) y)
               (arith-failure)))))

(declaim (inline nx-plus-y mult-integers))
(defun nx-plus-y (n x y)
  (mult-and-add n x y +max-dimen+))

(defun mult-integers (a b)
  (mult-and-add a b 0 +infinity+))

(declaim (ftype (function (scaled scaled) (values scaled scaled &optional)) x-over-n))
(defun x-over-n (x n)
  "Quotient and remainder of X by N, truncating toward zero."
  (if (zerop n)
      (values (arith-failure) x)
      (truncate x n)))

(declaim (ftype (function (scaled (integer 0 65536) (integer 1 65536))
                          (values scaled scaled &optional))
                xn-over-d))
(defun xn-over-d (x n d)
  "X*N/D truncated toward zero, and the remainder. On overflow sets *ARITH-ERROR*
and returns the same meaningless value LuaTeX does."
  (let* ((magnitude (abs x))
         (low (* (mod magnitude #x8000) n))
         (u (+ (* (floor magnitude #x8000) n) (floor low #x8000)))
         (v (+ (* (mod u d) #x8000) (mod low #x8000))))
    (if (>= (floor u d) #x8000)
        (arith-failure)
        (setf u (+ (* #x8000 (floor u d)) (floor v d))))
    (let ((remainder (mod v d)))
      (if (minusp x)
          (values (wrap32 (- u)) (- remainder))
          (values (wrap32 u) remainder)))))

(declaim (ftype (function (scaled scaled (integer 1 4294967295)) (values scaled &optional))
                round-xn-over-d))
(defun round-xn-over-d (x n d)
  "pdfTeX-heritage rounding variant used by font expansion."
  (let* ((positive (eq (minusp x) (minusp n)))
         (magnitude (abs x))
         (n (abs n))
         (low (mod (* (mod magnitude #x8000) n) #x100000000))
         (u (mod (+ (* (floor magnitude #x8000) n) (floor low #x8000)) #x100000000))
         (v (mod (+ (* (mod u d) #x8000) (mod low #x8000)) #x100000000)))
    (if (>= (floor u d) #x8000)
        (arith-failure)
        (setf u (mod (+ (* #x8000 (floor u d)) (floor v d)) #x100000000)))
    (when (>= (* 2 (mod v d)) d)
      (incf u))
    (wrap32 (if positive u (- u)))))

(define-condition divide-scaled-error (arithmetic-error)
  ((divisor :initarg :divisor :reader divide-scaled-error-divisor))
  (:report (lambda (condition stream)
             (format stream "divide_scaled: ~:[number too big~;divided by zero~]"
                     (zerop (divide-scaled-error-divisor condition)))))
  (:documentation "Fatal in LuaTeX."))

(declaim (ftype (function (scaled scaled (integer 0 9)) (values scaled &optional)) divide-scaled))
(defun divide-scaled (s m digits)
  "S/M as a decimal number with DIGITS places, scaled to an integer, halves away from zero."
  (let ((divisor (abs m)))
    (when (or (zerop divisor) (>= divisor (truncate +infinity+ 10)))
      (error 'divide-scaled-error :divisor m))
    (multiple-value-bind (q r) (truncate (abs s) divisor)
      (dotimes (i digits)
        (multiple-value-bind (digit rest) (truncate (* 10 r) divisor)
          (setf q (wrap32 (+ (* 10 q) digit))
                r rest)))
      (when (>= (* 2 r) divisor)
        (setf q (wrap32 (1+ q))))
      (wrap32 (if (eq (minusp s) (minusp m)) q (- q))))))

(declaim (ftype (function (double-float) (values (signed-byte 32) &optional)) double-to-int))
(defun double-to-int (x)
  "C's conversion to int. Out of range is undefined in C; this is what LuaTeX does on x86."
  (if (< (abs x) 2147483648d0)
      (values (truncate x))
      -2147483648))

(declaim (ftype (function (double-float double-float double-float)
                          (values (signed-byte 32) &optional))
                divide-scaled-n))
(defun divide-scaled-n (s m n)
  "S/M*N in double precision, halves away from zero. M must not be zero."
  (let ((quotient (* (/ s m) n)))
    (double-to-int (cond ((> quotient 0d0) (ffloor (+ quotient 0.5d0)))
                            ((< quotient 0d0) (- (ffloor (+ (- quotient) 0.5d0))))
                            (t 0d0)))))

(declaim (ftype (function (scaled scaled scaled) (values (signed-byte 32) boolean &optional))
                ext-xn-over-d))
(defun ext-xn-over-d (x n d)
  "X*N/D in double precision, rounded. The second value is true where LuaTeX
warns that the number is too big. D must not be zero."
  (let* ((r (/ (* (coerce x 'double-float) (coerce n 'double-float)) (coerce d 'double-float)))
         (r (if (> r double-float-epsilon) (+ r 0.5d0) (- r 0.5d0))))
    (values (double-to-int r)
            (>= (abs r) (coerce +infinity+ 'double-float)))))

(declaim (ftype (function ((signed-byte 32) (signed-byte 32)) (values (integer -8192 10000) &optional))
                badness))
(defun badness (excess total)
  "badness. A negative EXCESS, which a total that has overflowed gives, goes the way of C's int."
  (cond ((zerop excess) 0)
        ((<= total 0) +inf-bad+)
        (t (let ((r (cond ((<= excess 7230584) (truncate (wrap32 (* excess 297)) total))
                          ((>= total 1663497) (truncate excess (truncate total 297)))
                          (t excess))))
             (if (> r 1290)
                 +inf-bad+
                 (values (truncate (wrap32 (+ (* r r r) #x20000)) #x40000)))))))
