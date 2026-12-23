(in-package :lisptex.math)

;;; C's int arithmetic. mlist.c lets sums of dimensions wrap, and node fields hold 32 bits.

(declaim (inline int32))
(defun int32 (n)
  (declare (type integer n))
  (- (logand (+ n #x80000000) #xffffffff) #x80000000))

(defmacro i+ (&rest terms) `(int32 (+ ,@terms)))
(defmacro i- (&rest terms) `(int32 (- ,@terms)))
(defmacro i* (&rest factors) `(int32 (* ,@factors)))

(defun half (x)
  (declare (type integer x))
  (if (oddp x)
      (int32 (truncate (1+ x) 2))
      (truncate x 2)))

(defun c-abs (x)
  (int32 (abs x)))

(defun xn-over-d (x n d)
  "xn_over_d with any 32-bit N and D, in the unsigned arithmetic of the C function."
  (declare (type integer x n d))
  (flet ((u32 (v) (ldb (byte 32 0) v)))
    (let* ((positive (>= x 0))
           (xx (u32 (abs x)))
           (nn (u32 n))
           (dd (u32 d))
           (tt (u32 (* (mod xx #x8000) nn)))
           (u (u32 (+ (* (floor xx #x8000) nn) (floor tt #x8000)))))
      (when (zerop dd)
        (error 'math-fatal-error :message "xn_over_d: division by zero"))
      (let ((v (u32 (+ (* (mod u dd) #x8000) (mod tt #x8000)))))
        (if (>= (floor u dd) #x8000)
            (setf arith:*arith-error* t)
            (setf u (u32 (+ (* #x8000 (floor u dd)) (floor v dd)))))
        (if positive (int32 u) (int32 (- (int32 u))))))))

(defun x-over-n (x n)
  "Quotient and remainder, truncating as x_over_n does."
  (if (zerop n)
      (progn (setf arith:*arith-error* t) (values 0 x))
      (truncate x n)))

(defun mult-and-add (n x y max-answer)
  (cond ((zerop n) y)
        (t (when (minusp n)
             (setf x (int32 (- x))
                   n (int32 (- n))))
           (if (and (<= x (truncate (- max-answer y) n))
                    (<= (- x) (truncate (+ max-answer y) n)))
               (int32 (+ (* n x) y))
               (progn (setf arith:*arith-error* t) 0)))))

(defconstant +int-min+ (- (ash 1 31)))

(defun ext-xn-over-d (x n d)
  "The double arithmetic of ext_xn_over_d. A result that does not fit is what an x86 conversion
gives, -2^31."
  (if (zerop d)
      +int-min+
      (let* ((r (/ (* (coerce x 'double-float) (coerce n 'double-float))
                   (coerce d 'double-float)))
             (r (if (> r double-float-epsilon) (+ r 0.5d0) (- r 0.5d0))))
        (if (< (- (ash 1 31)) r (ash 1 31))
            (values (truncate r))
            +int-min+))))

(defun round-xn-over-d (x n d)
  (let ((arith:*arith-error* nil))
    (arith:round-xn-over-d x n d)))
