(in-package :lisptex.fonts)

(defconstant +unity+ 65536)
(defconstant +two-to-23+ (ash 1 23))
(defconstant +two-to-27+ (ash 1 27))
(defconstant +two-to-30+ (ash 1 30))

(deftype scaled () '(signed-byte 32))

(defun xn-over-d (x n d)
  "floor(|x|*n/d) with the sign of x, and true as second value on TeX arith_error."
  (declare (type scaled x) (type (integer 0 2147483648) n) (type (integer 1 65536) d))
  (let ((q (truncate (* (abs x) n) d)))
    (values (if (minusp x) (- q) q) (>= q +two-to-30+))))

(defstruct (scaler (:constructor %make-scaler (z alpha beta)))
  (z 0 :type (integer 0 #.(1- (ash 1 23))))
  (alpha 0 :type (integer 0 #.(1- (ash 1 31))))
  (beta 16 :type (integer 1 16)))

(defun make-scaler (size)
  (declare (type (integer 0 #.(1- (ash 1 27))) size))
  (let ((z size) (alpha 16))
    (loop while (>= z +two-to-23+)
          do (setf z (ash z -1)
                   alpha (+ alpha alpha)))
    (%make-scaler z (* alpha z) (floor 256 alpha))))

(defun scale-fix (word scaler)
  "TeX's store_scaled applied to the 32-bit fix_word WORD; NIL when its first byte is not 0 or 255."
  (declare (type (unsigned-byte 32) word) (type scaler scaler))
  (let* ((a (ldb (byte 8 24) word))
         (b (ldb (byte 8 16) word))
         (c (ldb (byte 8 8) word))
         (d (ldb (byte 8 0) word))
         (z (scaler-z scaler))
         (sw (floor (+ (ash (+ (ash (* d z) -8) (* c z)) -8) (* b z))
                    (scaler-beta scaler))))
    (case a
      (0 sw)
      (255 (- sw (scaler-alpha scaler))))))
