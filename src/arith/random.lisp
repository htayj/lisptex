(in-package :lisptex.arith)

(defconstant +fraction-half+ (ash 1 27))
(defconstant +fraction-one+ (ash 1 28))
(defconstant +fraction-four+ (ash 1 30))

(deftype fraction28 () '(unsigned-byte 28))

(defstruct (random-generator (:constructor %make-random-generator ())
                             (:copier nil)
                             (:predicate nil))
  (seed 0 :type scaled)
  (values (make-array 55 :element-type 'fraction28 :initial-element 0)
   :type (simple-array fraction28 (55)) :read-only t)
  (index 0 :type (integer 0 54)))

(declaim (ftype (function (random-generator) (values &optional)) refill-randoms))
(defun refill-randoms (generator)
  (let ((randoms (random-generator-values generator)))
    (loop for k of-type fixnum from 0 below 55
          do (setf (aref randoms k)
                   (mod (- (aref randoms k) (aref randoms (if (< k 24) (+ k 31) (- k 24))))
                        +fraction-one+)))
    (setf (random-generator-index generator) 54))
  (values))

(declaim (ftype (function (random-generator (signed-byte 32)) (values &optional))
                initialize-randoms))
(defun initialize-randoms (generator seed)
  "LuaTeX's init_randoms: restart the sequence without changing \\randomseed."
  (let ((randoms (random-generator-values generator))
        (j (abs seed))
        (k 1))
    (loop while (>= j +fraction-one+)
          do (setf j (ash j -1)))
    (dotimes (i 55)
      (psetf k (mod (- j k) +fraction-one+)
             j k)
      (setf (aref randoms (mod (* i 21) 55)) j))
    (dotimes (warm-up 3)
      (refill-randoms generator)))
  (values))

(declaim (ftype (function (random-generator scaled) (values &optional)) set-random-seed))
(defun set-random-seed (generator seed)
  "\\setrandomseed: negative seeds are stored and used as their absolute value."
  (setf (random-generator-seed generator) (abs seed))
  (initialize-randoms generator (abs seed))
  (values))

(declaim (ftype (function (scaled) (values random-generator &optional)) make-random-generator))
(defun make-random-generator (seed)
  (let ((generator (%make-random-generator)))
    (set-random-seed generator seed)
    generator))

(declaim (ftype (function ((integer 0 999999) (integer 0)) (values scaled &optional))
                clock-random-seed))
(defun clock-random-seed (microseconds epoch-seconds)
  "The seed LuaTeX starts a run with."
  (+ (* microseconds 1000) (mod epoch-seconds 1000000)))

(declaim (ftype (function (random-generator) (values fraction28 &optional)) next-random))
(defun next-random (generator)
  (if (zerop (random-generator-index generator))
      (refill-randoms generator)
      (decf (random-generator-index generator)))
  (aref (random-generator-values generator) (random-generator-index generator)))

(declaim (ftype (function (scaled (signed-byte 29)) (values scaled &optional)) take-fraction))
(defun take-fraction (q f)
  "Q*F/2^28, rounding halves away from zero."
  (let ((magnitude (ash (+ (* (abs q) (abs f)) +fraction-half+) -28)))
    (if (eq (minusp q) (minusp f))
        magnitude
        (- magnitude))))

(declaim (ftype (function ((signed-byte 29) (integer 1 268435455)) (values scaled &optional))
                make-fraction))
(defun make-fraction (p q)
  "2^28*P/Q, rounding halves away from zero; |P| must be less than 8Q."
  (let ((magnitude (values (floor (+ (* (abs p) +fraction-one+ 2) q) (* 2 q)))))
    (if (minusp p)
        (- magnitude)
        magnitude)))

(declaim (type (simple-array (unsigned-byte 32) (29)) +special-logarithms+))
(sb-ext:defglobal +special-logarithms+
    (coerce (append '(0 93032640 38612034 17922280 8662214 4261238 2113709 1052693
                      525315 262400 131136 65552 32772 16385)
                    (loop for k from 14 to 27 collect (ash 1 (- 27 k)))
                    '(1))
            '(simple-array (unsigned-byte 32) (29))))

(declaim (ftype (function ((integer 1 268435455)) (values scaled &optional)) metapost-log))
(defun metapost-log (x)
  "2^24*ln(X/2^16) as METAPOST approximates it."
  (let ((y (+ 1302456956 4 -100))
        (z (+ 27595 6553600))
        (x x)
        (k 2))
    (declare (type fixnum y z x k))
    (loop while (< x +fraction-four+)
          do (incf x x)
             (decf y 93032639)
             (decf z 48782))
    (incf y (truncate z +unity+))
    (loop while (> x (+ +fraction-four+ 4))
          do (let ((z (1+ (truncate (1- x) (ash 1 k)))))
               (loop while (< x (+ +fraction-four+ z))
                     do (setf z (ash (1+ z) -1))
                        (incf k))
               (incf y (aref +special-logarithms+ k))
               (decf x z)))
    (values (truncate y 8))))

(declaim (ftype (function (random-generator scaled) (values scaled &optional)) uniform-deviate))
(defun uniform-deviate (generator x)
  "\\uniformdeviate X: between 0 inclusive and X exclusive."
  (let ((y (take-fraction (abs x) (next-random generator))))
    (cond ((= y (abs x)) 0)
          ((plusp x) y)
          (t (- y)))))

(declaim (ftype (function (random-generator) (values scaled &optional)) normal-deviate))
(defun normal-deviate (generator)
  "\\normaldeviate: mean 0, standard deviation 65536."
  (loop
    (let (x u)
      (loop do (setf x (take-fraction 112429 (- (next-random generator) +fraction-half+))
                     u (next-random generator))
            while (>= (abs x) u))
      (let ((ratio (make-fraction x u))
            (bound (- 139548960 (metapost-log u))))
        (when (>= (* 1024 bound) (* ratio ratio))
          (return ratio))))))
