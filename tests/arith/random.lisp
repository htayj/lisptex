(in-package :lisptex.arith.tests)

(defproperty take-fraction-rounds-the-exact-product ((q (int32)) (f (natural)))
  (let ((f (- (mod f (ash 1 28)) (ash 1 27))))
    (= (lisptex.arith::take-fraction q f)
       (round-half-away (/ (* q f) (ash 1 28))))))

(defproperty uniform-deviate-stays-between-zero-and-the-bound ((seed (int32)) (x (int32)))
  (let ((generator (make-random-generator seed)))
    (loop repeat 8
          always (let ((y (uniform-deviate generator x)))
                   (if (zerop x)
                       (zerop y)
                       (and (< (abs y) (abs x))
                            (or (zerop y) (eq (plusp y) (plusp x)))))))))

(defproperty seeds-are-taken-by-magnitude ((seed (int32)))
  (let ((a (make-random-generator seed))
        (b (make-random-generator (- seed))))
    (and (= (random-generator-seed a) (random-generator-seed b) (abs seed))
         (loop repeat 60
               always (= (uniform-deviate a +infinity+) (uniform-deviate b +infinity+))))))

(defproperty initialize-randoms-keeps-the-recorded-seed ((seed (int32)) (other (int32)))
  (let ((a (make-random-generator seed))
        (b (make-random-generator other)))
    (initialize-randoms a other)
    (and (= (random-generator-seed a) (abs seed))
         (= (normal-deviate a) (normal-deviate b)))))

(defproperty divide-scaled-rounds-the-exact-quotient ((s (dimen)) (m (dimen)) (digits (natural)))
  (let ((digits (mod digits 5))
        (m (rem m 214748364)))
    (cond ((zerop m)
           (handler-case (progn (divide-scaled s m digits) nil)
             (divide-scaled-error () t)))
          ((< (abs (/ (* s (expt 10 digits)) m)) +infinity+)
           (= (divide-scaled s m digits)
              (round-half-away (/ (* s (expt 10 digits)) m))))
          (t t))))

(defproperty ext-xn-over-d-agrees-with-rationals-on-small-operands
    ((x (int32)) (n (int32)) (d (int32)))
  (let ((x (rem x 1000000))
        (n (rem n 1000000))
        (d (rem d 1000000)))
    (or (zerop d)
        (let ((exact (/ (* x n) d)))
          (or (>= (abs exact) 2147483000)
              (= (ext-xn-over-d x n d) (round-half-away exact)))))))

(define-test ext-xn-over-d-overflow
  (is equal '(2147483647 t) (multiple-value-list (ext-xn-over-d +infinity+ 1 1)))
  (is equal '(-2147483648 t) (multiple-value-list (ext-xn-over-d +infinity+ 2 1)))
  (is equal '(0 nil) (multiple-value-list (ext-xn-over-d 0 5 7))))
