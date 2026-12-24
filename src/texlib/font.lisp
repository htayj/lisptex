(in-package #:lisptex.texlib)

(define-primitives font-primitives
  ("describe" (id)
   (and (integerp id) (plusp id) (valid-font-p id)
        (vector (string-octets (font-name-of id)) (font-size-of id) (font-design-size-of id))))
  ("current" () (cur-font))
  ("max" () (1- (fill-pointer fonts))))

(defun install-font-library (state libraries)
  (run-library state libraries "font" (font-primitives)))
