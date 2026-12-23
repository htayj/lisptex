(in-package :lisptex.texlib.tests)

(define-test parity)

(defmacro define-statement-family (name index)
  `(define-family-test ,name
     (generator (list (statement) :min-length 1 :max-length 4))
     (lambda (statements) (family-program ,index statements))))

(define-statement-family registers 0)
(define-statement-family printing 1)
(define-statement-family tokens 2)
(define-statement-family callbacks 3)
(define-statement-family errors 4)
(define-statement-family miscellany 5)

(define-family-test mixed
  (generator (list (mixed-statement) :min-length 1 :max-length 5))
  #'mixed-program)
