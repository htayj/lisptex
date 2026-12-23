(in-package :lisptex.engine.tests)

(define-test parity)

(defmacro define-statement-family (name index statement-generator)
  `(define-family-test ,name
     (generator (list (,statement-generator) :min-length 1 :max-length 4))
     (lambda (statements) (family-program ,index statements))))

(define-statement-family macros 0 macro-statement)
(define-statement-family conditionals 1 condition-statement)
(define-statement-family expressions 2 expression-statement)
(define-statement-family registers 3 register-statement)
(define-statement-family csnames 4 csname-statement)
(define-statement-family groups 5 group-statement)
(define-statement-family token-lists 6 text-statement)
(define-statement-family files 7 file-statement)

(define-family-test mixed
  (generator (list (mixed-statement) :min-length 1 :max-length 6))
  #'mixed-program)
