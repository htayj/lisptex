(in-package :lisptex.arith.tests)

(define-test unit-values
  (loop for (unit expected) in '((:pt 65536) (:in 4736286) (:bp 65781) (:cm 1864679)
                                 (:mm 186467) (:dd 70124) (:cc 841489) (:pc 786432))
        do (is = expected (dimension 1 0 unit) "1~(~a~)" unit)))

(define-test dimension-overflow-boundary
  (is equal '(1073741823 nil) (multiple-value-list (dimension 16383 65535 :pt)))
  (is equal '(1073741823 t) (multiple-value-list (dimension 16384 0 :pt)))
  (is equal '(1073741823 nil) (multiple-value-list (dimension 1073741823 0 :sp)))
  (is equal '(-1073741823 t) (multiple-value-list (dimension 1073741824 0 :sp :negative t))))

(define-test printed-forms
  (is string= "0.0" (format-scaled 0))
  (is string= "0.00002" (format-scaled 1))
  (is string= "1.0" (format-scaled 65536))
  (is string= "-0.5" (format-scaled -32768))
  (is string= "16383.99998" (format-scaled 1073741823))
  (is string= "--32768.0" (format-scaled -2147483648))
  (is string= "-32767.99998" (format-scaled -2147483647)))

(define-test fraction-can-round-up-to-unity
  (is = 65536 (round-decimals '(9 9 9 9 9 9 9))))

(define-test badness-values
  (is = 100 (badness 1 1))
  (is = 800 (badness 2 1))
  (is = 10000 (badness 5 1))
  (is = 12 (badness 1 2))
  (is = 10000 (badness -5 0))
  (is = 1042 (badness -2144075776 1000))
  (is = -1037 (badness -655360 300000)))

(define-test half-negative-odd
  (is = -1 (half -3))
  (is = 2 (half 3)))

(define-test glue-set-strings
  (is string= "0.5" (format-glue-set 0.5 :normal))
  (is string= "1.0fil" (format-glue-set 1.0 :fil))
  (is string= "2.0filll" (format-glue-set 2.0 :filll))
  (is string= ">20000.0fi" (format-glue-set 30000.0 :fi))
  (is string= "< -20000.0" (format-glue-set -30000.0 :normal)))
