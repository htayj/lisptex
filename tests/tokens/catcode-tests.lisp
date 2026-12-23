(in-package #:lisptex.tokens.tests)

(define-test tokens)

(define-test token-packing
  :parent tokens
  (is = +space-token+ (make-token +cat-spacer+ 32))
  (is = #x200000 (make-token +cat-left-brace+ 0))
  (is = +out-param-token+ (make-token +out-param-cmd+ 0))
  (is = +match-token+ (make-token +match-cmd+ 0))
  (is = +end-match-token+ (make-token +end-match-cmd+ 0))
  (true (cs-token-p (cs-token 1)))
  (false (cs-token-p (make-token 15 #x1FFFFF)))
  (true (holds (generator (tuple (integer 0 15) (integer 0 #x1FFFFF) (integer 1 #xFFFFFF)))
               (lambda (x)
                 (destructuring-bind (cmd chr cs) x
                   (let ((token (make-token cmd chr)))
                     (and (= cmd (token-cmd token))
                          (= chr (token-chr token))
                          (not (cs-token-p token))
                          (cs-token-p (cs-token cs))
                          (= cs (token-cs (cs-token cs))))))))))

(define-test utf8-round-trip
  :parent tokens
  (true (holds (generator (list (integer 0 #x10FFFF)))
               (lambda (codes)
                 (let ((octets (codes-to-octets codes)))
                   (and (equal codes (octets-to-codes octets))
                        (= (length octets) (reduce #'+ codes :key #'utf8-size))))))))

(define-test utf8-lenient-decoding
  :parent tokens
  (is equal '(#xFFFD) (octets-to-codes (to-octets '(#xFF))))
  (is equal '(0 #xFFFD) (octets-to-codes (to-octets '(#xC0 #x80 #x41 #x42))))
  (is equal '(#xFFFD #x42) (octets-to-codes (to-octets '(#xC3 #x41 #x41 #x42))))
  (is equal '(#x1FFFFF) (octets-to-codes (to-octets '(#xF7 #xBF #xBF #xBF)))))

(define-test catcode-initex
  :parent tokens
  (let ((store (make-catcode-store)))
    (true (valid-catcode-table-p store 0))
    (false (valid-catcode-table-p store 1))
    (false (valid-catcode-table-p store -1))
    (false (valid-catcode-table-p store 32768))
    (true (loop for code in '(0 13 32 37 65 90 97 122 92 127 #xFEFF 123 #x3BB #x10FFFF)
                always (= (catcode store 0 code) (initex-catcode code))))
    (is = 12 (catcode store 7 65))
    (false (valid-catcode-table-p store 7))
    (parachute:fail (save-catcode-table store 7 8) 'invalid-catcode-table)
    (parachute:fail (init-catcode-table store 32768) 'invalid-catcode-table)
    (init-catcode-table store 32767)
    (true (valid-catcode-table-p store 32767))))

(define-test catcode-grouping-examples
  :parent tokens
  (let ((store (make-catcode-store)))
    (set-catcode store 0 65 13 2)
    (set-catcode store 0 65 12 2)
    (is = 12 (catcode store 0 65))
    (restore-catcodes store 2)
    (is = 11 (catcode store 0 65))
    (set-catcode store 0 65 13 2)
    (set-catcode store 0 65 14 1)
    (set-catcode store 0 65 15 2)
    (restore-catcodes store 2)
    (is = 14 (catcode store 0 65))
    (set-catcode store 0 97 13 2)
    (save-catcode-table store 0 5)
    (restore-catcodes store 2)
    (is = 11 (catcode store 0 97))
    (is = 13 (catcode store 5 97))))

(define-test catcode-tables-match-snapshot-model
  :parent tokens
  (true (holds (generator (list (tuple (integer 0 5) (integer 0 3) (integer 0 5) (integer 0 15))
                                :max-length 40))
               (lambda (ops)
                 (run-catcode-model
                  ops
                  (lambda (store tables)
                    (loop for index below *model-tables*
                          for table = (aref tables index)
                          always (and (eq (model-table-valid table)
                                          (and (valid-catcode-table-p store index) t))
                                      (loop for code across *model-codes*
                                            always (= (catcode store index code)
                                                      (model-value table code)))))))))))
