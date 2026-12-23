(in-package #:lisptex.dvi.tests)

(defun movement-bytes (amounts &rest writer-options)
  (let ((w (apply #'make-dvi-writer writer-options)))
    (begin-page w)
    (let ((start (length (lisptex.dvi::dvi-writer-bytes w))))
      (dolist (amount amounts)
        (lisptex.dvi::emit-movement w amount (lisptex.dvi::dvi-writer-down w) 157))
      (coerce (subseq (lisptex.dvi::dvi-writer-bytes w) start) 'list))))

(p:define-test tex82-section-604-example
  ;; 3z 1y 4d 1y 5y 9d 2d 6d 5y 3z 5y 8d 9d
  (p:is equal
        '(167 3  162 1  157 4  161  162 5  157 9  157 2  157 6  161  166  161  157 8  157 9)
        (movement-bytes '(3 1 4 1 5 9 2 6 5 3 5 8 9))))

(p:define-test movement-argument-widths
  (p:is equal '(157 127) (movement-bytes '(127)))
  (p:is equal '(158 0 128) (movement-bytes '(128)))
  (p:is equal '(158 255 128) (movement-bytes '(-128)))
  (p:is equal '(159 0 128 0) (movement-bytes '(32768)))
  (p:is equal '(160 0 128 0 0) (movement-bytes '(8388608)))
  (p:is equal '(160 128 0 0 0) (movement-bytes '(-2147483648))))

(p:define-test flushed-movements-are-not-rewritten
  (p:is equal '(162 7 157 1 157 2 157 3 157 4 161)
        (movement-bytes '(7 1 2 3 4 7)))
  (p:is equal '(157 7 157 1 157 2 157 3 157 4 157 7)
        (movement-bytes '(7 1 2 3 4 7) :buffer-size 8)))

(p:define-test empty-group-is-cancelled
  (let ((w (make-dvi-writer)))
    (begin-page w)
    (let ((start (length (lisptex.dvi::dvi-writer-bytes w))))
      (push-level w)
      (push-level w)
      (pop-level w)
      (pop-level w)
      (p:is = start (length (lisptex.dvi::dvi-writer-bytes w))))
    (end-page w)
    (p:is = 2 (document-max-stack-depth (parse-dvi (finish-dvi w))))))

(p:define-test malformed-input-signals-dvi-error
  (let ((good (write-dvi (make-document :pages (list (make-page))))))
    (p:finish (parse-dvi good))
    (p:fail (parse-dvi (subseq good 0 (- (length good) 4))) dvi-error)
    (p:fail (parse-dvi (subseq good 0 20)) dvi-error)
    (let ((bad (copy-seq good)))
      (setf (aref bad 0) 0)
      (p:fail (parse-dvi bad) dvi-error))))
