(in-package :lisptex.linebreak.tests)

(defun words-case (&rest params)
  (list :items '((:par 0 0 0 nil nil)
                 (:g 1 97) (:g 1 98) (:glue 218453 109226 0 72818 0 0)
                 (:g 1 99) (:g 1 100) (:glue 218453 109226 0 72818 0 0)
                 (:g 1 101) (:g 1 102) (:glue 218453 109226 0 72818 0 0)
                 (:g 1 103) (:g 1 104)
                 (:pen 10000) (:glue 0 65536 2 0 0 15))
        :params params))

(p:define-test a-discretionary-may-carry-a-negative-penalty
  ;; The reference's node library cannot store one, so no comparison reaches this.
  (let ((case (list :items '((:par 0 0 0 nil nil)
                             (:g 1 97) (:g 1 98) (:disc 0 -100 ((:g 1 45)) nil nil)
                             (:g 1 99) (:g 1 100)
                             (:pen 10000) (:glue 0 65536 2 0 0 15))
                    :params (list :hsize (pt 14) :line-penalty 0))))
    (multiple-value-bind (result lines) (broken case)
      (p:is = 2 (count-lines lines))
      (p:is = (- 100000000 10000) (result-demerits result))
      (p:is equal (list (result-demerits result) 0) (model-expectation case)))))

(p:define-test a-lone-line-in-the-final-pass-has-no-demerits
  ;; TeX's last resort applies whenever a forced break is tried from the only active node of the
  ;; final pass, even if the line is acceptable.
  (p:is = 0 (result-demerits (broken (words-case :hsize (pt 200) :tolerance 200))))
  (p:is = 100 (result-demerits
               (broken (words-case :hsize (pt 200) :tolerance 200 :emergency-stretch 1)))))

(p:define-test infinite-shrinkage-is-reported-once-and-made-finite
  (let* ((case (list :items '((:par 0 0 0 nil nil)
                              (:g 1 97) (:glue 218453 0 0 65536 2 0)
                              (:g 1 98) (:glue 218453 0 0 65536 3 0)
                              (:g 1 99) (:pen 10000) (:glue 0 65536 2 0 0 15))
                     :params (list :hsize (pt 100))))
         (head (build-list (case-items case)))
         (glue (node-next (node-next head)))
         (warnings 0))
    (handler-bind ((infinite-shrinkage (lambda (warning)
                                         (incf warnings)
                                         (muffle-warning warning))))
      (line-break head (build-parameters (case-params case)) (make-builder (case-params case))))
    (p:is = 1 warnings)
    (p:is = 0 (spacing-shrink-order glue))))

(defclass mixed-fonts (test-fonts) ())

(defmethod font-expansion ((fonts mixed-fonts) font)
  (if (= font 1) (values 10 30 20) (values 5 30 20)))

(p:define-test fonts-of-a-paragraph-must-expand-alike
  (let ((fonts (make-instance 'mixed-fonts))
        (case (list :items '((:par 0 0 0 nil nil) (:g 1 97) (:g 2 98)
                             (:pen 10000) (:glue 0 65536 2 0 0 15))
                    :params (list :adjust-spacing 2))))
    (setf (slot-value fonts 'table) (font-table (test-fonts)))
    (let ((parameters (build-parameters (case-params case))))
      (setf (parameters-fonts parameters) fonts)
      (p:fail (line-break (build-list (case-items case)) parameters
                          (make-builder (case-params case)))
              'linebreak-error))))

(p:define-test the-end-of-a-paragraph-loses-its-space-and-gains-the-fill
  (let ((fill (build-spec '(0 65536 2 0 0))))
    (multiple-value-bind (head glue)
        (add-paragraph-end (build-list '((:g 1 97) (:glue 218453 0 0 0 0 0))) fill)
      (p:is equal '(29 14 12) (loop for node = head then (node-next node)
                                    while node collect (node-id node)))
      (p:is = 15 (node-subtype glue))
      (p:is = 10000 (penalty-amount (node-prev glue))))
    (multiple-value-bind (head glue) (add-paragraph-end (build-list '((:g 1 97))) fill)
      (p:is eq glue (node-next (node-next head))))))

(p:define-test a-paragraph-must-end-in-something-that-is-not-a-glyph
  (p:fail (broken (list :items '((:par 0 0 0 nil nil) (:g 1 97)) :params nil))
          'linebreak-error))

(p:define-test the-last-line-takes-up-what-the-line-before-stretched
  ;; With \lastlinefit=1000 the last line stretches like its predecessor, so the fill glue
  ;; named in the parameters loses its stretch and takes a width.
  (let* ((case (words-case :hsize (pt 28) :last-line-fit 1000 :tolerance 10000))
         (parameters (build-parameters (case-params case)))
         (head (build-list (case-items case)))
         (fill (tail-of-list head)))
    (setf (parameters-last-line-fill parameters) fill)
    (line-break head parameters (make-builder (case-params case)))
    (p:is = 0 (spacing-stretch fill))
    (p:true (plusp (spacing-width fill)))))
