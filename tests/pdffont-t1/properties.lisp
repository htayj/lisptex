(in-package :lisptex.pdffont-t1.tests)

(defun embed-model (model &key (subset t))
  "Embed MODEL's chosen glyphs; the program and the descriptor."
  (let ((descriptor (subset-descriptor (model-chosen model))))
    (unless subset
      (setf (map-entry-subsetted-p (descriptor-map-entry descriptor)) nil))
    (values (quietly (lambda () (embed-type1 descriptor (render-type1 model))))
            descriptor)))

(defun expected-subrs (model used)
  (when (synthetic-p model)
    (return-from expected-subrs
      (loop for number below (subr-count model)
            for body = (nth number (model-subrs model))
            collect (cons number (if body (body-octets body) (coerce '(11) 'octets))))))
  (let ((last (reduce #'max used :initial-value 3)))
    (loop for body in (model-subrs model)
          for number from 0 to last
          collect (cons number
                        (cond ((not (or (< number 4) (member number used)))
                               (coerce '(11) 'octets))
                              ((body-returns body) (body-octets body))
                              (t (concatenate 'octets (body-octets body) '(11))))))))

(defun same-alist-p (a b)
  (equalp a b))

(p:define-test subset-keeps-exactly-the-reachable-outlines
  (for-all (spec (font-spec-generator) :trials 400)
    (let* ((model (decode-spec spec))
           (glyphs (reachable-glyphs model (model-chosen model)))
           (parsed (parse-program (embed-model model))))
      (and (same-alist-p (parsed-glyphs parsed)
                         (loop for (name . body) in (model-glyphs model)
                               when (member name glyphs :test #'string=)
                                 collect (cons name (body-octets body))))
           (same-alist-p (parsed-subrs parsed)
                         (expected-subrs model (reachable-subrs model glyphs)))))))

(p:define-test subset-encoding-lists-the-requested-glyphs
  (for-all (spec (font-spec-generator))
    (let* ((model (decode-spec spec))
           (clear (parsed-clear (parse-program (embed-model model)))))
      (if (option-p model 3)
          (search "/Encoding StandardEncoding def" clear)
          (equal (or (sort (remove-if-not (lambda (pair)
                                            (member (cdr pair) (model-chosen model)
                                                    :test #'string=))
                                          (model-codes model))
                           #'string< :key #'cdr)
                     '((0 . ".notdef")))
                 (clear-encoding clear))))))

(p:define-test subset-drops-unique-id-and-tags-the-name
  (for-all (spec (font-spec-generator) :trials 100)
    (multiple-value-bind (program descriptor) (embed-model (decode-spec spec))
      (let ((clear (parsed-clear (parse-program program))))
        (and (not (search "/UniqueID" clear))
             (string= (descriptor-font-name descriptor) "Test-Font")
             (search (format nil "/FontName /~a def" (descriptor-base-font descriptor))
                     clear))))))

(p:define-test whole-font-copy-keeps-every-outline
  (for-all (spec (font-spec-generator))
    (let* ((model (decode-spec spec))
           (source (parse-source (render-type1 model)))
           (copy (parse-program (embed-model model :subset nil))))
      (and (same-alist-p (parsed-glyphs source) (parsed-glyphs copy))
           (same-alist-p (parsed-subrs source) (parsed-subrs copy))
           (= (length (parsed-glyphs copy)) (length (model-glyphs model)))))))

(p:define-test descriptor-takes-metrics-from-the-font
  (for-all (spec (font-spec-generator) :trials 100)
    (let ((model (decode-spec spec)))
      (multiple-value-bind (program descriptor) (embed-model model)
        (declare (ignore program))
        (equal (mapcar (lambda (key) (descriptor-metric descriptor key))
                       '(:italic-angle :stem-v :left :bottom :right :top))
               (list (if (option-p model 9) -14 0) 69 -40 -250 1009 750))))))

(p:define-test charset-covers-accent-parts-but-the-tag-does-not
  (for-all (spec (font-spec-generator) :trials 100)
    (let ((model (decode-spec spec)))
      (multiple-value-bind (program descriptor) (embed-model model)
        (declare (ignore program))
        (let ((alone (subset-descriptor (model-chosen model))))
          (setf (descriptor-font-name alone) "Test-Font")
          (and (string= (descriptor-subset-tag descriptor)
                        (make-subset-tag alone (make-tag-registry)))
               (or (synthetic-p model)
                   (subsetp (remove ".notdef" (reachable-glyphs model (model-chosen model))
                                :test #'string=)
                        (loop for name being the hash-keys of (descriptor-glyphs descriptor)
                              collect name)
                        :test #'string=))))))))

(p:define-test tags-are-unique-within-a-registry
  (let ((tags (make-tag-registry)))
    (p:is = 40 (length (remove-duplicates
                        (loop repeat 40
                              collect (make-subset-tag (subset-descriptor '("A")) tags))
                        :test #'string=)))))

(p:define-test divide-scaled-rounds-half-up
  (for-all (pair (c:generator (c:tuple (integer -20000000 20000000) (integer 1 100000000))))
    (destructuring-bind (s m) pair
      (let ((exact (/ (* 1000 (abs s)) m)))
        (= (divide-scaled s m 3)
           (* (if (minusp s) -1 1) (floor (+ exact 1/2))))))))
