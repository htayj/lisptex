(in-package :lisptex.fonts.tests)

(p:define-test writer-reader-round-trip
  (for-all (spec (spec-generator) :trials 400)
    (let ((file (build-tfm spec)))
      (and (equalp file (parse-tfm (write-tfm file)))
           (typep (load-tfm (write-tfm file)) 'font)))))

(defun exact-scaled (word size)
  (let* ((fix (/ (if (logbitp 31 word) (- word (ash 1 32)) word) (ash 1 20)))
         (step (loop for step = 1 then (* 2 step)
                     while (>= (floor size step) (ash 1 23))
                     finally (return step))))
    (floor (* fix (* step (floor size step))))))

(p:define-test store-scaled-matches-rational-model
  (for-all (case (c:generator (c:tuple (integer 0 33554431)
                                       (or (integer 0 134217727)
                                             (integer 8388600 8388700)
                                             (integer 0 2000000))))
                 :trials 3000)
    (destructuring-bind (low size) case
      (let ((word (if (< low (ash 1 24))
                      low
                      (logior #xff000000 (- low (ash 1 24))))))
        (eql (exact-scaled word size)
             (scale-fix word (make-scaler size)))))))

(p:define-test xn-over-d-truncates-toward-zero
  (for-all (case (c:generator (c:tuple (integer -1073741823 1073741823)
                                       (integer 0 65536)
                                       (integer 1 65536)))
                 :trials 2000)
    (destructuring-bind (x n d) case
      (multiple-value-bind (value overflow) (xn-over-d x n d)
        (let ((exact (truncate (/ (* x n) d))))
          (if (< (abs exact) (ash 1 30))
              (and (not overflow) (= value exact))
              overflow))))))

(p:define-test loaded-metrics-scale-the-file-words
  (for-all (case (c:generator (c:tuple (spec-generator) (integer -32768 4000000))))
    (destructuring-bind (spec request) case
      (let* ((file (build-tfm spec))
             (design (ash (tfm-file-design-size file) -4))
             (font (handler-bind ((font-size-too-large #'muffle-warning))
                     (load-tfm (write-tfm file) :size request)))
             (size (let ((z (cond ((= request -1000) design)
                                  ((minusp request) (floor (* design (- request)) 1000))
                                  (t request))))
                     (if (< z (ash 1 27)) z design))))
        (and (= (font-size font) size)
             (loop for word across (tfm-file-char-infos file)
                   for code from (tfm-file-bc file)
                   always (let ((m (find-char font code)))
                            (if (zerop (char-word-width word))
                                (null m)
                                (and (= (metric-width m)
                                        (exact-scaled (svref (tfm-file-widths file)
                                                             (char-word-width word))
                                                      size))
                                     (= (metric-italic m)
                                        (exact-scaled (svref (tfm-file-italics file)
                                                             (char-word-italic word))
                                                      size)))))))))))

(defun reference-steps (file start)
  (let ((program (tfm-file-lig-kerns file)))
    (loop with k = start
          for i = (svref program k)
          when (<= (lk-skip i) 128) collect i
          until (>= (lk-skip i) 128)
          do (incf k (1+ (lk-skip i))))))

(defun reference-program (file font code)
  "The raw instructions of CODE's lig/kern program and the boundary code they may match."
  (let ((program (tfm-file-lig-kerns file)))
    (cond ((= code +left-boundary+)
           (let ((last (and (plusp (length program))
                            (svref program (1- (length program))))))
             (if (and last (= (lk-skip last) 255))
                 (values (reference-steps file (+ (* 256 (lk-op last)) (lk-rem last))) nil)
                 (values nil nil))))
          ((and (>= code 0) (find-char font code))
           (let ((word (svref (tfm-file-char-infos file) (- code (tfm-file-bc file)))))
             (if (/= (char-word-tag word) +lig-tag+)
                 (values nil nil)
                 (let* ((start (char-word-remainder word))
                        (first (svref program start)))
                   (when (> (lk-skip first) 128)
                     (setf start (+ (* 256 (lk-op first)) (lk-rem first))))
                   (values (reference-steps file start)
                           (and (plusp (length program))
                                (= (lk-skip (svref program 0)) 255)
                                (lk-next (svref program 0))))))))
          (t (values nil nil)))))

(defun reference-step (file font left right kernp)
  (multiple-value-bind (steps bchar) (reference-program file font left)
    (find-if (lambda (i)
               (and (eq kernp (>= (lk-op i) 128))
                    (or (= (lk-next i) right)
                        (and (= right +right-boundary+) (eql (lk-next i) bchar)))))
             steps)))

(defun reference-lig-kern (file font codes left-boundary right-boundary max-steps)
  (let ((seq (coerce codes 'list))
        (i 0)
        (steps 0))
    (when seq
      (when (and left-boundary (reference-program file font +left-boundary+))
        (push +left-boundary+ seq))
      (when (and right-boundary (font-right-boundary-code font))
        (setf seq (append seq (list +right-boundary+)))))
    (loop while (< (1+ i) (length seq))
          do (let ((step (reference-step file font (nth i seq) (nth (1+ i) seq) nil)))
               (if (null step)
                   (incf i)
                   (multiple-value-bind (a bc) (floor (lk-op step) 4)
                     (when (> (incf steps) max-steps)
                       (return-from reference-lig-kern :loop))
                     (setf seq (append (subseq seq 0 i)
                                       (when (>= bc 2) (list (nth i seq)))
                                       (list (lk-rem step))
                                       (when (oddp bc) (list (nth (1+ i) seq)))
                                       (nthcdr (+ i 2) seq)))
                     (incf i (min a (+ (floor bc 2) (mod bc 2))))))))
    (loop for (left right) on seq
          unless (minusp left) collect left
          when (and right (not (minusp left)))
            append (let ((step (reference-step file font left right t)))
                     (if step
                         (let* ((scaled (exact-scaled
                                         (svref (tfm-file-kerns file)
                                                (+ (* 256 (- (lk-op step) 128)) (lk-rem step)))
                                         (font-size font))))
                           (if (zerop scaled) '() (list (list :kern scaled))))
                         '())))))

(defun plain (items)
  (mapcar (lambda (item)
            (etypecase item
              (glyph (glyph-code item))
              (kern (list :kern (kern-amount item)))))
          items))

(defun lig-kern-agrees (spec choices left right &key loops)
  (let* ((file (build-tfm spec :loops loops))
         (font (load-tfm (write-tfm file)))
         (codes (word-codes font choices)))
    (equal (reference-lig-kern file font codes left right 200)
           (handler-case (plain (apply-lig-kern font codes :left-boundary left
                                                           :right-boundary right
                                                           :max-steps 200))
             (ligature-loop () :loop)))))

(p:define-test lig-kern-matches-reference
  (for-all (case (c:generator (c:tuple (spec-generator) (word-generator)
                                       (integer 0 3)))
                 :trials 1500)
    (destructuring-bind (spec choices flags) case
      (lig-kern-agrees spec choices (logbitp 0 flags) (logbitp 1 flags)))))

(p:define-test lig-kern-terminates-on-looping-programs
  (for-all (case (c:generator (c:tuple (spec-generator) (word-generator)))
                 :trials 1500)
    (destructuring-bind (spec choices) case
      (lig-kern-agrees spec choices t t :loops t))))

(p:define-test a-looping-ligature-program-signals
  (let* ((file (make-tfm-file
                :bc 65 :ec 65
                :char-infos (vector (make-char-word :width 1 :tag +lig-tag+ :remainder 0))
                :widths (vector 0 1048576)
                :lig-kerns (vector (make-lk 128 65 3 65))))
         (font (load-tfm (write-tfm file))))
    (p:fail (apply-ligatures font '(65 65)) ligature-loop)))

(p:define-test the-right-boundary-has-the-program-of-its-character
  (let* ((file (make-tfm-file
                :bc 65 :ec 65
                :char-infos (vector (make-char-word :width 1 :tag +lig-tag+ :remainder 1))
                :widths (vector 0 1048576)
                :kerns (vector 524288)
                :lig-kerns (vector (make-lk 255 65 0 0) (make-lk 0 66 128 0)
                                   (make-lk 128 67 0 65))))
         (font (load-tfm (write-tfm file)))
         (kern (find-kern font 65 66)))
    (p:true (plusp kern))
    (p:is = kern (find-kern font +right-boundary+ 66))
    (p:is = 65 (lig-replacement (find-ligature font +right-boundary+ 67)))))
