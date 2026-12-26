(in-package :lisptex.arith.tests)

;;; Each case is a plain INITEX snippet writing one line, paired with the line
;;; this module predicts. One luatex run answers a whole batch.

(defparameter *oracle-cases* 1500)
(defparameter *oracle-units* '("pt" "in" "bp" "cm" "mm" "dd" "cc" "pc" "nd" "nc" "sp"))

(defun pick (&rest choices)
  (elt choices (random (length choices))))

(defun spread (limit)
  (pick (random 11)
        (random (min limit 70001))
        (- limit (random (min limit 30)))
        (random (1+ limit))))

(defun signed (limit)
  (* (pick 1 -1) (spread limit)))

(defun unit-keyword (name)
  (intern (string-upcase name) :keyword))

(defun written (tex expected)
  ;; The empty paragraph resets TeX's error count, which is fatal at 100.
  (cons (format nil "~A\\noindent\\par~%" tex) expected))

(defun dimension-case (&optional magnification)
  (let* ((unit (apply #'pick *oracle-units*))
         (integer (pick (random 30) (random 600) (random 17000) (spread +max-dimen+)))
         (digits (loop repeat (random 20) collect (random 10)))
         (negative (zerop (random 2)))
         (true (and magnification (string/= unit "sp"))))
    (written (format nil "\\dimen0=~:[~;-~]~D.~{~D~}~:[~;true~]~A \\W{\\number\\dimen0}"
                     negative integer digits true unit)
             (format nil "~D" (dimension integer (round-decimals digits) (unit-keyword unit)
                                         :negative negative
                                         :magnification (and true magnification))))))

(defun print-case ()
  (let ((s (signed +max-dimen+)))
    (written (format nil "\\dimen0=~Dsp \\W{\\the\\dimen0}" s)
             (format nil "~Apt" (format-scaled s)))))

(defun value-or (fallback thunk)
  (multiple-value-bind (value errorp) (with-arith-error () (funcall thunk))
    (if errorp fallback value)))

(defun integer-expression-case ()
  (let ((a (signed +infinity+)) (b (signed (pick 100 70000 +infinity+))) (c (signed +infinity+)))
    (multiple-value-bind (text thunk)
        (ecase (pick :scale :times :over :plus :minus)
          (:scale (values (format nil "~D*~D/~D" a b c) (lambda () (fract a b c +infinity+))))
          (:times (values (format nil "~D*~D" a b) (lambda () (mult-integers a b))))
          (:over (values (format nil "~D/~D" a b) (lambda () (quotient a b))))
          (:plus (values (format nil "~D+~D" a b) (lambda () (add-or-sub a b +infinity+ nil))))
          (:minus (values (format nil "~D-~D" a b) (lambda () (add-or-sub a b +infinity+ t)))))
      (written (format nil "\\W{\\the\\numexpr ~A\\relax}" text)
               (format nil "~D" (value-or 0 thunk))))))

(defun dimension-expression-case ()
  (let ((a (signed +max-dimen+)) (b (signed (pick 100 70000 +infinity+))) (c (signed +infinity+)))
    (multiple-value-bind (text thunk)
        (ecase (pick :scale :times :over :plus)
          (:scale (values (format nil "~Dsp*~D/~D" a b c) (lambda () (fract a b c +max-dimen+))))
          (:times (values (format nil "~Dsp*~D" a b) (lambda () (nx-plus-y a b 0))))
          (:over (values (format nil "~Dsp/~D" a b) (lambda () (quotient a b))))
          (:plus (values (format nil "~Dsp+~Dsp" a (rem b +max-dimen+))
                         (lambda () (add-or-sub a (rem b +max-dimen+) +max-dimen+ nil)))))
      (written (format nil "\\W{\\number\\dimexpr ~A\\relax}" text)
               (format nil "~D" (value-or 0 thunk))))))

(defun register-case ()
  (let ((a (signed +max-dimen+)) (n (signed (pick 10 70000 +infinity+))))
    (ecase (pick :divide :multiply-count :multiply-dimen)
      (:divide
       (written (format nil "\\count0=~D \\divide\\count0 by ~D \\W{\\the\\count0}" a n)
                (format nil "~D" (value-or a (lambda () (values (x-over-n a n)))))))
      (:multiply-count
       (written (format nil "\\count0=~D \\multiply\\count0 by ~D \\W{\\the\\count0}" a n)
                (format nil "~D" (value-or a (lambda () (mult-integers a n))))))
      (:multiply-dimen
       (written (format nil "\\dimen0=~Dsp \\multiply\\dimen0 by ~D \\W{\\number\\dimen0}" a n)
                (format nil "~D" (value-or a (lambda () (nx-plus-y a n 0)))))))))

(defun internal-unit-case ()
  (let ((integer (pick (random 4) (random 300) (random 20000)))
        (digits (loop repeat (random 8) collect (random 10)))
        (v (signed (pick 70000 +max-dimen+))))
    (written (format nil "\\dimen1=~Dsp \\dimen0=~D.~{~D~}\\dimen1 \\W{\\number\\dimen0}"
                     v integer digits)
             (format nil "~D" (finish-dimension
                               (let ((*arith-error* nil))
                                 (let ((value (scale-internal-dimension
                                               integer (round-decimals digits) v)))
                                   (if *arith-error* +max-dimen+ value)))
                               nil)))))

(defun packing-case ()
  (let ((excess (1+ (spread (pick 2000 8000000 500000000))))
        (total (spread (pick 2000 8000000 500000000))))
    (if (zerop (random 2))
        (written (format nil "\\setbox0=\\hbox to ~Dsp{\\hskip0sp plus ~Dsp}\\W{\\the\\badness}~
                              \\G" excess total)
                 (let ((ratio (if (zerop total) 0.0 (make-glue-ratio excess total))))
                   (format nil "~D~%~F ~D" (badness excess total)
                           (float ratio 1d0) (scale-glue ratio total))))
        (written (format nil "\\setbox0=\\hbox to 0sp{\\kern ~Dsp\\hskip0sp minus ~Dsp}~
                              \\W{\\the\\badness}\\G" excess total)
                 (let* ((overfull (< total excess))
                        (ratio (if overfull 1.0 (make-glue-ratio excess total))))
                   (format nil "~D~%~F ~D"
                           (if overfull 1000000 (badness excess total))
                           (float ratio 1d0)
                           (- excess (scale-glue ratio total))))))))

(defun minimum-integer-case ()
  (written "\\directlua{tex.dimen[0]=-2147483648}\\W{\\the\\dimen0}"
           (format nil "~Apt" (format-scaled -2147483648))))

(defparameter *preamble*
  "\\catcode123=1 \\catcode125=2 \\catcode35=6
\\directlua{tex.enableprimitives('',tex.extraprimitives())}
\\newlinechar=10
\\immediate\\openout1=out.txt
\\def\\W#1{\\immediate\\write1{#1}}
\\def\\G{\\W{\\directlua{local b=tex.box[0]
tex.sprint(string.format(\"\\csstring\\%.17g \\csstring\\%d\", b.glue_set,
node.dimensions(b.glue_set,b.glue_sign,b.glue_order,b.head)))}}}
\\hbadness=10000 \\hfuzz=16000pt
")

(defun run-luatex (body)
  (let ((directory (uiop:ensure-directory-pathname
                    (string-trim '(#\Newline)
                                 (uiop:run-program '("mktemp" "-d") :output :string)))))
    (unwind-protect
         (progn
           (with-open-file (stream (merge-pathnames "in.tex" directory) :direction :output)
             (format stream "~A~A\\end~%" *preamble* body))
           (uiop:run-program '("luatex" "--ini" "--interaction=batchmode" "in.tex")
                             :directory directory :ignore-error-status t)
           (uiop:read-file-lines (merge-pathnames "out.txt" directory)))
      (uiop:delete-directory-tree directory :validate t))))

(defun same-line-p (expected actual)
  (or (string= expected actual)
      (let ((space (position #\Space expected)))
        (and space
             (let ((*read-default-float-format* 'double-float)
                   (other (position #\Space actual)))
               (and other
                    (= (read-from-string expected t nil :end space)
                       (read-from-string actual t nil :end other))
                    (string= (subseq expected space) (subseq actual other))))))))

(defun disagreements (cases &optional (prelude ""))
  (let ((actual (run-luatex (format nil "~A~{~A~}" prelude (mapcar #'car cases)))))
    (loop for (tex . expected) in cases
          append (loop for line in (uiop:split-string expected :separator '(#\Newline))
                       for got = (pop actual)
                       unless (and got (same-line-p line got))
                         collect (list tex line got)))))

(defun luatex-available-p ()
  (handler-case (progn (uiop:run-program '("luatex" "--version")) t)
    ((or uiop:subprocess-error file-error simple-error) () nil)))

(defun batch (generator &rest arguments)
  (loop repeat *oracle-cases* collect (apply generator arguments)))

(define-test agrees-with-luatex
  (if (not (luatex-available-p))
      (skip "luatex is not on PATH")
      (let ((*random-state* (sb-ext:seed-random-state 20261223)))
        (dolist (generator '(dimension-case print-case integer-expression-case
                             dimension-expression-case register-case internal-unit-case
                             packing-case))
          (let ((wrong (disagreements (batch generator))))
            (true (null wrong) "~(~a~): ~d disagreements, first ~s"
                  generator (length wrong) (subseq wrong 0 (min 5 (length wrong))))))
        (let ((wrong (disagreements (list (minimum-integer-case)))))
          (true (null wrong) "-2^31: ~s" wrong))
        (dolist (magnification '(1440 2000 833))
          (let ((wrong (disagreements (batch #'dimension-case magnification)
                                      (format nil "\\mag=~D " magnification))))
            (true (null wrong) "mag ~d: ~d disagreements, first ~s"
                  magnification (length wrong) (subseq wrong 0 (min 5 (length wrong)))))))))
