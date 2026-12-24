(in-package :lisptex.fontlib.tests)

(defparameter *trials* (parse-integer (or (uiop:getenvp "FONTLIB_TRIALS") "150")))
(defparameter *shrink-steps* 400 "How many smaller programs to try on a counterexample.")

(defun diverges-p (steps) (not (agrees-p (program-text steps))))

(defun shrink (steps)
  (let ((budget *shrink-steps*))
    (loop
      (let ((simpler (loop for candidate in (simpler-programs steps)
                           while (plusp (decf budget))
                           when (diverges-p candidate) return candidate)))
        (if simpler (setf steps simpler) (return steps))))))

(defun check-programs (generator)
  "Whether luatex and we agree on *TRIALS* random programs. Prints the seed and a shrunk
counterexample if not."
  (let* ((seed (parse-integer (or (uiop:getenvp "FONTLIB_SEED")
                                  (princ-to-string (random 1000000 (make-random-state t))))))
         (*random-state* (sb-ext:seed-random-state seed)))
    (prog1
        (loop for i from 1 to *trials*
              for steps = (funcall generator)
              always (or (agrees-p (program-text steps) t)
                         (progn
                           (format t "~&seed ~d, case ~d~%" seed i)
                           (restart-bench *bench*)
                           (report-divergence
                            (program-text (if (diverges-p steps) (shrink steps) steps)))
                           nil)))
      (format t "~&~d programs~:{, ~d times ~a~}~%" (bench-total *bench*)
              (loop for line being the hash-keys of (bench-fatal *bench*) using (hash-value count)
                    collect (list count line))))))

(defmacro define-font-property (name &rest kinds)
  `(define-test ,name
     :parent lisptex-fontlib-suite
     (with-bench (true (check-programs (lambda () (program ',kinds)))))))

(define-font-property traditional-fonts-agree :plain)
(define-font-property wide-fonts-agree :wide)
(define-font-property math-fonts-agree :math)
(define-font-property virtual-fonts-agree :virtual)

(define-test changing-fonts-agree
  :parent lisptex-fontlib-suite
  (with-bench (true (check-programs #'changing-program))))
