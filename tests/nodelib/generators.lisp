(in-package :lisptex.nodelib.tests)

(defparameter *trials* (parse-integer (or (uiop:getenvp "NODELIB_TRIALS") "400")))

(defun step-source (step)
  (destructuring-bind (name api . numbers) step
    (format nil "{'~(~a~)','~(~a~)',~{~d~^,~}}" (substitute #\_ #\- (string name)) api numbers)))

(defun case-source (steps)
  (format nil "case{~{~a~^,~%~}}" (mapcar #'step-source steps)))

(defun step-generator (names)
  "A step called by one of NAMES. The numbers mean something in relation to the nodes there are when
the step runs, so all of them are valid and can shrink on their own. They stay below the node numbers
of case.lua, as some steps store them in tables."
  (check-it:generator
   (check-it:tuple (map (lambda (i) (elt names (mod i (length names)))) (integer 0 1000))
                   (map (lambda (direct) (if direct :direct :node)) (boolean))
                   (integer 0 999) (integer 0 999)
                   (integer 0 999) (integer 0 999))))

(defun check-steps (names &key (trials *trials*) (length 30))
  "True if luatex and lisptex agree on random sequences of the steps NAMES."
  (let ((check-it:*num-trials* trials) (check-it:*size* 1000) (check-it:*list-size* length)
        (check-it:*list-size-decay* 1.0) (last nil) (failure nil)
        (step (step-generator names)))
    (let ((passed
            (let ((check-it:*check-it-output* (make-broadcast-stream)))
              (check-it:check-it (check-it:generator (list step))
                                 (lambda (steps)
                                   (multiple-value-bind (same reference subject)
                                       (handler-bind ((error (lambda (condition)
                                                               (setf failure condition))))
                                         (transcripts-agree-p (case-source steps)))
                                     (unless same (setf last (list reference subject (case-source steps))))
                                     same))))))
      (when failure (format t "~&~a~%" failure))
      (when (and (not passed) last) (apply #'report-divergence last))
      (format t "~&~d cases, ~d lines of transcript, ~d starts of luatex, ~d hangs~%"
              (bench-cases *bench*) (bench-lines *bench*) (bench-starts *bench*)
              (bench-hangs *bench*))
      (maphash (lambda (line count) (format t "~d times ~a~%" count line)) (bench-fatal *bench*))
      (and passed (null last) (null failure)))))
