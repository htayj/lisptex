(defpackage :lisptex.nodes.tests
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:p :parachute) (:c :check-it)))
(in-package :lisptex.nodes.tests)

(defclass batch-generator (c::generator)
  ((make :initarg :make :reader batch-make)
   (simplify :initarg :simplify :reader batch-simplify)
   (size :initarg :size :reader batch-size))
  (:documentation "Lists of SIZE cases from MAKE. A failing batch is cut down to a few cases, and
those are simplified with the candidates SIMPLIFY proposes for one case."))

(defmethod c:generate ((generator batch-generator))
  (loop repeat (batch-size generator) collect (funcall (batch-make generator))))

(defparameter *shrink-limit* 600 "Runs of the reference one shrink may cost.")

(defun without-range (list start end)
  (append (subseq list 0 start) (nthcdr end list)))

(defun shorter-lists (list)
  "LIST without ever smaller pieces, largest first."
  (loop for piece = (ceiling (length list) 2) then (floor piece 2)
        while (plusp piece)
        append (loop for start from 0 below (length list) by piece
                     collect (without-range list start (min (length list) (+ start piece))))))

(defun simpler-elements (list simplify)
  (loop for element in list
        for i from 0
        append (loop for simpler in (funcall simplify element)
                     collect (append (subseq list 0 i) (list simpler) (nthcdr (1+ i) list)))))

(defmethod c:shrink ((generator batch-generator) test)
  (let ((best (c:cached-value generator)) (runs 0))
    (flet ((fails-p (candidate)
             (and candidate
                  (< runs *shrink-limit*)
                  (progn (incf runs) (not (funcall test candidate))))))
      (loop for simpler = (or (find-if #'fails-p (shorter-lists best))
                              (find-if #'fails-p
                                       (simpler-elements best (batch-simplify generator))))
            while simpler do (setf best simpler)))
    (setf (c:cached-value generator) best)))

(defun holds-p (generator property &key (trials 1))
  (let ((c:*num-trials* trials)
        (c:*check-it-output* *error-output*))
    (c:check-it generator property)))

(defvar *difference* nil "The last pair of reports that differed.")

(defmacro agrees (property generator &key (trials 1))
  "Test that PROPERTY holds, reporting the difference it stored for the smallest failure."
  `(let ((*difference* nil))
     (let ((holds (holds-p ,generator ,property :trials ,trials)))
       (p:is equal nil *difference*)
       (p:true holds "the property failed or signaled an error, see the output above"))))

(defun trials ()
  (parse-integer (or (uiop:getenv "LISPTEX_NODES_TRIALS") "8")))

(defun simpler-integers (n)
  (remove-duplicates (remove n (list 0 (signum n) (truncate n 2) (- n (signum n))))))

(defun pick (&rest choices)
  (nth (random (length choices)) choices))

(defun chance (probability)
  (< (random 1.0) probability))

(defun between (low high)
  (+ low (random (1+ (- high low)))))
