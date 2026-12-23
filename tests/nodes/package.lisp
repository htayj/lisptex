(defpackage :lisptex.nodes.tests
  (:use :common-lisp :lisptex.nodes)
  (:local-nicknames (:p :parachute) (:c :check-it)))
(in-package :lisptex.nodes.tests)

(defclass batch-generator (c::generator)
  ((make :initarg :make :reader batch-make)
   (simplify :initarg :simplify :reader batch-simplify)
   (size :initarg :size :reader batch-size))
  (:documentation "Lists of SIZE cases from MAKE. Shrinking starts from the one case that failed, the
:CASE of *DIFFERENCE*, and simplifies it with the candidates SIMPLIFY proposes. If that case does not
fail alone, the batch is cut down, provided it fails again."))

(defvar *difference* nil
  "What was wrong with the last case that failed: a plist with the :CASE.")

(defun seconds-setting (name default)
  (parse-integer (or (uiop:getenvp name) default)))

(defparameter *case-seconds* (seconds-setting "LISPTEX_CASE_SECONDS" "10")
  "The deadline of one case, without what the reference needs for it.")
(defparameter *shrink-seconds* (seconds-setting "LISPTEX_SHRINK_SECONDS" "120"))
(defparameter *luatex-seconds* 120 "The wall-clock limit of one run of LuaTeX.")
(defparameter *shrinking-luatex-seconds* 20 "The same for the few cases of a shrinking step.")
(defparameter *failure-log* "test-failures.log")
(defparameter *running-case-file*
  (format nil "test-running-~36r.lisp" (random (ash 1 62) (make-random-state t)))
  "Holds the case being judged, and stays behind if the process dies of it.")

(defmethod c:generate ((generator batch-generator))
  (loop repeat (batch-size generator) collect (funcall (batch-make generator))))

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

;;; Every case has a deadline. A judge returns NIL if a case is right, or a report: a plist with the
;;; :CASE. A report with :INCONCLUSIVE says that there was no answer in time, which a busy host can
;;; cause too, so such a case gets a second try.

(defun scratch-file (name)
  (merge-pathnames name (uiop:temporary-directory)))

(defun write-form (path form if-exists)
  (with-open-file (s path :direction :output :if-exists if-exists :if-does-not-exist :create
                          :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*print-readably* nil) (*print-circle* t))
        (format s "~s~%" form)))))

(defun log-report (stage report)
  (let ((path (scratch-file *failure-log*)))
    (write-form path (list* :stage stage :time (get-universal-time) report) :append)
    (format *error-output* "~&~(~a~) case written to ~a~%" stage (namestring path))))

(defun frame-names (&optional (count 30))
  "The functions on the stack, without their arguments, which may be circular lists."
  (let ((names '()))
    (sb-debug:map-backtrace
     (lambda (frame)
       (push (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)) names))
     :count count)
    (nreverse names)))

(defmacro with-deadline ((seconds case) &body body)
  "The report BODY returns, or an inconclusive one if it takes longer than SECONDS."
  (let ((frames (gensym)))
    `(let ((,frames '()))
       (handler-case
           (handler-bind ((sb-ext:timeout (lambda (condition)
                                            (declare (ignore condition))
                                            (setf ,frames (frame-names)))))
             (sb-ext:with-timeout ,seconds ,@body))
         (sb-ext:timeout ()
           (list :case ,case :inconclusive t :seconds ,seconds :frames ,frames))))))

(defun failure-report (judge case seconds)
  "What JUDGE, a function of no arguments, finds wrong with CASE."
  (flet ((try ()
           (handler-case (with-deadline (seconds case) (funcall judge))
             (serious-condition (condition)
               (list :case case :signaled (princ-to-string condition))))))
    (write-form (scratch-file *running-case-file*) case :supersede)
    (let ((report (try)))
      (when (getf report :inconclusive)
        (log-report :no-answer report)
        (setf report (try)))
      report)))

(defun every-result-right-p (judge cases results &key (seconds *case-seconds*))
  "Whether JUDGE, a function of a case and of what the reference made of it, returns NIL for all
CASES. Store the first report it returns. The result is NIL if the reference stopped before it."
  (unwind-protect
       (loop for case in cases
             for theirs = (pop results)
             for report = (failure-report (lambda () (funcall judge case theirs)) case seconds)
             never (when report (setf *difference* report)))
    (uiop:delete-file-if-exists (scratch-file *running-case-file*))))

(defun every-case-right-p (judge cases &key (seconds *case-seconds*))
  "The same for a JUDGE that needs no results or gets them itself."
  (every-result-right-p (lambda (case theirs)
                          (declare (ignore theirs))
                          (funcall judge case))
                        cases '() :seconds seconds))

(defun same-as-luatex (compute)
  "The judge that wants COMPUTE to make of a case what LuaTeX did."
  (lambda (case theirs)
    (let ((ours (funcall compute case)))
      (unless (equal ours theirs)
        (list :case case :luatex theirs :lisptex ours)))))

(defmethod c:shrink ((generator batch-generator) test)
  (let* ((found *difference*)
         (batch (c:cached-value generator))
         (deadline (+ (get-internal-real-time)
                      (* *shrink-seconds* internal-time-units-per-second)))
         (*luatex-seconds* (min *luatex-seconds* *shrinking-luatex-seconds*)))
    (log-report :found found)
    (labels ((fails-p (cases) (not (funcall test cases)))
             (simpler-failure (candidates)
               (find-if (lambda (cases)
                          (and cases (< (get-internal-real-time) deadline) (fails-p cases)))
                        candidates))
             (simplified (cases)
               (loop for simpler = (or (simpler-failure (shorter-lists cases))
                                       (simpler-failure
                                        (simpler-elements cases (batch-simplify generator))))
                     while simpler do (setf cases simpler))
               cases))
      (let* ((alone (and (getf found :case) (list (getf found :case))))
             (start (find-if #'fails-p (remove nil (list alone batch)))))
        (setf (c:cached-value generator)
              (cond (start (simplified start))
                    (t (setf *difference* (list* :not-reproduced t found))
                       (or alone batch))))
        (log-report :shrunk *difference*)
        (c:cached-value generator)))))

(defun holds-p (generator property &key (trials 1))
  (let ((c:*num-trials* trials)
        (c:*check-it-output* *error-output*))
    (c:check-it generator property)))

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
