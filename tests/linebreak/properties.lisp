(in-package :lisptex.linebreak.tests)

(defclass case-generator (c::generator)
  ((make :initarg :make :reader generator-make))
  (:documentation "Paragraphs from MAKE, shrunk by dropping items and resetting parameters."))

(defmethod c:generate ((generator case-generator))
  (funcall (generator-make generator)))

(defmethod c:shrink ((generator case-generator) test)
  (setf (c:cached-value generator)
        (shrink-case (c:cached-value generator)
                     (lambda (candidate) (not (funcall test candidate))))))

(defvar *counterexample* nil "What the last failing property saw.")

(defmacro holds (property make &key (trials 100))
  "Test PROPERTY on TRIALS paragraphs from MAKE, reporting the shrunk counterexample."
  `(let ((*counterexample* nil)
         (c:*num-trials* ,trials)
         (c:*check-it-output* *error-output*))
     (let ((holds (c:check-it (make-instance 'case-generator :make ,make) ,property)))
       (p:is equal nil *counterexample*)
       (p:true holds))))

(defun broken (case)
  "The result of breaking CASE and the lines made."
  (let ((builder (make-builder (case-params case)))
        (*lua-setters* nil))
    (values (handler-bind ((warning #'muffle-warning))
              (line-break (build-list (case-items case)) (build-parameters (case-params case))
                          builder))
            (builder-list builder))))

(defun count-lines (list)
  (let ((count 0))
    (do-nodes (node list count)
      (when (= (node-id node) +hlist+) (incf count)))))

(defvar *model-verdicts* 0 "How many paragraphs the model had an expectation for.")

(defun optimal-p (case)
  (let ((expected (and (model-covers-p case) (model-expectation case))))
    (or (null expected)
        (multiple-value-bind (result lines) (broken case)
          (incf *model-verdicts*)
          (let ((actual (list (result-demerits result) (result-looseness result))))
            (or (and (equal expected actual)
                     (= (result-prev-graf result) (count-lines lines)))
                (progn (setf *counterexample*
                             (list :expected expected :actual actual
                                   :lines (count-lines lines) :case case))
                       nil)))))))

(p:define-test demerits-are-minimal
  (let ((*model-verdicts* 0))
    (holds #'optimal-p (lambda () (random-model-case)) :trials (trials 400))
    (p:true (> *model-verdicts* (trials 200)))))

(p:define-test looseness-picks-the-nearest-line-count
  (let ((*model-verdicts* 0))
    (holds #'optimal-p (lambda () (random-model-case (pick 1 -1 1 -1 2 -2)))
           :trials (trials 1500))
    (format t "~&looseness: the model judged ~d paragraphs~%" *model-verdicts*)
    (p:true (> *model-verdicts* (trials 40)))))

(defun lines-fill-their-width-p (case)
  "Every line is packed to the width its number calls for, and a line with finite glue only
is set to exactly that width."
  (multiple-value-bind (result lines) (broken case)
    (declare (ignore result))
    (let ((line 0) (params (case-params case)))
      (do-nodes (node lines t)
        (when (= (node-id node) +hlist+)
          (incf line)
          (unless (= (box-width node) (model-line-width params line))
            (setf *counterexample* (list :line line :width (box-width node) :case case))
            (return nil)))))))

(p:define-test lines-have-the-width-of-their-number
  (holds #'lines-fill-their-width-p (lambda () (random-model-case)) :trials (trials 200)))

(defun nothing-lost-p (case)
  "Breaking keeps every glyph, in order; only discretionary texts not taken disappear."
  (flet ((glyphs-of-items (items)
           (loop for item in items
                 when (eq (first item) :g) collect (third item)))
         (glyphs-of-lines (lines)
           (let ((chars '()))
             (labels ((walk (list)
                        (do-nodes (node list)
                          (cond ((glyph-p node) (push (glyph-char node) chars))
                                ((= (node-id node) +hlist+) (walk (box-list node)))))))
               (walk lines))
             (nreverse chars))))
    (let ((plain (remove :disc (case-items case) :key #'first)))
      (multiple-value-bind (result lines)
          (broken (list :items plain :params (case-params case)))
        (declare (ignore result))
        (or (equal (glyphs-of-items plain) (glyphs-of-lines lines))
            (progn (setf *counterexample* case) nil))))))

(p:define-test no-glyph-is-lost-or-reordered
  (holds #'nothing-lost-p (lambda () (random-case)) :trials (trials 200)))

(defvar *orphaned-seconds* 0 "How many second discretionaries started a line.")

(defun seconds-follow-firsts-p (case)
  "A second discretionary whose first one took the break is an ordinary one afterwards, which no
display of the lines shows. One that took the break itself keeps its first one on the line, with
its own replacement text in between."
  (multiple-value-bind (result lines) (broken case)
    (declare (ignore result))
    (do-nodes (line lines t)
      (when (= (node-id line) +hlist+)
        (let ((first-seen nil) (at-start t))
          (do-nodes (node (box-list line))
            (when (disc-p node)
              (case (node-subtype node)
                (4 (setf first-seen t))
                (5 (unless first-seen
                     (setf *counterexample* (list :case case))
                     (return-from seconds-follow-firsts-p nil))
                 (setf first-seen nil))
                (3 (when at-start (incf *orphaned-seconds*)))))
            (unless (or (local-par-p node) (glue-p node))
              (setf at-start nil))))))))

(p:define-test a-second-discretionary-needs-its-first
  (let ((*orphaned-seconds* 0))
    (holds #'seconds-follow-firsts-p (lambda () (random-pair-case)) :trials (trials 200))
    (p:true (plusp *orphaned-seconds*))))
