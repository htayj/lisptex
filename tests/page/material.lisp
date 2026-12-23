(in-package :lisptex.page.tests)

;;; Vertical material as trees, so that failing cases shrink:
;;;   (:box height depth width)  (:rule height depth width)  (:kern width)  (:penalty amount)
;;;   (:glue width stretch stretch-order shrink shrink-order)  (:mark class text)
;;;   (:insert class float-cost split-top-skip split-max-depth items)
;;;   (:vsplit height mode items put-back)  (:set parameter value)  (:status)
;;;   (:special text)  (:fill register), which puts an empty hbox into a box register
;;; A split-top-skip is (width stretch stretch-order shrink shrink-order) like the rest of a glue item.

(defconstant +pt+ 65536)

(defparameter *insert-classes* '(100 101 254))
(defparameter *mark-classes* '(0 1 2))

(defun random-length (low high)
  "Between LOW and HIGH points, usually a whole number of them."
  (if (chance 0.7)
      (* +pt+ (between low high))
      (between (* +pt+ low) (* +pt+ high))))

(defun random-stretch ()
  (if (chance 0.5) 0 (random-length 0 12)))

(defun random-glue-values (&key (infinite-shrink 0.03))
  (list (if (chance 0.1) (random-length -5 0) (random-length 0 12))
        (if (chance 0.05) (- (random-stretch)) (random-stretch))
        (if (chance 0.75) 0 (between 1 4))
        (random-stretch)
        (if (chance infinite-shrink) (between 1 4) 0)))

(defun random-penalty ()
  (case (random 10)
    (0 -10000)
    (1 10000)
    (2 (pick -20000 9999 -9999 0 10001))
    (3 (between -300 0))
    (t (between 0 400))))

(defun random-mark ()
  (list :mark (apply #'pick *mark-classes*) (string (code-char (between 97 122)))))

(defun random-box ()
  (list (pick :box :box :box :rule)
        (if (chance 0.05) (random-length -3 0) (random-length 0 30))
        (if (chance 0.05) (random-length -2 0) (random-length 0 6))
        (random-length 0 9)))

(defun random-simple-item (&key (infinite-shrink 0.03))
  (case (random 13)
    (12 (list :special (string (code-char (between 97 122)))))
    ((0 1 2 3) (random-box))
    ((4 5 6) (cons :glue (random-glue-values :infinite-shrink infinite-shrink)))
    (7 (list :kern (random-length -4 8)))
    ((8 9) (list :penalty (random-penalty)))
    (t (random-mark))))

(defun random-simple-items (count &rest options)
  (loop repeat count collect (apply #'random-simple-item options)))

(defun random-insert ()
  (list :insert (apply #'pick *insert-classes*)
        (pick 0 0 7 300 20000 -50)
        (random-glue-values :infinite-shrink 0)
        (if (chance 0.5) (random-length 0 4) arith:+max-dimen+)
        (random-simple-items (between 0 5))))

(defun random-vsplit ()
  (list :vsplit (random-length 0 60) (pick :exactly :exactly :additional)
        (random-simple-items (between 0 7)) (chance 0.5)))

(defun random-setting ()
  (let ((class (apply #'pick *insert-classes*)))
    (case (random 6)
      (0 (list :set :vsize (random-length 20 200)))
      (1 (list :set :max-depth (random-length 0 5)))
      (2 (list :set :holding-inserts (pick 0 1)))
      (3 (list :set (list :count class) (pick 1000 500 0 2000 -300 333)))
      (4 (list :set (list :dimen class) (random-length 0 120)))
      (t (list :set :split-max-depth (random-length 0 4))))))

(defun random-item ()
  (case (random 20)
    (6 (if (chance 0.2)
           (list :fill (apply #'pick 255 *insert-classes*))
           (random-simple-item)))
    ((0 1 2) (random-insert))
    (3 (random-vsplit))
    (4 (random-setting))
    (5 '(:status))
    (t (random-simple-item))))

(defun random-insert-class (class)
  "The class and its \\count, \\dimen and \\skip."
  (list class
        (pick 1000 1000 500 0 2000 -300 333)
        (if (chance 0.3) arith:+max-dimen+ (random-length 0 120))
        (random-glue-values :infinite-shrink 0.05)))

(defun random-output ()
  "How the output routine ends: (:none), (:consume void-inserts reset-cycles) or
(:reinsert times vsize void-inserts)."
  (case (random 6)
    ((0 1) '(:none))
    (2 (list :reinsert (between 1 3) (random-length 20 300) (chance 0.5)))
    (t (list :consume (chance 0.7) (chance 0.8)))))

(defun random-case ()
  (list :vsize (random-length 20 200)
        :max-depth (pick 0 (random-length 0 5) (random-length -2 0) arith:+max-dimen+)
        :top-skip (random-glue-values :infinite-shrink 0)
        :split-top-skip (random-glue-values :infinite-shrink 0)
        :split-max-depth (pick arith:+max-dimen+ (random-length 0 4))
        :holding-inserts (pick 0 0 0 1)
        :saving-vdiscards (pick 0 0 1)
        :max-dead-cycles (pick 25 2 0)
        :classes (mapcar #'random-insert-class *insert-classes*)
        :output (random-output)
        :items (loop repeat (between 1 40) collect (random-item))))

(defun simpler-item (item)
  (case (first item)
    (:insert
     (destructuring-bind (class cost skip depth items) (rest item)
       (append (mapcar (lambda (shorter) (list :insert class cost skip depth shorter))
                       (shorter-lists items))
               (unless (eql cost 0) (list (list :insert class 0 skip depth items)))
               (unless (equal skip '(0 0 0 0 0))
                 (list (list :insert class cost '(0 0 0 0 0) depth items))))))
    (:vsplit
     (destructuring-bind (height mode items back) (rest item)
       (append (mapcar (lambda (shorter) (list :vsplit height mode shorter back))
                       (shorter-lists items))
               (when back (list (list :vsplit height mode items nil))))))
    (:glue
     (unless (equal (rest item) '(0 0 0 0 0))
       (list (list :glue (second item) 0 0 0 0) '(:glue 0 0 0 0 0))))
    (t nil)))

(defun simpler-case (case)
  (let ((items (getf case :items)))
    (flet ((with (key value)
             (let ((copy (copy-list case)))
               (setf (getf copy key) value)
               copy)))
      (append (mapcar (lambda (shorter) (with :items shorter)) (shorter-lists items))
              (mapcar (lambda (simpler) (with :items simpler))
                      (simpler-elements items #'simpler-item))
              (loop for (key plain) in '((:output (:none)) (:holding-inserts 0)
                                         (:saving-vdiscards 0) (:top-skip (0 0 0 0 0))
                                         (:split-top-skip (0 0 0 0 0)) (:max-dead-cycles 25)
                                         (:split-max-depth #.arith:+max-dimen+))
                    unless (equal (getf case key) plain)
                      collect (with key plain))))))

;;; Nodes

(defun make-spacing (node values)
  (destructuring-bind (width stretch stretch-order shrink shrink-order) values
    (setf (spacing-width node) width
          (spacing-stretch node) stretch
          (spacing-stretch-order node) stretch-order
          (spacing-shrink node) shrink
          (spacing-shrink-order node) shrink-order)
    node))

(defun make-spec (values)
  (make-spacing (new-spec) values))

(defun simple-node (item)
  (ecase (first item)
    (:box
     (let ((box (new-node +hlist+ 2)))
       (setf (box-height box) (second item) (box-depth box) (third item)
             (box-width box) (fourth item) (box-direction box) 0)
       box))
    (:rule
     (let ((rule (new-rule)))
       (setf (rule-height rule) (second item) (rule-depth rule) (third item)
             (rule-width rule) (fourth item) (rule-direction rule) 0)
       rule))
    (:glue (make-spacing (new-node +glue+) (rest item)))
    (:kern (new-kern (second item) 1))
    (:penalty (new-penalty (second item)))
    (:special
     (let ((special (new-node +whatsit+ +special-whatsit+)))
       (setf (write-whatsit-tokens special) (second item))
       special))
    (:mark
     (let ((mark (new-node +mark+)))
       (setf (mark-class mark) (second item) (mark-tokens mark) (third item))
       mark))))

(defun link (nodes)
  (loop for (a b) on nodes while b do (couple-nodes a b))
  (first nodes))

(defun simple-list (items)
  (link (mapcar #'simple-node items)))

(defun list-nodes (head)
  (loop for node = head then (node-next node) while node collect node))

;;; TeX source

(defun glue-source (values)
  (destructuring-bind (width stretch stretch-order shrink shrink-order) values
    (flet ((part (amount order)
             (if (zerop order)
                 (format nil "~dsp" amount)
                 (format nil "~afi~a" (arith:format-scaled amount)
                         (subseq "lll" 0 (1- order))))))
      (format nil "~dsp plus ~a minus ~a" width (part stretch stretch-order)
              (part shrink shrink-order)))))

(defconstant +ignore-depth+ -65536000)

(defun simple-source (item)
  (ecase (first item)
    (:box (format nil "\\setbox9\\hbox{}\\ht9=~dsp \\dp9=~dsp \\wd9=~dsp \\prevdepth=~dsp \\box9 "
                  (second item) (third item) (fourth item) +ignore-depth+))
    (:rule (format nil "\\hrule height ~dsp depth ~dsp width ~dsp " (second item) (third item)
                   (fourth item)))
    (:glue (format nil "\\vskip ~a " (glue-source (rest item))))
    (:kern (format nil "\\kern ~dsp " (second item)))
    (:penalty (format nil "\\penalty ~d " (second item)))
    (:special (format nil "\\special{~a}" (second item)))
    (:mark (format nil "\\marks ~d{~a}" (second item) (third item)))))

(defun simple-sources (items)
  (format nil "~{~a~}" (mapcar #'simple-source items)))
