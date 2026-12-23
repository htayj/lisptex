(in-package :lisptex.page.tests)

(defun trials (name default)
  (parse-integer (or (uiop:getenv name) default)))

(defun model-trials () (trials "LISPTEX_PAGE_TRIALS" "300"))

;;; Every case has a deadline. A judge takes a case and returns NIL if it is right, or a report: a
;;; plist with the :CASE. A report with :INCONCLUSIVE says that there was no answer in time or at
;;; all, which a busy host can cause too, so such a case gets a second try.

(defparameter *case-seconds* (trials "LISPTEX_PAGE_CASE_SECONDS" "5"))
(defvar *judge-seconds* *case-seconds* "The deadline of a whole judgement.")
(defparameter *shrink-seconds* (trials "LISPTEX_PAGE_SHRINK_SECONDS" "120"))

(defparameter *failure-log* "page-failures.log")

(defun scratch-file (name)
  (merge-pathnames name (uiop:temporary-directory)))

(defun write-form (path form if-exists)
  (with-open-file (s path :direction :output :if-exists if-exists :if-does-not-exist :create)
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

(defmacro with-deadline ((seconds case what) &body body)
  "The report BODY returns, or an inconclusive one if it takes longer than SECONDS."
  (let ((frames (gensym)))
    `(let ((,frames '()))
       (handler-case
           (handler-bind ((sb-ext:timeout (lambda (condition)
                                            (declare (ignore condition))
                                            (setf ,frames (frame-names)))))
             (sb-ext:with-timeout ,seconds ,@body))
         (sb-ext:timeout ()
           (list :case ,case :inconclusive ,what :seconds ,seconds :frames ,frames))))))

(defparameter *running-case-file*
  (format nil "page-running-~36r.lisp" (random (ash 1 62) (make-random-state t)))
  "Holds the case being judged, and stays behind if the process dies of it.")

(defun failure-report (judge case)
  (flet ((try ()
           (handler-case (with-deadline (*judge-seconds* case :judge) (funcall judge case))
             (serious-condition (condition)
               (list :case case :signaled (princ-to-string condition))))))
    (write-form (scratch-file *running-case-file*) case :supersede)
    (let ((report (try)))
      (when (getf report :inconclusive)
        (log-report :no-answer report)
        (setf report (try)))
      report)))

(defclass judged-batch (batch-generator) ()
  (:documentation "A batch whose shrinking starts from the one case that failed. Cutting down the
batch instead runs all of it some two hundred times if the failure does not come back."))

(defmethod c:shrink ((generator judged-batch) test)
  (let* ((found *difference*)
         (best (getf found :case))
         (deadline (+ (get-internal-real-time)
                      (* *shrink-seconds* internal-time-units-per-second))))
    (log-report :found found)
    (flet ((fails-p (case) (not (funcall test (list case)))))
      (cond ((fails-p best)
             (loop for simpler = (find-if (lambda (case)
                                            (and (< (get-internal-real-time) deadline)
                                                 (fails-p case)))
                                          (funcall (batch-simplify generator) best))
                   while simpler do (setf best simpler)))
            (t (setf *difference* (list* :not-reproduced t found)))))
    (log-report :shrunk *difference*)
    (setf (c:cached-value generator) (list best))))

(defun every-case-right-p (judge cases)
  (unwind-protect
       (loop for case in cases
             for report = (failure-report judge case)
             never (when report (setf *difference* report)))
    (uiop:delete-file-if-exists (scratch-file *running-case-file*))))

(defmacro all-right (judge make simplify size)
  "Test that JUDGE finds nothing wrong with SIZE cases from MAKE."
  `(agrees (lambda (cases) (every-case-right-p ,judge cases))
           (make-instance 'judged-batch :make ,make :simplify ,simplify :size ,size)))

;;; The break chosen is the cheapest one, against a model that measures every candidate afresh

(defun random-breakable-items ()
  (random-simple-items (between 0 14) :infinite-shrink 0))

(defun random-split-case ()
  (list (random-breakable-items) (random-length 0 80)
        (pick arith:+max-dimen+ (random-length 0 5) (random-length -2 0))))

(defun split-difference (case)
  (destructuring-bind (items height max-depth) case
    (let* ((builder (make-page-builder (make-instance 'simple-host)))
           (nodes (mapcar #'simple-node items))
           (break (vert-break builder (link nodes) height max-depth))
           (ours (list (if break (position break nodes) (length nodes))
                       (best-height-plus-depth builder)))
           (theirs (multiple-value-list (best-break items height max-depth))))
      (unless (equal ours (subseq theirs 0 2))
        (list :case case :builder ours :model theirs)))))

(defun shorter-first-list (case)
  (mapcar (lambda (items) (cons items (rest case))) (shorter-lists (first case))))

(p:define-test vert-break-finds-the-cheapest-break
  (all-right #'split-difference #'random-split-case #'shorter-first-list (model-trials)))

(defun random-page-case ()
  (list (random-breakable-items) (random-length 10 120)
        (pick arith:+max-dimen+ (random-length 0 5) (random-length -2 0))
        (random-glue-values :infinite-shrink 0)))

(defun built-pages (items vsize max-depth top-skip)
  "The pages the builder ships for ITEMS followed by a forced break, as positions in ITEMS."
  (let* ((case (list :vsize vsize :max-depth max-depth :top-skip top-skip
                     :split-top-skip '(0 0 0 0 0) :split-max-depth 0 :holding-inserts 0
                     :saving-vdiscards 0 :max-dead-cycles 25 :classes '() :output '(:none)))
         (nodes (mapcar #'simple-node items))
         (pages '())
         (driver (make-case-driver
                  case :shipper (lambda (driver box)
                                  (declare (ignore driver))
                                  (push (loop for node in (list-nodes (box-list box))
                                              for position = (position node nodes)
                                              when position collect position)
                                        pages)))))
    (dolist (node nodes) (feed-node driver node nil))
    (build driver :end)
    (nreverse pages)))

(defun pages-difference (case)
  (destructuring-bind (items vsize max-depth top-skip) case
    (let* ((all (append items '((:penalty -1073741824))))
           (ours (built-pages all vsize max-depth top-skip))
           (theirs (model-pages all vsize max-depth top-skip)))
      (unless (equal ours theirs)
        (list :case case :builder ours :model theirs)))))

(p:define-test page-breaks-are-the-cheapest
  (all-right #'pages-difference #'random-page-case #'shorter-first-list (model-trials)))

;;; No node is lost or duplicated

(defun deep-nodes (head)
  "The nodes of a vertical list with those inside insertions and boxes."
  (loop for node in (list-nodes head)
        collect node
        when (ins-p node) append (deep-nodes (ins-list node))
        when (and (box-p node) (box-list node)) append (deep-nodes (box-list node))))

(defun conservation-failure (case)
  "NIL if every node made for CASE ends up in exactly one place: a page, an insertion box, the
lists the builder keeps, or freed."
  (let* ((made (make-hash-table :test 'eq))
         (kept '())
         (driver nil))
    (labels ((keep (head) (setf kept (append (deep-nodes head) kept)))
             (take-register (number)
               (let ((box (box-register (driver-host driver) number)))
                 (when box
                   (keep (box-list box))
                   (setf (box-list box) nil
                         (box-register (driver-host driver) number) nil))))
             (output (driver)
               (take-register 255)
               (dolist (class (case-classes case)) (take-register class))
               (keep (take-page-discards (driver-builder driver)))
               (setf (dead-cycles (driver-builder driver)) 0)
               nil)
             (ship (driver box)
               (declare (ignore driver))
               (keep (box-list box))))
      (setf driver (make-case-driver case :output-body #'output :shipper #'ship))
      (let ((builder (driver-builder driver)))
        (dolist (item (getf case :items))
          (case (first item)
            ((:vsplit :status) nil)
            (:insert
             (let ((node (insert-node driver item)))
               (dolist (inner (deep-nodes node)) (setf (gethash inner made) item))
               (feed-node driver node :insert)))
            (:set (feed driver item))
            (t
             (let ((node (simple-node item)))
               (setf (gethash node made) item)
               (feed-node driver node (case (first item) (:box :box) (:penalty :penalty)))))))
        (finish-job driver)
        (keep (page-list builder))
        (keep (contribution-list builder))
        (keep (take-page-discards builder))
        (dolist (class (case-classes case)) (take-register class))
        (let ((seen (make-hash-table :test 'eq)))
          (or (loop for node in kept
                    when (gethash node seen) return (list :duplicated node (gethash node made))
                    when (node-freed node) return (list :freed-but-kept node (gethash node made))
                    do (setf (gethash node seen) t))
              (loop for node being the hash-keys of made using (hash-value item)
                    for holds = (gethash node seen)
                    unless (if (node-freed node)
                               (not (or (box-p node) (rule-p node) (mark-p node) (whatsit-p node)))
                               holds)
                      return (list :lost node item))))))))

(defun reported (failure)
  (lambda (case)
    (let ((found (funcall failure case)))
      (when found (list :case case :failure found)))))

(defun random-conserving-case ()
  (let ((case (random-case)))
    (setf (getf case :output) (pick '(:none) '(:consume t t))
          (getf case :items)
          (remove-if (lambda (item)
                       (or (member (first item) '(:vsplit :status :fill))
                           (and (eq (first item) :glue) (plusp (sixth item)))))
                     (getf case :items)))
    case))

(p:define-test no-node-is-lost-or-duplicated
  (all-right (reported #'conservation-failure) #'random-conserving-case #'simpler-case
             (model-trials)))

(defun split-conservation-failure (case)
  (destructuring-bind (items height max-depth saving-vdiscards) case
    (let* ((host (make-instance 'simple-host
                                :parameters (list :split-max-depth max-depth
                                                  :saving-vdiscards saving-vdiscards)))
           (builder (make-page-builder host))
           (nodes (mapcar #'simple-node items)))
      (setf (box-register host 1) (pack:vpack (builder-packer builder) (link nodes)))
      (let* ((top (vsplit builder 1 height))
             (rest (box-register host 1))
             (kept (append (list-nodes (box-list top)) (and rest (list-nodes (box-list rest)))
                           (list-nodes (split-discards builder)))))
        (cond ((/= (length kept) (length (remove-duplicates kept))) :duplicated)
              ((find-if #'node-freed kept) :freed-but-kept)
              ((find-if (lambda (node)
                          (if (node-freed node)
                              (or (box-p node) (rule-p node) (mark-p node)
                                  (plusp (parameter host :saving-vdiscards)))
                              (not (member node kept))))
                        nodes)
               :lost))))))

(p:define-test vsplit-keeps-every-node
  (all-right (reported #'split-conservation-failure)
             (lambda () (append (random-split-case) (list (random 2))))
             #'shorter-first-list (model-trials)))
