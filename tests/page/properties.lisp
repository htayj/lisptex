(in-package :lisptex.page.tests)

(defun trials (name default)
  (parse-integer (or (uiop:getenv name) default)))

(defun model-trials () (trials "LISPTEX_PAGE_TRIALS" "300"))

;;; The break chosen is the cheapest one, against a model that measures every candidate afresh

(defun random-breakable-items ()
  (random-simple-items (between 0 14) :infinite-shrink 0))

(defun random-split-case ()
  (list (random-breakable-items) (random-length 0 80)
        (pick arith:+max-dimen+ (random-length 0 5) (random-length -2 0))))

(defun split-agrees-p (case)
  (destructuring-bind (items height max-depth) case
    (let* ((builder (make-page-builder (make-instance 'simple-host)))
           (nodes (mapcar #'simple-node items))
           (break (vert-break builder (link nodes) height max-depth))
           (ours (list (if break (position break nodes) (length nodes))
                       (best-height-plus-depth builder)))
           (theirs (multiple-value-list (best-break items height max-depth))))
      (or (equal ours (subseq theirs 0 2))
          (progn (setf *difference* (list :case case :builder ours :model theirs)) nil)))))

(p:define-test vert-break-finds-the-cheapest-break
  (agrees (lambda (cases) (every #'split-agrees-p cases))
          (make-instance 'batch-generator :make #'random-split-case
                                          :simplify (lambda (case)
                                                      (mapcar (lambda (items)
                                                                (cons items (rest case)))
                                                              (shorter-lists (first case))))
                                          :size (model-trials))))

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

(defun pages-agree-p (case)
  (destructuring-bind (items vsize max-depth top-skip) case
    (let* ((all (append items '((:penalty -1073741824))))
           (ours (built-pages all vsize max-depth top-skip))
           (theirs (model-pages all vsize max-depth top-skip)))
      (or (equal ours theirs)
          (progn (setf *difference* (list :case case :builder ours :model theirs)) nil)))))

(p:define-test page-breaks-are-the-cheapest
  (agrees (lambda (cases) (every #'pages-agree-p cases))
          (make-instance 'batch-generator :make #'random-page-case
                                          :simplify (lambda (case)
                                                      (mapcar (lambda (items)
                                                                (cons items (rest case)))
                                                              (shorter-lists (first case))))
                                          :size (model-trials))))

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
  (agrees (lambda (cases)
            (loop for case in cases
                  for failure = (conservation-failure case)
                  never (when failure (setf *difference* (list :case case :failure failure)))))
          (make-instance 'batch-generator :make #'random-conserving-case :simplify #'simpler-case
                                          :size (model-trials))))

(defun split-conservation-failure (case)
  (destructuring-bind (items height max-depth) case
    (let* ((host (make-instance 'simple-host
                                :parameters (list :split-max-depth max-depth
                                                  :saving-vdiscards (random 2))))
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
  (agrees (lambda (cases)
            (loop for case in cases
                  for failure = (split-conservation-failure case)
                  never (when failure (setf *difference* (list :case case :failure failure)))))
          (make-instance 'batch-generator :make #'random-split-case :simplify (constantly '())
                                          :size (model-trials))))
