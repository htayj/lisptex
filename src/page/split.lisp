(in-package :lisptex.page)

(defun box-or-rule-p (node)
  (<= (node-id node) +rule+))

(defun precedes-break-p (node)
  (< (node-id node) +math+))

(defun discardable-p (node)
  (<= +glue+ (node-id node) +penalty+))

(defun rise-of (node)
  "The height of a box or rule."
  (if (rule-p node) (rule-height node) (box-height node)))

(defun drop-of (node)
  (if (rule-p node) (rule-depth node) (box-depth node)))

(defun prune-page-top (builder list &key split-top-skip keep-discards)
  "The vertical list LIST without the glue, kerns and penalties before its first box or rule,
which gets glue in front that puts its baseline SPLIT-TOP-SKIP below the top. The nodes removed
are flushed, or appended to the split discards if KEEP-DISCARDS."
  (let* ((head (new-node +temp+))
         (previous head)
         (last-discard nil)
         (node list))
    (setf (node-next head) list)
    (loop while node
          do (cond ((box-or-rule-p node)
                    (let ((glue (parameter-glue split-top-skip +split-top-skip-code+)))
                      (setf (node-next previous) glue
                            (node-next glue) node
                            (spacing-width glue) (if (> (spacing-width glue) (rise-of node))
                                                     (int- (spacing-width glue) (rise-of node))
                                                     0)
                            node nil)))
                   ((discardable-p node)
                    (let ((discard node))
                      (setf node (node-next discard)
                            (node-next discard) nil
                            (node-next previous) node)
                      (cond ((not keep-discards) (flush-node-list discard))
                            ((null (builder-split-discards builder))
                             (setf (builder-split-discards builder) discard
                                   last-discard discard))
                            (t
                             (setf (node-next last-discard) discard
                                   last-discard discard)))))
                   ((member (node-id node) '(#.+boundary+ #.+whatsit+ #.+mark+ #.+ins+))
                    (setf previous node
                          node (node-next node)))
                   (t (error "This can't happen (pruning)"))))
    (prog1 (node-next head)
      (setf (node-next head) nil)
      (flush-node head))))

(defun split-badness (heights goal)
  "The badness of a box of height GOAL made of material measured in HEIGHTS, or +AWFUL-BAD+ if it
does not fit."
  (declare (type (simple-array halfword (8)) heights))
  (let ((height (aref heights 1)))
    (cond ((< height goal)
           (if (loop for order from 3 to 6 thereis (/= 0 (aref heights order)))
               0
               (arith:badness (int- goal height) (aref heights 2))))
          ((> (int- height goal) (aref heights 7)) +awful-bad+)
          (t (arith:badness (int- height goal) (aref heights 7))))))

(defun break-cost (badness penalty)
  (cond ((>= badness +awful-bad+) badness)
        ((<= penalty +eject-penalty+) penalty)
        ((< badness arith:+inf-bad+) (+ badness penalty))
        (t +deplorable+)))

(defun break-penalty-in-list (node previous)
  "The penalty of a break at NODE inside a list being split, or NIL if it is not a legal one."
  (case (node-id node)
    (#.+glue+ (and (precedes-break-p previous) 0))
    (#.+kern+ (and (node-next node) (glue-p (node-next node)) 0))
    (#.+penalty+ (penalty-amount node))))

(defun vert-break (builder list height max-depth)
  "The best place to break the vertical list LIST for a box HEIGHT high and at most MAX-DEPTH
deep: a node, or NIL for the end of the list. Sets BEST-HEIGHT-PLUS-DEPTH."
  (declare (type halfword height max-depth))
  (let ((heights (make-array 8 :element-type 'halfword :initial-element 0))
        (previous list)
        (previous-depth 0)
        (least-cost +awful-bad+)
        (best-place nil))
    (declare (type halfword previous-depth least-cost))
    (loop for node = list then (node-next previous)
          for penalty = (if node (break-penalty-in-list node previous) +eject-penalty+)
          do (when (and node (box-or-rule-p node))
               (setf (aref heights 1) (int+ (aref heights 1) previous-depth (rise-of node))
                     previous-depth (drop-of node)))
             (when (and node (not (member (node-id node)
                                          '(#.+hlist+ #.+vlist+ #.+rule+ #.+boundary+ #.+whatsit+
                                            #.+glue+ #.+kern+ #.+penalty+ #.+mark+ #.+ins+))))
               (error "This can't happen (vertbreak)"))
             (when (and penalty (< penalty +inf-penalty+))
               (let ((cost (break-cost (split-badness heights height) penalty)))
                 (when (<= cost least-cost)
                   (setf best-place node
                         least-cost cost
                         (builder-best-height-plus-depth builder)
                         (int+ (aref heights 1) previous-depth)))
                 (when (or (= cost +awful-bad+) (<= penalty +eject-penalty+))
                   (return best-place))))
             (when (or (glue-p node) (kern-p node))
               (when (glue-p node)
                 (let ((order (+ 2 (spacing-stretch-order node))))
                   (setf (aref heights order) (int+ (aref heights order) (spacing-stretch node))
                         (aref heights 7) (int+ (aref heights 7) (spacing-shrink node))))
                 (when (and (/= 0 (spacing-shrink-order node)) (/= 0 (spacing-shrink node)))
                   (report-page-error
                    (builder-host builder) :infinite-shrink-in-split
                    "Infinite glue shrinkage found in box being split"
                    '("The box you are \\vsplitting contains some infinitely"
                      "shrinkable glue, e.g., `\\vss' or `\\vskip 0pt minus 1fil'."
                      "Such glue doesn't belong there; but you can safely proceed,"
                      "since the offensive shrinkability has been made finite.")
                    :ignored (logbitp 0 (parameter (builder-host builder)
                                                   :ignore-primitive-error)))
                   (setf (spacing-shrink-order node) 0)))
               (setf (aref heights 1)
                     (int+ (aref heights 1) previous-depth
                           (if (glue-p node) (spacing-width node) (kern-width node)))
                     previous-depth 0))
             (when (> previous-depth max-depth)
               (setf (aref heights 1) (int+ (aref heights 1) (- previous-depth max-depth))
                     previous-depth max-depth))
             (setf previous node))))

(defun note-split-mark (marks mark)
  (let ((class (mark-class mark)) (tokens (mark-tokens mark)))
    (unless (nth-value 1 (mark-text marks :split-first class))
      (set-mark marks :split-first class tokens))
    (set-mark marks :split-bot class tokens)))

(defun detach-before (marks list stop)
  "Cut LIST before the node STOP, noting the marks of the part cut off."
  (loop for node = list then (node-next node)
        do (when (mark-p node) (note-split-mark marks node))
           (when (eq (node-next node) stop)
             (setf (node-next node) nil)
             (return))))

(defun vsplit (builder number height &optional (mode :exactly))
  "\\vsplit NUMBER to HEIGHT: the box split off, while the rest stays in the register. MODE
:ADDITIONAL, for `upto', gives the box its natural height. Sets the split marks."
  (declare (type halfword height))
  (let* ((host (builder-host builder))
         (packer (builder-packer builder))
         (marks (builder-marks builder))
         (box (box-register host number)))
    (flush-node-list (take-split-discards builder))
    (clear-marks marks :split-first :split-bot)
    (cond ((null box) nil)
          ((/= (node-id box) +vlist+)
           (report builder :vsplit-needs-vbox "\\vsplit needs a \\vbox"
                   "The box you are trying to split is an \\hbox."
                   "i can't split such a box, so I''ll leave it alone.")
           nil)
          (t
           (let* ((direction (box-direction box))
                  (split-max-depth (parameter host :split-max-depth))
                  (list (box-list box))
                  (break (vert-break builder list height split-max-depth)))
             (if (eq list break)
                 (setf list nil)
                 (detach-before marks list break))
             (let ((rest (prune-page-top
                          builder break
                          :split-top-skip (glue-parameter host :split-top-skip)
                          :keep-discards (plusp (parameter host :saving-vdiscards)))))
               (setf (box-list box) nil)
               (flush-node box)
               (setf (box-register host number)
                     (and rest
                          (pack:filtered-vpack packer rest
                                               :max-depth (parameter host :max-depth)
                                               :group "split_keep" :direction direction)))
               (if (eq mode :exactly)
                   (pack:filtered-vpack packer list :size height :mode :exactly
                                                    :max-depth split-max-depth
                                                    :group "split_off" :direction direction)
                   (pack:filtered-vpack packer list :max-depth (parameter host :max-depth)
                                                    :group "split_off"
                                                    :direction direction))))))))
