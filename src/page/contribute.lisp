(in-package :lisptex.page)

(defun add-page-stretch (builder spacing)
  "Add the stretch and shrink of SPACING to the page totals. First-order infinite stretch (fi)
shares its total with fil, as in LuaTeX."
  (let* ((totals (builder-so-far builder))
         (order (spacing-stretch-order spacing))
         (index (if (> order 1) (1+ order) (+ 2 order))))
    (setf (aref totals index) (int+ (aref totals index) (spacing-stretch spacing))
          (aref totals +shrink+) (int+ (aref totals +shrink+) (spacing-shrink spacing)))))

(defun infinite-shrink-p (spacing)
  (and (/= 0 (spacing-shrink-order spacing)) (/= 0 (spacing-shrink spacing))))

(defun note-last-item (builder node)
  "Keep what \\lastskip, \\lastpenalty, \\lastkern and \\lastnodetype report on an empty list."
  (when (builder-last-glue builder)
    (flush-node (builder-last-glue builder))
    (setf (builder-last-glue builder) nil))
  (setf (builder-last-penalty builder) 0
        (builder-last-kern builder) 0
        (builder-last-node-type builder) (1+ (node-id node)))
  (case (node-id node)
    (#.+glue+ (setf (builder-last-glue builder) (new-glue node)))
    (#.+penalty+ (setf (builder-last-penalty builder) (penalty-amount node)))
    (#.+kern+ (setf (builder-last-kern builder) (kern-width node)))))

(defun unlink-first-contribution (builder node)
  (let ((head (builder-contribution-head builder)) (next (node-next node)))
    (setf (node-next head) next)
    (when next (setf (node-prev next) head))
    (setf (node-next node) nil)))

(defun link-into-page (builder node)
  "Move NODE from the contribution list to the end of the current page, keeping the page depth
within its limit."
  (let ((excess (- (page-depth builder) (builder-max-depth builder))))
    (when (plusp excess)
      (setf (page-total builder) (int+ (page-total builder) excess)
            (page-depth builder) (builder-max-depth builder))))
  (let ((next (node-next node)))
    (couple-nodes (builder-page-tail builder) node)
    (setf (builder-page-tail builder) node)
    (setf (node-next (builder-contribution-head builder)) next)
    (when next (setf (node-prev next) (builder-contribution-head builder)))
    (setf (node-next node) nil)))

(defun discard-contribution (builder node)
  (unlink-first-contribution builder node)
  (cond ((plusp (parameter (builder-host builder) :saving-vdiscards))
         (if (builder-page-discards builder)
             (couple-nodes (builder-page-discards-tail builder) node)
             (setf (builder-page-discards builder) node))
         (setf (builder-page-discards-tail builder) node))
        (t (flush-node-list node))))

(defun insert-top-skip (builder node)
  "Put the \\topskip glue for the first box or rule NODE of a page before it."
  (let ((glue (parameter-glue (glue-parameter (builder-host builder) :top-skip)
                              +top-skip-code+))
        (height (rise-of node)))
    (setf (spacing-width glue)
          (if (> (spacing-width glue) height) (int- (spacing-width glue) height) 0))
    (couple-nodes glue node)
    (couple-nodes (builder-contribution-head builder) glue)))

(defun update-heights (builder node)
  "Account for the glue or kern NODE that is not, or is no longer, a candidate break."
  (when (glue-p node)
    (add-page-stretch builder node)
    (when (infinite-shrink-p node)
      (report builder :infinite-shrink-on-page "Infinite glue shrinkage found on current page"
              "The page about to be output contains some infinitely"
              "shrinkable glue, e.g., `\\vss' or `\\vskip 0pt minus 1fil'."
              "Such glue doesn't belong there; but you can safely proceed,"
              "since the offensive shrinkability has been made finite.")
      (setf (spacing-width node) 0 (spacing-stretch node) 0 (spacing-shrink node) 0
            (spacing-stretch-order node) 0 (spacing-shrink-order node) 0)))
  (setf (page-total builder)
        (int+ (page-total builder) (page-depth builder)
              (if (glue-p node) (spacing-width node) (kern-width node)))
        (page-depth builder) 0))

(defun scaled-by-count (amount count)
  "AMOUNT times COUNT/1000, the room an insertion of that size takes on the page."
  (if (= count 1000)
      amount
      (int32 (* (arith:x-over-n amount 1000) count))))

(defun find-page-insert (builder class)
  "The record before which CLASS belongs, the record of CLASS if there is one, and the number of
records up to that place."
  (loop with previous = (builder-insert-head builder)
        for index from 1
        while (>= class (node-subtype (node-next previous)))
        do (setf previous (node-next previous))
        finally (return (values previous (and (= (node-subtype previous) class) previous) index))))

(defun new-page-insert (builder class previous index)
  "Start the record of insertion class CLASS after PREVIOUS: note the size of its box and take
the space of \\skip CLASS from the page."
  (let* ((host (builder-host builder))
         (register (let ((hook (builder-build-page-insert builder)))
                     (if hook (funcall hook class index) class)))
         (record (new-node +page-insert+ class)))
    (setf (node-next record) (node-next previous)
          (node-next previous) record)
    (ensure-vbox builder class)
    (let ((box (box-register host class)))
      (setf (page-insert-height record)
            (if box (int+ (box-height box) (box-depth box)) 0)
            (page-insert-best-insert record) nil))
    (let ((skip (insert-skip host register))
          (room (scaled-by-count (page-insert-height record) (insert-count host class))))
      (setf (page-goal builder)
            (int- (page-goal builder) room (if skip (spacing-width skip) 0)))
      (when skip
        (add-page-stretch builder skip)
        (when (infinite-shrink-p skip)
          (report builder :infinite-shrink-in-insert-skip
                  (format nil "Infinite glue shrinkage inserted from \\skip~d" class)
                  "The correction glue for page breaking with insertions"
                  "must have finite shrinkability. But you may proceed,"
                  "since the offensive shrinkability has been made finite."))))
    record))

(defun become-split (builder record)
  "Replace RECORD by a record of the same class that takes no more insertions."
  (let ((split (new-node +split-insert+ (node-subtype record)))
        (previous (loop for node = (builder-insert-head builder) then (node-next node)
                        when (eq (node-next node) record) return node)))
    (setf (page-insert-height split) (page-insert-height record)
          (page-insert-last-insert split) (page-insert-last-insert record)
          (page-insert-best-insert split) (page-insert-best-insert record)
          (node-next split) (node-next record)
          (node-next previous) split
          (node-next record) nil)
    (flush-node record)
    split))

(defun split-insertion (builder record insertion)
  "INSERTION does not fit on the page as a whole: find where to break it and reserve the room of
the part that stays."
  (let* ((host (builder-host builder))
         (class (node-subtype insertion))
         (count (insert-count host class))
         (room (if (<= count 0)
                   arith:+max-dimen+
                   (let ((left (int- (page-goal builder) (page-total builder)
                                     (page-depth builder))))
                     (if (= count 1000)
                         left
                         (int32 (* (arith:x-over-n left count) 1000))))))
         (limit (int- (insert-dimen host class) (page-insert-height record)))
         (size (if (> room limit) limit room))
         (break (vert-break builder (ins-list insertion) size (ins-depth insertion)))
         (best (builder-best-height-plus-depth builder))
         (split (become-split builder record)))
    (setf (page-insert-height split) (int+ (page-insert-height split) best))
    (with-diagnostic (printer builder)
      (put-fresh-text printer "% split")
      (put-integer printer class)
      (put-text printer " to ")
      (put-scaled printer size)
      (put-character printer #\,)
      (put-scaled printer best)
      (put-text printer " p=")
      (cond ((null break) (put-integer printer +eject-penalty+))
            ((penalty-p break) (put-integer printer (penalty-amount break)))
            (t (put-character printer #\0))))
    (unless (= count 1000)
      (setf best (int32 (* (arith:x-over-n best 1000) count))
            (builder-best-height-plus-depth builder) best))
    (setf (page-goal builder) (int- (page-goal builder) best)
          (split-insert-broken-pointer split) break
          (split-insert-broken-insert split) insertion)
    (cond ((null break)
           (setf (builder-insert-penalties builder)
                 (int+ (builder-insert-penalties builder) +eject-penalty+)))
          ((penalty-p break)
           (setf (builder-insert-penalties builder)
                 (int+ (builder-insert-penalties builder) (penalty-amount break)))))))

(defun append-insertion (builder insertion)
  "Account for the insertion node INSERTION, which is about to join the current page."
  (when (= (builder-contents builder) +empty+)
    (freeze-page-specs builder +inserts-only+))
  (let* ((host (builder-host builder))
         (class (node-subtype insertion)))
    (multiple-value-bind (previous record index) (find-page-insert builder class)
      (unless record
        (setf record (new-page-insert builder class previous index)))
      (cond ((split-insert-p record)
             (setf (builder-insert-penalties builder)
                   (int+ (builder-insert-penalties builder) (ins-cost insertion))))
            (t
             (setf (page-insert-last-insert record) insertion)
             (let ((available (int32 (+ (- (page-goal builder) (page-total builder)
                                           (page-depth builder))
                                        (page-shrink builder))))
                   (needed (scaled-by-count (ins-height insertion) (insert-count host class))))
               (cond ((and (or (<= needed 0) (<= needed available))
                           (<= (int+ (ins-height insertion) (page-insert-height record))
                               (insert-dimen host class)))
                      (setf (page-goal builder) (int- (page-goal builder) needed)
                            (page-insert-height record)
                            (int+ (page-insert-height record) (ins-height insertion))))
                     (t (split-insertion builder record insertion)))))))))

(defun page-badness (builder)
  (let* ((totals (builder-so-far builder))
         (total (aref totals +total+)) (goal (aref totals +goal+)) (shrink (aref totals +shrink+)))
    (cond ((< total goal)
           (if (loop for index from 3 to 5 thereis (/= 0 (aref totals index)))
               0
               (arith:badness (int- goal total) (aref totals 2))))
          ((> (int- total goal) shrink) +awful-bad+)
          (t (arith:badness (int- total goal) shrink)))))

(defun page-cost (builder badness penalty)
  (let ((insert-penalties (builder-insert-penalties builder)))
    (cond ((>= insert-penalties 10000) +awful-bad+)
          ((>= badness +awful-bad+) badness)
          ((<= penalty +eject-penalty+) penalty)
          ((< badness arith:+inf-bad+) (int+ badness penalty insert-penalties))
          (t +deplorable+))))

(defun trace-break (builder badness penalty cost)
  (with-diagnostic (printer builder)
    (flet ((put-cost (value)
             (if (= value +awful-bad+)
                 (put-character printer #\*)
                 (put-integer printer value))))
      (put-fresh-text printer "%")
      (put-text printer " t=")
      (print-totals builder printer)
      (put-text printer " g=")
      (put-scaled printer (page-goal builder))
      (put-text printer " b=")
      (put-cost badness)
      (put-text printer " p=")
      (put-integer printer penalty)
      (put-text printer " c=")
      (put-cost cost)
      (when (<= cost (builder-least-cost builder))
        (put-character printer #\#)))))

(defun note-best-break (builder node cost)
  (setf (builder-best-break builder) node
        (builder-best-size builder) (page-goal builder)
        (builder-least-cost builder) cost)
  (loop with head = (builder-insert-head builder)
        for record = (node-next head) then (node-next record)
        until (eq record head)
        do (setf (page-insert-best-insert record) (page-insert-last-insert record))))

(defun consider-break (builder node penalty)
  "Weigh a page break at NODE. True if the page was sent off."
  (let* ((badness (page-badness builder))
         (cost (page-cost builder badness penalty)))
    (trace-break builder badness penalty cost)
    (when (<= cost (builder-least-cost builder))
      (note-best-break builder node cost))
    (when (or (= cost +awful-bad+) (<= penalty +eject-penalty+))
      (fire-up builder node)
      t)))

(defun page-break-penalty (builder node)
  "What to do with the glue, kern or penalty NODE at the head of the contribution list: the
penalty of a legal break there, or :DISCARD, :WAIT or :NO-BREAK."
  (cond ((< (builder-contents builder) +box-there+) :discard)
        ((penalty-p node) (penalty-amount node))
        ((glue-p node) (if (precedes-break-p (builder-page-tail builder)) 0 :no-break))
        ((null (node-next node)) :wait)
        ((glue-p (node-next node)) 0)
        (t :no-break)))

(defun contribute-box (builder node)
  (cond ((< (builder-contents builder) +box-there+)
         (if (= (builder-contents builder) +empty+)
             (freeze-page-specs builder +box-there+)
             (setf (builder-contents builder) +box-there+))
         (insert-top-skip builder node))
        (t
         (setf (page-total builder)
               (int+ (page-total builder) (page-depth builder) (rise-of node))
               (page-depth builder) (drop-of node))
         (link-into-page builder node))))

(defun contribute-discardable (builder node)
  "Handle glue, a kern or a penalty. False if the builder has to stop: for a kern whose successor
is not known yet, or because the output routine has been started."
  (let ((penalty (page-break-penalty builder node)))
    (case penalty
      (:discard (discard-contribution builder node) t)
      (:wait nil)
      (t
       (cond ((and (integerp penalty) (< penalty +inf-penalty+)
                   (consider-break builder node penalty))
              (not (builder-output-active builder)))
             (t
              (unless (penalty-p node) (update-heights builder node))
              (link-into-page builder node)
              t))))))

(defun contribute-one (builder)
  "Move the first node of the contribution list towards the page. False if the builder has to
stop before the list is empty."
  (let ((node (node-next (builder-contribution-head builder))))
    (note-last-item builder node)
    (case (node-id node)
      ((#.+hlist+ #.+vlist+ #.+rule+) (contribute-box builder node) t)
      ((#.+boundary+ #.+whatsit+ #.+mark+) (link-into-page builder node) t)
      ((#.+glue+ #.+kern+ #.+penalty+) (contribute-discardable builder node))
      (#.+ins+
       (append-insertion builder node)
       (link-into-page builder node)
       t)
      (t (error "pagebuilder: invalid node of type ~d in vertical mode" (node-id node))))))

(defun build-page (builder)
  "Move the contribution list to the current page, sending pages off as their breaks are decided.
Does nothing while the output routine is active."
  (let ((head (builder-contribution-head builder)))
    (unless (or (null (node-next head)) (builder-output-active builder))
      (loop
        (unless (contribute-one builder) (return))
        (when (null (node-next head))
          (set-contribution-tail builder head)
          (return)))))
  (values))
