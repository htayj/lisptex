(in-package :lisptex.page)

;;; While a page is packaged, the last-insert slot of a record is the last node of the list of its
;;; insertion box, or NIL while that list is empty.

(defun queue-next (box place)
  (if place (node-next place) (box-list box)))

(defun (setf queue-next) (node box place)
  (if place
      (setf (node-next place) node)
      (setf (box-list box) node)))

(defun queue-end (box place)
  (loop for next = (queue-next box place)
        while next do (setf place next))
  place)

(defun do-page-inserts (builder function)
  (loop with head = (builder-insert-head builder)
        for record = (node-next head) then next
        for next = (node-next record)
        until (eq record head)
        do (funcall function record)))

(defun prepare-insert-boxes (builder)
  "Make the box of every class that gets material on this page a queue to append to."
  (let ((host (builder-host builder)))
    (do-page-inserts
        builder
      (lambda (record)
        (when (page-insert-best-insert record)
          (let ((class (node-subtype record)))
            (ensure-vbox builder class)
            (unless (box-register host class)
              (setf (box-register host class)
                    (new-null-box (pack:packer-text-direction (builder-packer builder)))))
            (setf (page-insert-last-insert record)
                  (queue-end (box-register host class) nil))))))))

(defun insert-record (builder class)
  (loop for record = (node-next (builder-insert-head builder)) then (node-next record)
        when (= (node-subtype record) class) return record))

(defun split-off-remainder (builder record insertion box place)
  "Cut the list queued in BOX at the break chosen for INSERTION, which keeps what follows it.
True if anything is left to hold over."
  (let ((break (split-insert-broken-pointer record)))
    (loop until (eq (queue-next box place) break)
          do (setf place (queue-next box place)))
    (setf (queue-next box place) nil)
    (let ((rest (prune-page-top builder break :split-top-skip (ins-split-top insertion))))
      (setf (ins-list insertion) rest)
      (when rest
        (let ((measure (pack:vpack (builder-packer builder) rest)))
          (setf (ins-height insertion) (int+ (box-height measure) (box-depth measure))
                (box-list measure) nil)
          (flush-node measure))
        t))))

(defun wrap-insert-box (builder class)
  (let* ((host (builder-host builder))
         (packer (builder-packer builder))
         (box (box-register host class))
         (list (box-list box)))
    (setf (box-list box) nil)
    (flush-node box)
    (setf (box-register host class)
          (pack:vpack packer list :direction (pack:packer-body-direction packer)))))

(defun deliver-insertion (builder insertion)
  "Put the material of INSERTION into the box of its class if the best page has room for it.
True if the node, or the rest of a split one, has to wait for the next page."
  (let* ((class (node-subtype insertion))
         (record (insert-record builder class)))
    (if (null (page-insert-best-insert record))
        t
        (let ((box (box-register (builder-host builder) class))
              (place (page-insert-last-insert record))
              (wait nil))
          (setf (queue-next box place) (ins-list insertion))
          (cond ((eq (page-insert-best-insert record) insertion)
                 (when (and (split-insert-p record)
                            (eq (split-insert-broken-insert record) insertion)
                            (split-insert-broken-pointer record))
                   (setf wait (split-off-remainder builder record insertion box place)))
                 (setf (page-insert-best-insert record) nil)
                 (wrap-insert-box builder class))
                (t (setf (page-insert-last-insert record) (queue-end box place))))
          wait))))

(defun note-page-mark (marks mark)
  (let ((class (mark-class mark)) (tokens (mark-tokens mark)))
    (unless (nth-value 1 (mark-text marks :first class))
      (set-mark marks :first class tokens))
    (set-mark marks :bot class tokens)))

(defun collect-page (builder)
  "Walk the current page up to the best break: deliver the insertions, note the marks, and move
the insertions that wait to the hold list. Return the last node kept and the last one held."
  (let* ((host (builder-host builder))
         (deliver (<= (parameter host :holding-inserts) 0))
         (marks (builder-marks builder))
         (stop (builder-best-break builder))
         (held (builder-hold-head builder))
         (previous (builder-page-head builder)))
    (setf (node-next held) nil)
    (loop for node = (node-next previous)
          until (eq node stop)
          do (cond ((and (ins-p node) deliver)
                    (let ((wait (deliver-insertion builder node)))
                      (setf (node-next previous) (node-next node))
                      (when (node-next node) (setf (node-prev (node-next node)) previous))
                      (setf (node-next node) nil)
                      (cond (wait
                             (couple-nodes held node)
                             (setf held node)
                             (incf (builder-insert-penalties builder)))
                            (t
                             (setf (ins-list node) nil)
                             (flush-node node)))))
                   (t
                    (when (mark-p node) (note-page-mark marks node))
                    (setf previous node))))
    (values previous held)))

(defun return-rest-to-contributions (builder last-kept)
  "Put the nodes of the page from the best break on back in front of the contribution list."
  (let ((rest (node-next last-kept))
        (head (builder-contribution-head builder))
        (tail (builder-page-tail builder)))
    (when rest
      (when (null (node-next head))
        (set-contribution-tail builder tail))
      (setf (node-next tail) (node-next head))
      (when (node-next head) (setf (node-prev (node-next head)) tail))
      (couple-nodes head rest)
      (setf (node-next last-kept) nil))))

(defun pack-output-box (builder)
  (let* ((host (builder-host builder))
         (packer (builder-packer builder))
         (vbadness (pack:packer-vbadness packer))
         (vfuzz (pack:packer-vfuzz packer))
         (host-vbadness (parameter host :vbadness))
         (host-vfuzz (parameter host :vfuzz)))
    (setf (parameter host :vbadness) arith:+inf-bad+
          (parameter host :vfuzz) arith:+max-dimen+
          (pack:packer-vbadness packer) arith:+inf-bad+
          (pack:packer-vfuzz packer) arith:+max-dimen+)
    (unwind-protect
         (setf (box-register host (parameter host :output-box))
               (pack:filtered-vpack packer (node-next (builder-page-head builder))
                                    :size (builder-best-size builder) :mode :exactly
                                    :max-depth (builder-max-depth builder)
                                    :direction (pack:packer-body-direction packer)
                                    :group "output" :output t))
      (setf (parameter host :vbadness) host-vbadness
            (parameter host :vfuzz) host-vfuzz
            (pack:packer-vbadness packer) vbadness
            (pack:packer-vfuzz packer) vfuzz))))

(defun delete-page-inserts (builder)
  (do-page-inserts builder
    (lambda (record)
      (setf (node-next record) nil)
      (flush-node record)))
  (setf (node-next (builder-insert-head builder)) (builder-insert-head builder)))

(defun move-page-to-contributions (builder)
  "Put what is on the current page in front of the contribution list."
  (let ((page (builder-page-head builder)) (head (builder-contribution-head builder)))
    (when (node-next page)
      (let ((tail (builder-page-tail builder)))
        (when (null (node-next head))
          (set-contribution-tail builder tail))
        (setf (node-next tail) (node-next head))
        (when (node-next head) (setf (node-prev (node-next head)) tail))
        (couple-nodes head (node-next page))
        (setf (node-next page) nil
              (builder-page-tail builder) page)))))

(defun flush-page-discards (builder)
  (flush-node-list (take-page-discards builder)))

(defun set-output-active (builder active)
  (setf (builder-output-active builder) active
        (pack:packer-output-active (builder-packer builder)) active))

(defun fire-up (builder current)
  "Break the page at the best place found: put it into the output box, the insertions into their
boxes, the rest back on the contribution list, set the marks, and start the output routine or
ship the page out. CURRENT is the node whose contribution forced the decision."
  (let* ((host (builder-host builder))
         (marks (builder-marks builder))
         (best (builder-best-break builder))
         (output-box (parameter host :output-box)))
    (cond ((and best (penalty-p best))
           (define-output-penalty host (penalty-amount best))
           (setf (penalty-amount best) +inf-penalty+))
          (t (define-output-penalty host +inf-penalty+)))
    (dolist (class (mark-classes marks :bot))
      (set-mark marks :top class (mark-text marks :bot class))
      (delete-mark marks :first class))
    (when (eq current best)
      (setf (builder-best-break builder) nil))
    (when (box-register host output-box)
      (report builder :output-box-not-void (format nil "\\box~d is not void" output-box)
              "You shouldn't use \\box\\outputbox except in \\output routines."
              "Proceed, and I'll discard its present contents.")
      (box-error builder output-box))
    (setf (builder-insert-penalties builder) 0)
    (when (<= (parameter host :holding-inserts) 0)
      (prepare-insert-boxes builder))
    (multiple-value-bind (last-kept last-held) (collect-page builder)
      (return-rest-to-contributions builder last-kept)
      (pack-output-box builder)
      (when (builder-last-glue builder)
        (flush-node (builder-last-glue builder)))
      (start-new-page builder)
      (unless (eq last-held (builder-hold-head builder))
        (setf (node-next (builder-page-head builder)) (node-next (builder-hold-head builder))
              (node-next (builder-hold-head builder)) nil
              (builder-page-tail builder) last-held)))
    (delete-page-inserts builder)
    (dolist (class (mark-classes marks :top))
      (unless (nth-value 1 (mark-text marks :first class))
        (set-mark marks :first class (mark-text marks :top class))))
    (when (output-routine-p host)
      (cond ((>= (builder-dead-cycles builder) (parameter host :max-dead-cycles))
             (report builder :output-loop
                     (format nil "Output loop---~d consecutive dead cycles"
                             (builder-dead-cycles builder))
                     "I've concluded that your \\output is awry; it never does a"
                     "\\shipout, so I'm shipping \\box\\outputbox out myself. Next time"
                     "increase \\maxdeadcycles if you want me to be more patient!"))
            (t
             (set-output-active builder t)
             (incf (builder-dead-cycles builder))
             (start-output host)
             (return-from fire-up (values)))))
    (move-page-to-contributions builder)
    (flush-page-discards builder)
    (let ((box (box-register host output-box)))
      (setf (box-register host output-box) nil)
      (ship-out host box))
    (values)))

(defun resume-after-output (builder list)
  "The page builder's part of resume_after_output, once the engine has closed the group of the
output routine. LIST is the vertical list the routine built, which goes in front of the
contribution list after the insertions held over. The engine then pops the nest, runs the page
filter for :AFTER-OUTPUT and calls BUILD-PAGE."
  (let* ((host (builder-host builder))
         (output-box (parameter host :output-box)))
    (set-output-active builder nil)
    (setf (builder-insert-penalties builder) 0)
    (when (box-register host output-box)
      (report builder :output-box-not-used
              (format nil "Output routine didn't use all of \\box~d" output-box)
              "Your \\output commands should empty \\box\\outputbox,"
              "e.g., by saying `\\shipout\\box\\outputbox'."
              "Proceed; I'll discard its present contents.")
      (box-error builder output-box))
    (when list
      (let ((tail (builder-page-tail builder)))
        (setf (node-next tail) list
              (node-prev list) tail
              (builder-page-tail builder) (tail-of-list list))))
    (move-page-to-contributions builder)
    (flush-page-discards builder)
    (values)))
