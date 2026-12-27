(in-package #:lisptex.engine)

;;; line_break of linebreak.c: what happens around the paragraph builder of LISPTEX.LINEBREAK.

(defclass nest-builder () ()
  (:documentation "The enclosing vertical list of the nest, as the line breaker sees it."))

(defmethod lb:builder-packer ((builder nest-builder))
  packer)

(defun detach-list (head)
  (prog1 (nd:node-next head)
    (setf (nd:node-next head) nil)
    (nd:flush-node head)))

(defmethod lb:pack-line ((builder nest-builder) list width pack-mode direction)
  (current-packer)
  (let ((adjustments (nd:new-node nd:+temp+))
        (pre-adjustments (nd:new-node nd:+temp+)))
    (setf (pk:packer-adjust-tail packer) adjustments
          (pk:packer-pre-adjust-tail packer) pre-adjustments)
    (let ((box (unwind-protect
                    (with-pack-errors
                      (pk:hpack packer list :size width :mode pack-mode :direction direction))
                 (setf (pk:packer-adjust-tail packer) nil
                       (pk:packer-pre-adjust-tail packer) nil))))
      (setf last-badness (pk:packer-last-badness packer))
      (values box (detach-list adjustments) (detach-list pre-adjustments)))))

(defmethod lb:append-nodes ((builder nest-builder) list)
  (when list
    (nd:couple-nodes cur-tail list)
    (setf cur-tail (nd:tail-of-list list))))

(defmethod lb:append-box ((builder nest-builder) box)
  (append-to-vlist box "post_linebreak"))

(defmethod lb:break-filter ((builder nest-builder) context)
  (when (or (not (eq context :pre-box)) (nd:node-next (ls-head (aref nest 0))))
    (break-filter context)))

(defun break-filter (context)
  (string-filter "contribute_filter"
                 (ecase context
                 (:pre-box "pre_box")
                 (:pre-adjust "pre_adjust")
                 (:box "box")
                 (:adjust "adjust"))))

(defun shape-pairs (shape)
  (and shape
       (let* ((values (shape-values shape))
              (n (floor (length values) 2))
              (pairs (make-array n)))
         (dotimes (i n pairs)
           (setf (svref pairs i) (cons (svref values (* 2 i)) (svref values (1+ (* 2 i)))))))))

(defun penalty-vector (location)
  (let ((shape (equiv location)))
    (and shape (plusp (length (shape-values shape))) (copy-seq (shape-values shape)))))

(defun line-break-parameters (display paragraph-direction)
  (lb:make-parameters
   :pardir paragraph-direction
   :pretolerance (int-par +pretolerance-code+)
   :tolerance (int-par +tolerance-code+)
   :tracing-paragraphs (int-par +tracing-paragraphs-code+)
   :printer (current-node-printer)
   :emergency-stretch (dimen-par +emergency-stretch-code+)
   :looseness (int-par +looseness-code+)
   :adjust-spacing (int-par +adjust-spacing-code+)
   :par-shape (shape-pairs (equiv +par-shape-loc+))
   :adj-demerits (int-par +adj-demerits-code+)
   :protrude-chars (int-par +protrude-chars-code+)
   :line-penalty (int-par +line-penalty-code+)
   :last-line-fit (int-par +last-line-fit-code+)
   :double-hyphen-demerits (int-par +double-hyphen-demerits-code+)
   :final-hyphen-demerits (int-par +final-hyphen-demerits-code+)
   :hang-indent (dimen-par +hang-indent-code+)
   :hsize (dimen-par +hsize-code+)
   :hang-after (int-par +hang-after-code+)
   :left-skip (glue-spec-node (glue-par +left-skip-code+))
   :right-skip (glue-spec-node (glue-par +right-skip-code+))
   :inter-line-penalties (penalty-vector +inter-line-penalties-loc+)
   :inter-line-penalty (int-par +inter-line-penalty-code+)
   :club-penalty (int-par +club-penalty-code+)
   :club-penalties (penalty-vector +club-penalties-loc+)
   :widow-penalties (penalty-vector (if display
                                        +display-widow-penalties-loc+
                                        +widow-penalties-loc+))
   :widow-penalty (if display
                      (int-par +display-widow-penalty-code+)
                      (int-par +widow-penalty-code+))
   :broken-penalty (int-par +broken-penalty-code+)
   :shape-mode (int-par +shape-mode-code+)
   :shape-hsize (dimen-par +hsize-code+)
   :break-after-dir-mode (int-par +break-after-dir-mode-code+)
   :level (cur-level)
   :prev-graf prev-graf
   :last-line-fill last-line-fill
   :directions (loop for node = dir-save then (nd:node-next node)
                     while node
                     collect (nd:dir-direction node))))

(defmacro with-linebreak-errors (&body body)
  `(handler-case (handler-bind ((lb:infinite-shrinkage #'report-infinite-shrinkage))
                   ,@body)
     (lb:linebreak-error (condition)
       (normal-error (lb:linebreak-error-module condition)
                     (lb:linebreak-error-message condition)))))

(defun report-infinite-shrinkage (condition)
  (print-err "Infinite glue shrinkage found in a paragraph")
  (help "The paragraph just ended includes some glue that has"
        "infinite shrinkability, e.g., `\\hskip 0pt minus 1fil'."
        "Such glue doesn't belong there---it allows a paragraph"
        "of any length to fit on one line. But it's safe to proceed,"
        "since the offensive shrinkability has been made finite.")
  (tex-error)
  (muffle-warning condition))

(defun line-break (display context)
  (setf (pk:packer-begin-line packer) mode-line)
  (let ((temp-head (nd:new-node nd:+temp+))
        (tail cur-tail))
    (nd:couple-nodes temp-head (nd:node-next cur-head))
    (setf (nd:node-next cur-head) nil)
    (new-hyphenation temp-head tail)
    (setf tail (new-ligkern temp-head tail))
    (when (and (not (glyph-node-p tail)) (= (nd:node-id tail) nd:+glue+))
      (let ((previous (nd:node-prev tail)))
        (setf (nd:node-next previous) nil)
        (nd:flush-node tail)
        (setf tail previous)))
    (let ((penalty (nd:new-penalty +inf-penalty+ +line-penalty+))
          (final-par-glue (param-glue +par-fill-skip-code+)))
      (nd:couple-nodes tail penalty)
      (nd:couple-nodes penalty final-par-glue)
      (setf tail final-par-glue)
      (setf tail (run-node-filter "pre_linebreak_filter" context temp-head tail))
      (setf last-line-fill tail)
      (pop-nest)
      (let ((start-of-par cur-tail)
            (handled nil))
        (when (callback-function-p "linebreak_filter")
          (setf handled (run-linebreak-callback display temp-head))
          (cond (handled
                 (setf just-box nil)
                 (loop for node = cur-tail then (nd:node-next node)
                       while node
                       do (when (= (nd:node-id node) nd:+hlist+)
                            (setf just-box node)))
                 (unless just-box
                   (help "A linebreaking routine should return a non-empty list of nodes"
                         "and at least one of those has to be a \\hbox."
                         "Sorry, I cannot recover from this.")
                   (print-err "Invalid linebreak_filter")
                   (succumb)))
                ((plusp (int-par +tracing-paragraphs-code+))
                 (begin-diagnostic)
                 (print-int (current-line))
                 (end-diagnostic t))))
        (unless handled
          (let ((first (nd:node-next temp-head)))
            (unless (and first (= (nd:node-id first) nd:+local-par+))
              (confusion "weird par dir"))
            (setf (nd:node-next temp-head) nil
                  (nd:node-prev first) nil)
            (current-packer)
            (let* ((pk:*character-language-data* (cur-lang-data))
                   (result (with-linebreak-errors
                            (lb:line-break first
                                           (line-break-parameters
                                            display (nd:local-par-direction first))
                                           (make-instance 'nest-builder)
                                           :final-par-glue final-par-glue))))
              (nd:flush-node-list dir-save)
              (setf dir-save nil)
              (dolist (direction (reverse (lb:result-directions result)))
                (let ((node (new-dir direction)))
                  (setf (nd:node-next node) dir-save
                        dir-save node)))
              (setf prev-graf (lb:result-prev-graf result)
                    just-box (lb:result-last-box result)))))
        (nd:flush-node temp-head)
        (setf cur-tail (run-node-filter "post_linebreak_filter" context start-of-par cur-tail))
        (setf (pk:packer-begin-line packer) 0)))))
