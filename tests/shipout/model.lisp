(in-package :lisptex.shipout.tests)

;;; Where everything in a box goes, computed from the finished nodes without a running position:
;;; the offset of a node in its list is the sum of the fixed widths before it plus the rounded
;;; glue ratio times the sum of the stretch before it. Coordinates are those of DVI, y downwards.
;;; The model knows the directions TLT and TRT, not discretionaries, dir nodes or virtual fonts.

(defun left-to-right-p (box) (zerop (box-direction box)))

(defun round-half-away (x)
  (if (minusp x) (- (round-half-away (- x))) (floor (+ x 1/2))))

(defun ratio-times (ratio amount)
  (round-half-away (rational (* (coerce ratio 'double-float) (coerce amount 'double-float)))))

(defun nodes-of (head)
  (loop for node = head then (node-next node) while node collect node))

(defun glue-like-p (node)
  (or (glue-p node) (and (math-p node) (not (glue-zero-p node)))))

(defun fixed-extent (node horizontal metrics)
  (etypecase node
    (glyph (values (pack:char-dimensions metrics (glyph-font node) (glyph-char node))))
    (kern (if horizontal (+ (kern-width node) (kern-expansion node)) (kern-width node)))
    (math (if (glue-zero-p node) (math-surround node) (spacing-width node)))
    (spacing (spacing-width node))
    (margin-kern (margin-kern-width node))
    ((or box rule)
     (multiple-value-bind (width height depth)
         (if (box-p node)
             (values (box-width node) (box-height node) (box-depth node))
             (values (rule-width node) (rule-height node) (rule-depth node)))
       (if horizontal width (+ height depth))))
    (node 0)))

(defun flexible-extent (node box)
  (if (glue-like-p node)
      (let ((order (box-glue-order box)))
        (case (box-glue-sign box)
          (0 0)
          (1 (if (= order (spacing-stretch-order node)) (spacing-stretch node) 0))
          (t (if (= order (spacing-shrink-order node)) (- (spacing-shrink node)) 0))))
      0))

(defun offsets (box metrics)
  "For every node of BOX the node, where it starts and where it ends."
  (let* ((nodes (nodes-of (box-list box)))
         (horizontal (= (node-id box) +hlist+))
         (fixed (loop for node in nodes collect (fixed-extent node horizontal metrics)))
         (flexible (loop for node in nodes collect (flexible-extent node box))))
    (flet ((offset (count)
             (+ (reduce #'+ (subseq fixed 0 count))
                (if (zerop (box-glue-sign box))
                    0
                    (ratio-times (box-glue-set box) (reduce #'+ (subseq flexible 0 count)))))))
      (loop for node in nodes for i from 0
            collect (list node (offset i) (offset (1+ i)))))))

(defun next-multiple (start size origin)
  "The first position from START on that is a multiple of SIZE away from ORIGIN."
  (+ start (mod (- origin start) size)))

(defun leader-starts (kind start end size list-origin page-origin)
  (let ((space (+ (- end start) 10)))
    (when (and (plusp size) (> end start))
      (multiple-value-bind (copies rest) (floor space size)
        (multiple-value-bind (first step)
            (ecase kind
              (100 (values (next-multiple start size list-origin) size))
              (101 (values (+ start (floor rest 2)) size))
              (102 (let ((gap (floor rest (1+ copies))))
                     (values (+ start (floor (- rest (* (1- copies) gap)) 2)) (+ size gap))))
              (103 (values (next-multiple start size page-origin) size)))
          (loop for position from first by step
                while (<= (+ position size) (+ start space))
                collect position))))))

(defun model-rule (left bottom width total)
  (when (and (plusp width) (plusp total))
    (list (list :rule left bottom width total))))

(defun running (dimension default)
  (if (= dimension +null-flag+) default dimension))

(defun model-box (box x y page metrics)
  "The marks of BOX with its reference point at (X, Y). PAGE is the origin of the page's box."
  (if (= (node-id box) +hlist+)
      (model-hlist box x y page metrics)
      (model-vlist box x y page metrics)))

(defun model-hlist (box x y page metrics)
  (let ((forward (left-to-right-p box)))
    (labels ((left-edge (offset width) (if forward (+ x offset) (- x offset width)))
             (inner (child offset)
               (model-box child
                          (+ (left-edge offset (box-width child))
                             (if (left-to-right-p child) 0 (box-width child)))
                          (+ y (box-shift child)) page metrics))
             (rule (rule offset width)
               (let ((height (running (rule-height rule) (box-height box)))
                     (depth (running (rule-depth rule) (box-depth box))))
                 (model-rule (left-edge offset width) (+ y depth) width (+ height depth))))
             (leaders (glue start end)
               (let ((leader (glue-leader glue)))
                 (if (rule-p leader)
                     (rule leader start (- end start))
                     (loop for position in (leader-starts (node-subtype glue) start end
                                                          (box-width leader) 0
                                                          (if forward
                                                              (- (first page) x)
                                                              (- x (first page))))
                           append (inner leader position))))))
      (loop for (node start end) in (offsets box metrics)
            append (typecase node
                     (glyph
                      (list (list :glyph (1- (glyph-font node)) (glyph-char node)
                                  (left-edge (+ start (glyph-x-offset node)) (- end start))
                                  (- y (glyph-y-offset node)))))
                     (box (inner node start))
                     (rule (rule node start (rule-width node)))
                     (glue (when (glue-leader node) (leaders node start end))))))))

(defun model-vlist (box x y page metrics)
  (let* ((forward (left-to-right-p box)) (top (- y (box-height box))))
    (labels ((rule (rule bottom total)
               (let ((width (running (rule-width rule) (box-width box))))
                 (model-rule (if forward x (- x width)) bottom width total)))
             (inner (child offset)
               (let ((side (if forward (+ x (box-shift child)) (- x (box-shift child)))))
                 (model-box child
                            (cond ((eq forward (left-to-right-p child)) side)
                                  (forward (+ side (box-width child)))
                                  (t (- side (box-width child))))
                            (+ top offset (box-height child)) page metrics)))
             (leaders (glue start end)
               (let ((leader (glue-leader glue)))
                 (if (rule-p leader)
                     (rule leader (+ top end) (- end start))
                     (loop for position in (leader-starts (node-subtype glue) start end
                                                          (+ (box-height leader)
                                                             (box-depth leader))
                                                          0 (- (second page) top))
                           append (model-box leader
                                             (if forward
                                                 (+ x (box-shift leader))
                                                 (- x (box-shift leader)))
                                             (+ top position (box-height leader))
                                             page metrics))))))
      (loop for (node start end) in (offsets box metrics)
            append (typecase node
                     (box (inner node start))
                     (rule (rule node (+ top end) (- end start)))
                     (glue (when (glue-leader node) (leaders node start end))))))))
