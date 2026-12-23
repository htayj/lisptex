(in-package :lisptex.linebreak)

(defclass vlist-builder ()
  ((packer :initarg :packer :reader builder-packer)
   (head :initform (new-node +temp+) :reader builder-head)
   (tail :accessor builder-tail)
   (prev-depth :initarg :prev-depth :initform pack:+ignore-depth+ :accessor builder-prev-depth)
   (baseline-skip :initarg :baseline-skip :initform (new-spec) :accessor builder-baseline-skip)
   (line-skip :initarg :line-skip :initform (new-spec) :accessor builder-line-skip)
   (line-skip-limit :initarg :line-skip-limit :initform 0 :accessor builder-line-skip-limit))
  (:documentation "A vertical list that receives the lines of a paragraph, packed and spaced by
lisptex-pack. It stands for the enclosing list of the semantic nest."))

(defmethod initialize-instance :after ((builder vlist-builder) &key)
  (setf (builder-tail builder) (builder-head builder)))

(defun builder-list (builder)
  (node-next (builder-head builder)))

(defun migrated-list (head)
  (prog1 (node-next head)
    (setf (node-next head) nil)
    (flush-node head)))

(defmethod pack-line ((builder vlist-builder) list width mode direction)
  (let ((packer (builder-packer builder))
        (adjustments (new-node +temp+))
        (pre-adjustments (new-node +temp+)))
    (setf (pack:packer-adjust-tail packer) adjustments
          (pack:packer-pre-adjust-tail packer) pre-adjustments)
    (let ((box (unwind-protect (pack:hpack packer list :size width :mode mode
                                                       :direction direction)
                 (setf (pack:packer-adjust-tail packer) nil
                       (pack:packer-pre-adjust-tail packer) nil))))
      (values box (migrated-list adjustments) (migrated-list pre-adjustments)))))

(defmethod append-nodes ((builder vlist-builder) list)
  (when list
    (couple-nodes (builder-tail builder) list)
    (setf (builder-tail builder) (fix-node-list list))))

(defmethod append-box ((builder vlist-builder) box)
  (multiple-value-bind (tail depth)
      (pack:append-to-vlist (builder-packer builder) box (builder-tail builder)
                            (builder-prev-depth builder)
                            :baseline-skip (builder-baseline-skip builder)
                            :line-skip (builder-line-skip builder)
                            :line-skip-limit (builder-line-skip-limit builder))
    (setf (builder-tail builder) tail
          (builder-prev-depth builder) depth)))
