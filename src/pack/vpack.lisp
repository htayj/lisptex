(in-package :lisptex.pack)

(defun measure-vlist (packer box)
  "The natural width, height and depth of the vertical list of BOX."
  (declare (type box box))
  (let ((width 0) (height 0) (depth 0) (direction (box-direction box)))
    (declare (type halfword width height depth))
    (flet ((stack (w h d)
             (declare (type halfword w h d))
             (setf height (int+ height depth h)
                   depth d)
             (when (> w width) (setf width w))))
      (loop for node = (box-list box) then (node-next node)
            while node
            do (case (node-id node)
                 (#.+glyph+ (pack-error "This can't happen (vpack)"))
                 ((#.+hlist+ #.+vlist+)
                  (multiple-value-bind (w h d) (box-extent direction node)
                    (declare (type halfword w))
                    (stack (int+ w (box-shift node)) h d)))
                 ((#.+rule+ #.+unset+) (multiple-value-call #'stack (plain-extent node)))
                 (#.+glue+
                  (add-glue-totals packer node)
                  (stack (if (leaders-p node) (leader-extent (glue-leader node)) 0)
                         (spacing-width node) 0))
                 (#.+kern+ (stack 0 (kern-width node) 0)))))
    (values width height depth)))

(defun handle-bad-vbox (packer box kind amount)
  (when (reportable-p kind amount (packer-vbadness packer) (packer-vfuzz packer))
    (let ((hook (active-hook (packer-vpack-quality packer))))
      (if hook
          (call-quality-hook packer hook box kind amount)
          (report-vbox packer box kind amount)))))

(defun vpack (packer head &key (size 0) (mode :additional) (max-depth arith:+max-dimen+)
                            (direction -1))
  "vpackage: a vlist box around the list HEAD, at most MAX-DEPTH deep. MODE is :EXACTLY or
:ADDITIONAL; DIRECTION -1 is \\bodydirection."
  (declare (type halfword size max-depth direction))
  (let ((box (new-node +vlist+)))
    (setf (packer-last-badness packer) 0
          (box-direction box) (if (= direction -1) (packer-body-direction packer) direction)
          (box-list box) head)
    (clear-totals packer)
    (multiple-value-bind (width natural depth) (measure-vlist packer box)
      (declare (type halfword width natural depth))
      (when (> depth max-depth)
        (setf natural (int+ natural (- depth max-depth))
              depth max-depth))
      (let ((height (if (eq mode :additional) (int+ natural size) size)))
        (setf (box-width box) width
              (box-depth box) depth
              (box-height box) height)
        (multiple-value-bind (kind amount) (distribute-excess packer box (int- height natural))
          (when kind (handle-bad-vbox packer box kind amount)))))
    box))

(defun filtered-vpack (packer head &key (size 0) (mode :additional)
                                     (max-depth arith:+max-dimen+) (direction -1)
                                     group just-pack attributes output)
  "OUTPUT selects the filter of the output routine's box."
  (let ((list (if just-pack
                  head
                  (filter-list (active-hook (if output
                                                (packer-pre-output-filter packer)
                                                (packer-vpack-filter packer)))
                               head size mode group direction attributes max-depth))))
    (vpack packer list :size size :mode mode :max-depth max-depth :direction direction)))
