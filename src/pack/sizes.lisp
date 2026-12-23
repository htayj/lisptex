(in-package :lisptex.pack)

(defun add-set-glue (width sign ratio amount)
  "WIDTH with the glue AMOUNT set at RATIO. LuaTeX's rounding saturates; the sum can overflow."
  (declare (type halfword width amount) (type single-float ratio))
  (if (zerop sign)
      width
      (let ((change (max (- arith:+infinity+)
                         (min arith:+infinity+ (arith:scale-glue ratio amount)))))
        (if (= sign +stretching+) (int+ width change) (int- width change)))))

(defun natural-sizes (packer head end &key (ratio 1f0) (sign 0) (order 0) (direction -1))
  "Width, height and depth of the horizontal list from HEAD up to but not including END, with its
glue set as given. Unlike HPACK this ignores direction changes inside the list."
  (declare (type halfword direction))
  (let ((direction (if (= direction -1) (packer-text-direction packer) direction))
        (width 0) (height 0) (depth 0) (flexible 0))
    (declare (type halfword direction width height depth flexible))
    (flet ((add (w h d)
             (declare (type halfword w h d))
             (setf width (int+ width w))
             (when (> h height) (setf height h))
             (when (> d depth) (setf depth d)))
           (add-flexible (glue)
             (cond ((zerop sign))
                   ((= sign +stretching+)
                    (when (= (spacing-stretch-order glue) order)
                      (setf flexible (int+ flexible (spacing-stretch glue)))))
                   ((= (spacing-shrink-order glue) order)
                    (setf flexible (int+ flexible (spacing-shrink glue)))))))
      (loop for node = head then (node-next node)
            until (or (null node) (eq node end))
            do (case (node-id node)
                 (#.+glyph+
                  (check-char packer node)
                  (multiple-value-call #'add (glyph-extent packer direction node)))
                 ((#.+hlist+ #.+vlist+)
                  (multiple-value-bind (w h d) (box-extent direction node)
                    (declare (type halfword w h d))
                    (add w (int- h (box-shift node)) (int+ d (box-shift node)))))
                 ((#.+rule+ #.+unset+) (multiple-value-call #'add (plain-extent node)))
                 ((#.+glue+ #.+math+)
                  (cond ((and (math-p node) (math-as-kern-p packer node))
                         (add (math-surround node) 0 0))
                        (t
                         (add (spacing-width node) 0 0)
                         (add-flexible node)
                         (when (leaders-p node)
                           (multiple-value-bind (w h d) (leader-extent (glue-leader node))
                             (declare (ignore w))
                             (add 0 h d))))))
                 (#.+margin-kern+ (add (margin-kern-width node) 0 0))
                 (#.+kern+ (add (int+ (kern-width node) (kern-expansion node)) 0 0))
                 (#.+disc+
                  (multiple-value-call #'add
                    (natural-sizes packer (disc-replace node) nil :ratio ratio :sign sign
                                                                  :order order
                                                                  :direction direction))))))
    (values (add-set-glue width sign ratio flexible) height depth)))

(defun range-sizes (packer parent first &optional end)
  "The natural sizes of a part of the list of the box PARENT, with the glue set as in PARENT."
  (natural-sizes packer first end
                 :ratio (box-glue-set parent) :sign (box-glue-sign parent)
                 :order (box-glue-order parent) :direction (box-direction parent)))
