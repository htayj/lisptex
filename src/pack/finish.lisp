(in-package :lisptex.pack)

(defconstant +hbox-list+ 2)
(defconstant +ignore-depth+ -65536000)

(defun package-hbox (packer head tail &rest options &key attributes &allow-other-keys)
  "The box of \\hbox once its group has ended. Takes the options of FILTERED-HPACK."
  (let ((box (apply #'filtered-hpack packer head tail options)))
    (setf (node-subtype box) +hbox-list+)
    (assign-attributes box attributes)
    box))

(defun package-vbox (packer head &rest options &key attributes &allow-other-keys)
  "The box of \\vbox, as deep as \\boxmaxdepth allows. HEAD is the node before the list."
  (let ((box (apply #'filtered-vpack packer (node-next head)
                    :max-depth (packer-box-max-depth packer) options)))
    (assign-attributes box attributes)
    box))

(defun package-vtop (packer head &rest options)
  "The box of \\vtop: its height is that of a box or rule at its top, and zero otherwise."
  (let* ((box (apply #'package-vbox packer head options))
         (first (box-list box))
         (height (if (and first (<= (node-id first) +rule+))
                     (nth-value 1 (plain-extent first))
                     0)))
    (setf (box-depth box) (int32 (+ (- (box-depth box) height) (box-height box)))
          (box-height box) height)
    box))

(defun append-to-vlist (packer box tail previous-depth
                        &key location baseline-skip line-skip (line-skip-limit 0))
  "Append BOX to the vertical list that ends at TAIL, with interline glue. BASELINE-SKIP and
LINE-SKIP are glue specifications. Return the new tail and the new \\prevdepth."
  (declare (type halfword previous-depth line-skip-limit))
  (let ((hook (active-hook (packer-append-to-vlist packer))))
    (flet ((attach (node)
             (couple-nodes tail node)
             (setf tail node)))
      (cond (hook
             (multiple-value-bind (result depth) (funcall hook box location previous-depth nil)
               (loop for node = result then (node-next node)
                     while node do (attach node))
               (values tail (or depth previous-depth))))
            (t
             (when (> previous-depth +ignore-depth+)
               (let ((distance (int- (spacing-width baseline-skip) previous-depth
                                     (box-height box))))
                 (cond ((< distance line-skip-limit) (attach (new-parameter-glue line-skip 0)))
                       (t (attach (new-parameter-glue baseline-skip 1))
                          (setf (spacing-width tail) distance)))))
             (attach box)
             (values tail (box-depth box)))))))
