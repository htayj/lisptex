(in-package :lisptex.math)

(defun release-kernel (kernel)
  "Flush a noad field whose list has been taken over."
  (when kernel
    (unless (member (node-id kernel) '(#.+math-char+ #.+math-text-char+))
      (setf (kernel-list kernel) nil))
    (flush-node kernel)))

(defun assign-new-hlist (noad list)
  (case (node-id noad)
    (#.+fraction+
     (release-kernel (fraction-numerator noad))
     (setf (fraction-numerator noad) nil)
     (release-kernel (fraction-denominator noad))
     (setf (fraction-denominator noad) nil))
    ((#.+radical+ #.+noad+ #.+accent+)
     (when (noad-nucleus noad)
       (release-kernel (noad-nucleus noad))
       (setf (noad-nucleus noad) nil))))
  (setf (noad-translation noad) list))

(defun set-nucleus-box (noad box)
  "Make the nucleus of NOAD a sub_box holding BOX."
  (let ((nucleus (noad-nucleus noad)))
    (unless nucleus
      (confusion "nucleus"))
    (retype-node nucleus +sub-box+)
    (setf (kernel-list nucleus) box)))

(defun rule-thickness-of-family (state family size constant fallback fallback-family)
  "With \\mathrulethicknessmode, the rule thickness an OpenType font of FAMILY gives."
  (when (and (plusp (math-state-rule-thickness-mode state)) (>= family 0))
    (let ((font (family-font state family size)))
      (when (do-new-math-p state font)
        (let ((thickness (math-constant state font constant)))
          (unless (eql thickness +undefined-math-parameter+)
            (return-from rule-thickness-of-family (values thickness family)))))))
  (values fallback fallback-family))

(defun make-over (state noad style size family)
  "The arguments of overbar are evaluated last to first, as LuaTeX's compiler has it, which
shows in the order of error messages."
  (let* ((nucleus (noad-nucleus noad)))
    (multiple-value-bind (thickness used-family)
        (let ((default (required state :overbar-rule style)))
          (rule-thickness-of-family state (noad-fam noad) size
                                    (constant-code overbar-rule-thickness) default family))
      (let* ((kern (required state :overbar-kern style))
             (gap (required state :overbar-vgap style))
             (box (clean-box state nucleus (cramped-style style) style +math-nucleus-list+))
             (over (overbar state box gap thickness kern (node-attr nucleus) +math-over-rule+
                            size used-family)))
        (setf (node-subtype over) +math-over-list+)
        (set-nucleus-box noad over)))))

(defun make-under (state noad style size family)
  (let* ((default (required state :underbar-rule style))
         (box (clean-box state (noad-nucleus noad) style style +math-nucleus-list+))
         (gap (math-kern (required state :underbar-vgap style) (node-attr noad))))
    (couple-nodes box gap)
    (multiple-value-bind (thickness used-family)
        (rule-thickness-of-family state (noad-fam noad) size
                                  (constant-code underbar-rule-thickness) default family)
      (couple-nodes gap (fraction-rule state thickness (node-attr noad) +math-under-rule+ size
                                       used-family)))
    (let* ((under (vpack-natural state box))
           (total (i+ (box-height under) (box-depth under)
                      (required state :underbar-kern style))))
      (reset-attributes under (node-attr noad))
      (setf (node-subtype under) +math-under-list+
            (box-height under) (box-height box)
            (box-depth under) (i- total (box-height under)))
      (set-nucleus-box noad under))))

(defun make-vcenter (state noad)
  (let ((box (kernel-list (noad-nucleus noad))))
    (unless (and box (= (node-id box) +vlist+))
      (confusion "vcenter"))
    (let ((total (i+ (box-height box) (box-depth box))))
      (setf (box-height box) (i+ (math-axis-size state (math-state-current-size state))
                                 (half total))
            (box-depth box) (i- total (box-height box))))))

(defun simple-char-noad-p (node)
  (and node
       (= (node-id node) +noad+)
       (<= (node-subtype node) +punct-noad+)
       (noad-nucleus node)
       (= (node-id (noad-nucleus node)) +math-char+)))

(defun insert-after (noad node)
  (couple-nodes node (node-next noad))
  (couple-nodes noad node))

(defun make-ord (state noad)
  "Kern or ligature the character of NOAD with that of the next noad."
  (loop
    (unless (and (null (noad-sub noad)) (null (noad-sup noad))
                 (noad-nucleus noad)
                 (= (node-id (noad-nucleus noad)) +math-char+))
      (return))
    (let ((next (node-next noad))
          (nucleus (noad-nucleus noad)))
      (unless (and (simple-char-noad-p next)
                   (= (kernel-fam (noad-nucleus next)) (kernel-fam nucleus)))
        (return))
      (retype-node nucleus +math-text-char+)
      (multiple-value-bind (font left) (fetch state nucleus)
        (when (and (do-new-math-but-not-p state font)
                   (/= 0 (char-italic state font (kernel-char nucleus))))
          (insert-after noad (math-kern (char-italic state font (kernel-char nucleus))
                                        (node-attr noad) +italic-kern+))
          (return))
        (unless (or (has-kern-p state font left) (has-lig-p state font left))
          (return))
        (let ((right (kernel-char (noad-nucleus next))))
          (setf (math-state-current-char state) right)
          (multiple-value-bind (kind replacement)
              (if (and (zerop (math-state-disable-lig state)) (has-lig-p state font left))
                  (ligature-between state font left right)
                  nil)
            (cond
              (kind
               (case kind
                 ((1 5) (setf (kernel-char nucleus) replacement))
                 ((2 6) (setf (kernel-char (noad-nucleus next)) replacement))
                 ((3 7 11)
                  (let ((between (new-node +noad+ +ord-noad+))
                        (kernel (new-node +math-char+ 0)))
                    (reset-attributes between (node-attr noad))
                    (reset-attributes kernel (node-attr noad))
                    (setf (noad-nucleus between) kernel
                          (kernel-char kernel) replacement
                          (kernel-fam kernel) (kernel-fam nucleus))
                    (couple-nodes noad between)
                    (couple-nodes between next)
                    (when (= kind 11)
                      (retype-node kernel +math-text-char+))))
                 (t
                  (try-couple-nodes noad (node-next next))
                  (setf (kernel-char nucleus) replacement
                        (noad-sub noad) (noad-sub next)
                        (noad-sup noad) (noad-sup next)
                        (noad-sub next) nil
                        (noad-sup next) nil)
                  (flush-node next)))
               (when (> kind 3)
                 (return))
               (retype-node nucleus +math-char+))
              (t
               (when (and (zerop (math-state-disable-kern state)) (has-kern-p state font left))
                 (let ((amount (kern-between state font left right)))
                   (unless (zerop amount)
                     (insert-after noad (math-kern amount (node-attr noad))))))
               (return)))))))))

(defun leading-fence-mark (mlist)
  "What LuaTeX reads as the same-size mark from the first noad of a converted list: the subtype
of a fence."
  (if (and mlist (= (node-id mlist) +fence+)) (node-subtype mlist) 0))

(defun check-nucleus-complexity (state noad delta style)
  "The hlist of the nucleus of NOAD. Return it, the italic correction still to be applied (DELTA
unless the nucleus is a character), and the same-size mark of a fence that starts a sublist."
  (let ((nucleus (noad-nucleus noad)))
    (unless nucleus
      (confusion "mlist2"))
    (case (node-id nucleus)
      ((#.+math-char+ #.+math-text-char+)
       (multiple-value-bind (font char) (fetch state nucleus)
         (if (not (char-exists-p state font char))
             (values nil delta 0)
             (let* ((new (do-new-math-but-not-p state font))
                    (delta (if new 0 (char-italic state font char)))
                    (glyph (math-glyph font char (node-attr nucleus))))
               (if new
                   (when (funcall (math-state-letter-p state) char)
                     (setf delta 0))
                   (when (and (= (node-id nucleus) +math-text-char+)
                              (/= 0 (font-space state font)))
                     (setf delta 0)))
               (cond ((and (null (noad-sub noad)) (null (noad-sup noad)) (/= delta 0))
                      (couple-nodes glyph (math-kern delta (node-attr nucleus) +italic-kern+))
                      (setf delta 0))
                     (new (setf delta (char-italic state font char))))
               (values glyph delta 0)))))
      (#.+sub-box+ (values (kernel-list nucleus) delta 0))
      (#.+sub-mlist+
       (let* ((mlist (kernel-list nucleus))
              (same (leading-fence-mark mlist))
              (list (mlist-to-hlist state mlist style nil)))
         (set-current-size state style)
         (let ((box (hpack-natural state list)))
           (reset-attributes box (node-attr nucleus))
           (values box delta same))))
      (t (confusion "mlist2")))))
