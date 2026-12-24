(in-package :lisptex.pack)

(defconstant +ltl+ 2)
(defconstant +rtt+ 3)

(declaim (inline horizontal-p parallel-p half-of))
(defun horizontal-p (direction)
  (declare (type halfword direction))
  (< direction 2))

(defun parallel-p (a b)
  (eq (horizontal-p a) (horizontal-p b)))

(defun half-of (n)
  (declare (type halfword n))
  (values (truncate n 2)))

(defun glyph-dimensions (packer glyph)
  "Width, height and depth, the latter two moved by the vertical offset as
\\glyphdimensionsmode says."
  (declare (type packer packer) (type glyph glyph))
  (multiple-value-bind (width height depth)
      (char-dimensions (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))
    (declare (type halfword width height depth))
    (let ((offset (glyph-y-offset glyph)))
      (if (zerop offset)
          (values width (max 0 height) (max 0 depth))
          (multiple-value-bind (raise lower)
              (case (packer-glyph-dimensions-mode packer)
                (0 (values t (plusp offset)))
                (1 (values t t))
                (2 (values (plusp offset) (minusp offset))))
            (values width
                    (max 0 (if raise (int+ height offset) height))
                    (max 0 (if lower (int- depth offset) depth))))))))

(defun glyph-extent (packer direction glyph)
  "What GLYPH adds to a list running in DIRECTION: width, height and depth."
  (declare (type halfword direction) (type glyph glyph))
  (multiple-value-bind (width height depth) (glyph-dimensions packer glyph)
    (declare (type halfword width height depth))
    (let ((advance (cond ((not (horizontal-p direction)) (int+ depth height))
                         ((zerop (glyph-expansion glyph)) width)
                         (t (values (arith:ext-xn-over-d
                                     width (int+ 1000000 (glyph-expansion glyph)) 1000000))))))
      (cond ((= direction +rtt+) (values advance (half-of width) (half-of width)))
            ((= direction +ltl+) (values advance width 0))
            (t (values advance height depth))))))

(defun box-extent (direction box)
  "What BOX adds to a list running in DIRECTION, apart from its shift."
  (declare (type halfword direction) (type box box))
  (let* ((width (box-width box)) (height (box-height box)) (depth (box-depth box))
         (own (box-direction box))
         (parallel (parallel-p direction own))
         (advance (if parallel width (int+ depth height))))
    (cond ((= direction +rtt+)
           (let ((half (half-of (if parallel (int+ height depth) width))))
             (values advance half half)))
          ((or (= direction own) (and parallel (horizontal-p direction)))
           (values advance height depth))
          (parallel (values advance depth height))
          (t (values advance width 0)))))

(defun plain-extent (node)
  "Width, height and depth of the box or rule NODE as they are."
  (etypecase node
    (box (values (box-width node) (box-height node) (box-depth node)))
    (rule (values (rule-width node) (rule-height node) (rule-depth node)))))

(defun leader-extent (leader)
  "Width, height and depth of the first node of the leader of a glue. LuaTeX reads the words of
these fields whatever the type of the node: for other nodes than boxes and rules it gets what they
keep there. References to nodes and tokens, and words past the end of a node, count as zero here."
  (typecase leader
    ((or box rule) (plain-extent leader))
    (ins (values (ins-cost leader) (ins-height leader) (ins-depth leader)))
    (region (values (region-width leader) (region-height leader) (region-depth leader)))
    (page-insert (values (spacing-width leader) (page-insert-height leader)
                         (spacing-stretch leader)))
    (spacing (values (spacing-width leader) (spacing-shrink-order leader)
                     (spacing-stretch leader)))
    (glyph (values (glyph-font leader) (glyph-y-offset leader) 0))
    (kern (values (kern-width leader) 0 0))
    (margin-kern (values (margin-kern-width leader) 0 0))
    (penalty (values (penalty-amount leader) 0 0))
    (disc (values (disc-penalty leader) 0 0))
    (dir (values (dir-level leader) (dir-current-v leader) (dir-reference-v leader)))
    (local-par (values (local-par-broken-penalty leader) 0 0))
    (fraction (values (fraction-thickness leader) (noad-italic leader) 0))
    (noad (values 0 (noad-italic leader) 0))
    (kernel (values (kernel-char leader) 0 0))
    (delim (values (delim-small-char leader) 0 (delim-large-char leader)))
    (span (values (span-width leader) 0 0))
    (user-whatsit (values (user-whatsit-number leader) 0 0))
    (color-stack (values (color-stack-stack leader) 0 0))
    (action (let ((target (action-target leader)))
              (values (action-kind leader) (action-new-window leader)
                      (if (integerp target) target 0))))
    (t (values 0 0 0))))

(defun leaders-p (glue)
  (and (glue-p glue) (>= (node-subtype glue) 100)))

(defconstant +end-math+ 1)
(defconstant +space-skip+ 13)
(defconstant +x-space-skip+ 14)

(defun ignore-math-skip-p (packer math)
  "Whether \\mathsurroundmode drops the glue of MATH, which is then set to zero."
  (flet ((next-to-space-p ()
           (let ((other (if (= (node-subtype math) +end-math+) (node-next math) (node-prev math))))
             (and other (= (node-id other) +glue+)
                  (<= +space-skip+ (node-subtype other) +x-space-skip+)))))
    (when (case (packer-math-surround-mode packer)
            (6 (not (next-to-space-p)))
            (7 (next-to-space-p)))
      (setf (spacing-width math) 0
            (spacing-stretch math) 0
            (spacing-shrink math) 0
            (spacing-stretch-order math) 0
            (spacing-shrink-order math) 0)
      t)))

(defun math-as-kern-p (packer math)
  (or (glue-zero-p math) (ignore-math-skip-p packer math)))

(defun check-char (packer glyph)
  "Report the character of GLYPH if its font lacks it and \\tracinglostchars exceeds 3."
  (when (and (> (packer-tracing-lost-chars packer) 3)
             (not (char-known-p (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))))
    (note-lost-char (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))))
