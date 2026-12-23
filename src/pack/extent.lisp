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
    (rule (values (rule-width node) (rule-height node) (rule-depth node)))
    (null (values 0 0 0))))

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
  (when (and (> (packer-tracing-lost-chars packer) 3)
             (not (char-known-p (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))))
    (note-lost-char (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))))
