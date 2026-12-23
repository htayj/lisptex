(in-package :lisptex.fonts)

(defstruct (glyph (:constructor make-glyph (code &optional components)))
  (code 0 :type (integer -2 65535))
  (components '() :type list))

(defstruct (kern (:constructor make-kern (amount)))
  (amount 0 :type scaled))

(defun find-ligature (font left right)
  (let ((m (find-char font left)))
    (when m
      (find right (metric-ligatures m) :key #'lig-next))))

(defun find-kern (font left right)
  (let ((m (find-char font left)))
    (if m
        (let ((pair (find right (metric-kerns m) :key #'kern-pair-next)))
          (if pair (kern-pair-amount pair) 0))
        0)))

(defun apply-ligatures (font codes &key (left-boundary t) (right-boundary t) (max-steps 10000))
  "Ligature pass of LuaTeX's handle_lig_word over a run of CODES in FONT. The result
keeps the boundary glyphs; APPLY-KERNS removes them. Signals LIGATURE-LOOP after
MAX-STEPS ligature steps."
  (let ((done '())
        (rest (mapcar #'make-glyph codes))
        (steps 0))
    (declare (type fixnum steps max-steps))
    (when rest
      (when (and left-boundary (font-left-boundary font))
        (push (make-glyph +left-boundary+) rest))
      (when (and right-boundary (font-right-boundary font))
        (setf rest (append rest (list (make-glyph +right-boundary+))))))
    (loop while (rest rest)
          do (let* ((cur (first rest))
                    (fwd (second rest))
                    (step (find-ligature font (glyph-code cur) (glyph-code fwd))))
               (if (null step)
                   (push (pop rest) done)
                   (let* ((op (lig-op step))
                          (keep-left (logbitp 1 op))
                          (keep-right (logbitp 0 op))
                          (advance (min (ldb (byte 2 2) op)
                                        (+ (if keep-left 1 0) (if keep-right 1 0))))
                          (new (make-glyph (lig-replacement step) (list cur fwd)))
                          (tail (cddr rest)))
                     (when (> (incf steps) max-steps)
                       (error 'ligature-loop))
                     (when keep-right (push fwd tail))
                     (push new tail)
                     (when keep-left (push cur tail))
                     (setf rest tail)
                     (loop repeat advance
                           do (push (pop rest) done))))))
    (nreconc done rest)))

(defun apply-kerns (font glyphs)
  "Kerning pass of LuaTeX's do_handle_kerning: insert kerns and drop boundary glyphs.
A kern after the left boundary is lost, as in LuaTeX, which unlinks it together with
the boundary node."
  (loop for (left right) on glyphs
        unless (minusp (glyph-code left))
          collect left
          and when right
                append (let ((amount (find-kern font (glyph-code left) (glyph-code right))))
                         (if (zerop amount) '() (list (make-kern amount))))))

(defun apply-lig-kern (font codes &rest keys &key left-boundary right-boundary max-steps)
  (declare (ignore left-boundary right-boundary max-steps))
  (apply-kerns font (apply #'apply-ligatures font codes keys)))
