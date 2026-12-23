(in-package :lisptex.shape)

(defun right-ghost-p (glyph)
  (and (ghost-glyph-p glyph) (logtest +right-bit+ (node-subtype glyph))))

(defun kern-between (shaper left right source)
  "A kern node for two glyphs with the attributes of SOURCE, or NIL."
  (when (and (= (glyph-font left) (glyph-font right))
             (not (right-ghost-p right)))
    (let* ((font (font-of shaper (glyph-font left)))
           (amount (if font (fonts:find-kern font (program-code font left) (glyph-char right)) 0)))
      (unless (zerop amount)
        (let ((kern (new-kern amount +font-kern+)))
          (assign-attributes kern (node-attr source))
          kern)))))

(defun add-kern-before (shaper left right)
  (let ((kern (kern-between shaper left right left)))
    (when kern
      (couple (alink right) kern)
      (couple kern right))))

(defun add-kern-after (shaper left right after)
  (let ((kern (kern-between shaper left right after)))
    (when kern
      (let ((next (vlink after)))
        (couple after kern)
        (try-couple kern next)))))

(defun invisible-p (glyph)
  "Whether GLYPH is only there for the sake of kerning."
  (or (minusp (glyph-char glyph)) (ghost-glyph-p glyph)))

(defun mark-processed (glyph)
  (setf (node-subtype glyph) (logandc2 (node-subtype glyph) +character-bit+)))

(defun kern-disc (shaper disc left)
  (let ((right (let ((next (vlink disc))) (and (glyph-p next) next))))
    (flet ((kern-part (head left right)
             (kern-nesting shaper head left right)
             (when (vlink head)
               (setf (nesting-tail head) (tail-of-list (vlink head))))))
      (kern-part (disc-pre-head disc) left nil)
      (kern-part (disc-post-head disc) nil right)
      (kern-part (disc-replace-head disc) left right))))

(defun drop-last-invisible (root glyph)
  (let ((before (alink glyph))
        (next (vlink glyph)))
    (cond (next
           (couple before next)
           (setf (nesting-tail root) next))
          ((not (eq before root))
           (setf (vlink before) nil
                 (nesting-tail root) before))
          (t
           (setf (vlink root) nil
                 (nesting-tail root) nil)))
    (flush-node glyph)))

(defun kern-nesting (shaper root before after)
  "LuaTeX's do_handle_kerning: insert kerns in the list under the nesting node ROOT, which stands
between the glyphs BEFORE and AFTER, each of which can be NIL."
  (let ((node (vlink root))
        (left nil))
    (flet ((drop-left (next)
             (when (and left (invisible-p left))
               (couple (alink left) next)
               (flush-node left))))
      (when (null node)
        (when (and before after)
          (add-kern-after shaper before after root)
          (setf (nesting-tail root) (vlink root)))
        (return-from kern-nesting))
      (when (glyph-p node)
        (mark-processed node)
        (when before (add-kern-before shaper before node))
        (setf left node))
      (loop while (setf node (vlink node))
            do (cond ((glyph-p node)
                      (mark-processed node)
                      (when left
                        (add-kern-before shaper left node)
                        (drop-left node))
                      (setf left node))
                     (t
                      (when (disc-p node) (kern-disc shaper node left))
                      (drop-left node)
                      (setf left nil))))
      (when left
        (when after (add-kern-after shaper left after left))
        (when (invisible-p left) (drop-last-invisible root left)))))
  (values))

(defun kern-list (shaper head tail)
  "LuaTeX's handle_kerning on the list after the nesting node HEAD up to TAIL, or to its end if
TAIL is NIL. Return the new tail, which is NIL if TAIL is."
  (with-shaper (shaper)
    (let ((rest (and tail (shiftf (vlink tail) nil))))
      (setf (nesting-tail head) tail)
      (kern-nesting shaper head nil nil)
      (when tail
        (let ((last (nesting-tail head)))
          (when rest (try-couple last rest))
          last)))))
