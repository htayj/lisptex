(in-package :lisptex.shape)

(defun nesting-append (head node)
  (couple (or (nesting-tail head) head) node)
  (setf (nesting-tail head) node))

(defun nesting-prepend-list (head list)
  (let ((old (vlink head))
        (tail (tail-of-list list)))
    (couple head list)
    (if old
        (couple tail old)
        (setf (nesting-tail head) tail))))

(defun nesting-prepend (head node)
  (let ((old (vlink head)))
    (couple head node)
    (if old
        (couple node old)
        (setf (nesting-tail head) node))))

(defun ligature-step (shaper left right)
  "The step of the lig/kern program for two nodes, RIGHT being a glyph."
  (and (glyph-p left)
       (glyph-p right)
       (= (glyph-font left) (glyph-font right))
       (not (ghost-glyph-p left))
       (not (ghost-glyph-p right))
       (let ((font (font-of shaper (glyph-font left))))
         (and font (fonts:find-ligature font (program-code font left) (glyph-char right))))))

(defun ligature-glyph (left right step)
  (let ((glyph (raw-glyph))
        (at-left (minusp (glyph-char left)))
        (at-right (minusp (glyph-char right))))
    (setf (glyph-font glyph) (glyph-font left)
          (glyph-char glyph) (fonts:lig-replacement step)
          (node-subtype glyph) (cond (at-right (logior +ligature-bit+ +right-bit+))
                                     (at-left (logior +ligature-bit+ +left-bit+))
                                     (t +ligature-bit+)))
    (cond ((not at-left) (assign-attributes glyph (node-attr left)))
          ((not at-right) (assign-attributes glyph (node-attr right)))
          (t (build-attribute-list glyph)))
    glyph))

(defun try-ligature (shaper left right)
  "Combine two adjacent glyphs if their font says so. Return the node to go on from, or NIL if
nothing happened."
  (let ((step (ligature-step shaper left right)))
    (when step
      (let* ((op (fonts:lig-op step))
             (skip (ldb (byte 2 2) op))
             (new (ligature-glyph left right step))
             (current left))
        (cond ((logbitp 1 op)
               (setf (glyph-components new) (copy-node left))
               (couple left new)
               (when (plusp skip)
                 (decf skip)
                 (setf current new)))
              (t
               (let ((before (alink left)))
                 (uncouple-node left)
                 (setf (glyph-components new) left)
                 (couple before new)
                 (setf current new))))
        (cond ((logbitp 0 op)
               (couple (glyph-components new) (copy-node right))
               (couple new right)
               (when (plusp skip)
                 (setf current right)))
              (t
               (let ((after (vlink right)))
                 (uncouple-node right)
                 (couple (glyph-components new) right)
                 (when after (couple new after)))))
        current))))

(defun ligature-part (shaper head node)
  "Ligature the discretionary part under HEAD from NODE on."
  (when node
    (loop for next = (vlink node)
          while next
          do (setf node (or (and (glyph-p node) (glyph-p next) (try-ligature shaper node next))
                            (vlink node))))
    (setf (nesting-tail head) node)))

(defun extends-disc-p (shaper disc glyph)
  "Whether GLYPH, which follows DISC, forms a ligature with the end of its text."
  (flet ((joins (head)
           (let ((tail (nesting-tail head)))
             (and tail (ligature-step shaper tail glyph)))))
    (or (joins (disc-replace-head disc)) (joins (disc-post-head disc)))))

(defun append-and-ligature (shaper head glyph)
  (let ((tail (nesting-tail head)))
    (nesting-append head glyph)
    (ligature-part shaper head tail)))

(defun move-into-disc (glyph disc)
  "Move GLYPH, the node before DISC, to the start of its text before and without the break. Return
the node before GLYPH."
  (let ((before (alink glyph)))
    (uncouple-node glyph)
    (couple before disc)
    (nesting-prepend (disc-replace-head disc) glyph)
    (nesting-prepend (disc-pre-head disc) (copy-node glyph))
    before))

(defun join-glyph-and-disc (shaper glyph disc)
  "Handle a ligature of GLYPH with the text in or behind the DISC after it. Return the node to
go on from."
  (let ((current glyph)
        (replace (disc-replace disc)))
    (flet ((joins (node)
             (and (glyph-p node) (ligature-step shaper current node))))
      (when (or (joins (disc-pre disc)) (joins replace))
        (setf current (move-into-disc current disc)))
      (let ((next (vlink disc)))
        (when (and (null replace) (joins next))
          (let ((glyph current)
                (rest (vlink next)))
            (setf current (move-into-disc glyph disc))
            (uncouple-node next)
            (try-couple disc rest)
            (couple glyph next)
            (setf (nesting-tail (disc-replace-head disc)) next)
            (nesting-append (disc-post-head disc) (copy-node next)))))
      (ligature-part shaper (disc-pre-head disc) (disc-pre disc))
      current)))

(defun ligature-disc-text (shaper disc)
  (ligature-part shaper (disc-post-head disc) (disc-post disc))
  (ligature-part shaper (disc-replace-head disc) (disc-replace disc)))

(defun absorb-following-glyphs (shaper disc)
  "Move the glyphs after DISC into it as long as they form ligatures with its text. Return the
node after it."
  (let ((select (= (node-subtype disc) +select-disc+)))
    (loop for next = (vlink disc)
          while (glyph-p next)
          do (when select
               (let ((init (alink disc)))
                 (when (extends-disc-p shaper init next)
                   (append-and-ligature shaper (disc-replace-head init) (copy-node next))
                   (append-and-ligature shaper (disc-post-head init) (copy-node next)))))
             (unless (extends-disc-p shaper disc next)
               (return next))
             (let ((rest (vlink next)))
               (append-and-ligature shaper (disc-replace-head disc) (copy-node next))
               (uncouple-node next)
               (try-couple disc rest)
               (append-and-ligature shaper (disc-post-head disc) next))
          finally (return next))))

(defun drop-node (node)
  (try-couple (alink node) (vlink node))
  (flush-node node))

(defun join-discs (shaper first second)
  "FIRST and SECOND are adjacent discretionaries, the latter without text after or without the
break, and the glyph behind it continues a ligature in FIRST. Return the node to go on from."
  (let* ((next (vlink second))
         (rest (vlink next))
         (first-replace (disc-replace first)))
    (uncouple-node next)
    (try-couple second rest)
    (flet ((prepend-copy (head list)
             (when list (nesting-prepend-list head (copy-node-list list)))))
      (case (shaper-discretionary-ligature-mode shaper)
        (1
         (append-and-ligature shaper (disc-replace-head first) (copy-node next))
         (append-and-ligature shaper (disc-post-head first) next)
         (drop-node second)
         first)
        (2
         (nesting-append (disc-post-head second) (copy-node next))
         (when first-replace
           (prepend-copy (disc-replace-head second) first-replace)
           (append-and-ligature shaper (disc-replace-head second) next)
           (prepend-copy (disc-pre-head second) first-replace))
         (drop-node first)
         second)
        (t
         (nesting-append (disc-post-head second) (copy-node next))
         (when first-replace
           (nesting-prepend (disc-replace-head second)
                            (copy-node (or (disc-pre second) *origin*))))
         (prepend-copy (disc-pre-head second) (disc-post first))
         (prepend-copy (disc-replace-head second) first-replace)
         (append-and-ligature shaper (disc-replace-head first) (copy-node next))
         (append-and-ligature shaper (disc-post-head first) next)
         (setf (node-subtype first) +init-disc+
               (node-subtype second) +select-disc+)
         first)))))

(defun ligature-disc (shaper disc)
  "Ligature the text of DISC and what follows it. Return the node to go on from."
  (cond
    ((or (disc-replace disc) (disc-post disc))
     (when (= (node-subtype disc) +select-disc+)
       (let ((init (alink disc)))
         (when (disc-post disc)
           (ligature-part shaper (disc-post-head init) (disc-post init)))
         (when (disc-replace disc)
           (ligature-part shaper (disc-replace-head init) (disc-replace init)))))
     (ligature-disc-text shaper disc)
     (let ((next (absorb-following-glyphs shaper disc)))
       (if (and (disc-p next)
                (null (disc-replace next))
                (null (disc-post next))
                (glyph-p (vlink next))
                (extends-disc-p shaper disc (vlink next)))
           (join-discs shaper disc next)
           disc)))
    (t disc)))

(defun left-boundary-p (font)
  (and font (fonts:font-left-boundary font) t))

(defun right-boundary-p (font)
  (and font (fonts:font-right-boundary font) t))

(defun open-word (shaper node)
  "Remove the boundary NODE, or put the boundary character of its font before the glyph NODE.
Return the first glyph of the word, or as second value the node to stop at if there is none."
  (if (boundary-p node)
      (let ((before (alink node))
            (next (vlink node)))
        (flush-node node)
        (try-couple before next)
        (if (glyph-p next) next (values nil before)))
      (let ((number (glyph-font node)))
        (if (left-boundary-p (font-of shaper number))
            (let ((boundary (new-glyph number fonts:+left-boundary+)))
              (couple (alink node) boundary)
              (couple boundary node)
              boundary)
            node))))

(defun ligature-word (shaper node)
  "LuaTeX's handle_lig_word: ligature the word that starts at NODE, a glyph or a boundary. Return
the last node handled."
  (multiple-value-bind (current stop) (open-word shaper node)
    (unless current
      (return-from ligature-word stop))
    (let ((right (and (right-boundary-p (font-of shaper (glyph-font current)))
                      (new-glyph (glyph-font current) fonts:+right-boundary+)))
          (last nil))
      (loop
        (block step
          (typecase current
            (glyph
             (let ((next (vlink current)))
               (typecase next
                 (glyph
                  (unless (= (glyph-font current) (glyph-font next))
                    (return))
                  (let ((new (try-ligature shaper current next)))
                    (when new
                      (setf current new)
                      (return-from step))))
                 (disc (setf current (join-glyph-and-disc shaper current next)))
                 (boundary
                  (try-couple current (vlink next))
                  (flush-node next)
                  (flush-node right)
                  (return))
                 (t
                  (unless right (return))
                  (couple current right)
                  (try-couple right next)
                  (setf right nil)
                  (return-from step)))))
            (disc (setf current (ligature-disc shaper current)))
            (t (return-from ligature-word last)))
          (setf last current
                current (vlink current))))
      current)))

(defun ligature (shaper head tail)
  "LuaTeX's handle_ligaturing on the list after HEAD up to TAIL, or to its end if TAIL is NIL.
Return the new tail."
  (with-shaper (shaper)
    (if (null (vlink head))
        tail
        (let ((rest (and tail (shiftf (vlink tail) nil)))
              (previous head))
          (fix-node-list head)
          (loop for node = (vlink previous)
                while node
                do (setf previous (if (or (glyph-p node) (boundary-p node))
                                      (ligature-word shaper node)
                                      node)))
          (let ((last (or previous tail)))
            (when tail (try-couple last rest))
            last)))))
