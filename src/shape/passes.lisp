(in-package :lisptex.shape)

(defun new-hyphenation (shaper head tail &optional callback)
  "The hyphenation pass of the paragraph builder and of \\hbox. CALLBACK is NIL, a function of
HEAD and TAIL to run instead, or :DISABLED."
  (when (and head (node-next head))
    (fix-node-list head)
    (case callback
      ((nil) (hyphenate shaper head tail))
      (:disabled)
      (t (funcall (the function callback) head tail))))
  (values))

(defun ligature-with-callback (head tail callback)
  (let ((rest (and tail (shiftf (node-next tail) nil))))
    (funcall (the function callback) head tail)
    (fix-node-list head)
    (when rest (couple-nodes (tail-of-list head) rest))
    (tail-of-list head)))

(defun kern-after-head (shaper head tail)
  (let ((nest (new-node +nested-list+ 1))
        (rest (shiftf (node-next tail) nil)))
    (with-shaper (shaper)
      (couple nest (node-next head))
      (setf (nesting-tail nest) tail)
      (kern-nesting shaper nest nil nil)
      (try-couple head (vlink nest))
      (let ((last (nesting-tail nest)))
        (try-couple last rest)
        (flush-node nest)
        last))))

(defun new-ligkern (shaper head tail &key ligaturing kerning)
  "The ligature and kern passes on the list after HEAD. LIGATURING and KERNING are callbacks as
for NEW-HYPHENATION. Return the new tail."
  (cond
    ((null head) nil)
    ((null (node-next head)) tail)
    (t
     (case ligaturing
       ((nil) (setf tail (ligature shaper head tail)))
       (:disabled)
       (t (setf tail (ligature-with-callback head tail ligaturing))))
     (case kerning
       ((nil) (setf tail (kern-after-head shaper head tail)))
       (:disabled)
       (t (funcall (the function kerning) head tail)
          (fix-node-list head)
          (setf tail (tail-of-list head))))
     tail)))

(defun lang-hyphenate (shaper head &optional tail)
  "Lua's lang.hyphenate. Return the head and the tail."
  (let ((tail (or tail (tail-of-list head))))
    (hyphenate shaper head tail)
    (values head tail)))

(defun call-with-nest (shaper function head tail)
  "Call FUNCTION on a list whose first node may change. Return the new head and tail."
  (let ((nest (new-node +nested-list+ 1))
        (before (node-prev head)))
    (couple-nodes nest head)
    (setf (nesting-tail nest) tail)
    (let ((last (funcall function shaper nest tail))
          (first (node-next nest)))
      (when before (setf (node-next before) first))
      (when first (setf (node-prev first) before))
      (flush-node nest)
      (values first last))))

(defun node-ligaturing (shaper head &optional tail)
  "Lua's node.ligaturing. Return the new head and tail."
  (call-with-nest shaper #'ligature head tail))

(defun node-kerning (shaper head &optional tail)
  "Lua's node.kerning. Return the new head and tail; the latter is NIL if TAIL is not given."
  (call-with-nest shaper #'kern-list head tail))
