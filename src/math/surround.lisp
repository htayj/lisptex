(in-package :lisptex.math)

(defun surround-node (state subtype)
  "The math node after_math puts before (SUBTYPE 0) or after (1) an inline formula, following
\\mathsurround, \\mathsurroundskip and \\mathsurroundmode."
  (let ((node (new-math (math-state-surround state) subtype))
        (skip (math-state-surround-skip state))
        (mode (math-state-surround-mode state)))
    (flet ((use-skip ()
             (when skip
               (setf (spacing-width node) (spacing-width skip)
                     (spacing-stretch node) (spacing-stretch skip)
                     (spacing-shrink node) (spacing-shrink skip)
                     (spacing-stretch-order node) (spacing-stretch-order skip)
                     (spacing-shrink-order node) (spacing-shrink-order skip)))
             (setf (math-surround node) 0)))
      (case mode
        (0 (when (and skip (not (glue-zero-p skip))) (use-skip)))
        ((3 6) (use-skip))
        (1 (if (= subtype 0) (use-skip) (setf (math-surround node) 0)))
        (2 (if (= subtype 1) (use-skip) (setf (math-surround node) 0)))
        (5 (setf (math-surround node) 0))))
    node))

(defun direction-node (state subtype)
  (let ((node (new-node +dir+ subtype)))
    (setf (dir-direction node) (math-state-direction state))
    node))

(defun inline-math (state mlist &key penalties)
  "The horizontal list of an inline formula: the converted MLIST between two math nodes. As in
TeX the text direction is the math direction while the formula is converted, and a formula that
runs against the text around it is put between direction nodes."
  (let* ((packer (math-state-packer state))
         (outer (pack:packer-text-direction packer))
         (reversed (/= outer (math-state-direction state)))
         (before (surround-node state 0))
         (tail before))
    (flet ((add (node)
             (when node
               (couple-nodes tail node)
               (setf tail (list-tail node)))))
      (when reversed (add (direction-node state 0)))
      (setf (pack:packer-text-direction packer) (math-state-direction state))
      (add (unwind-protect (run-mlist-to-hlist state mlist +text-style+ penalties)
             (setf (pack:packer-text-direction packer) outer)))
      (when reversed (add (direction-node state 1)))
      (add (surround-node state 1)))
    before))

(defun flattened-kernel-p (state mlist)
  "Whether a braced math group holding just MLIST loses its braces, by \\mathflattenmode: it is
one noad of a flattened class without scripts."
  (and mlist (null (node-next mlist))
       (= (node-id mlist) +noad+)
       (null (noad-sub mlist)) (null (noad-sup mlist))
       (let ((mode (math-state-flatten-mode state)))
         (case (node-subtype mlist)
           (#.+ord-noad+ (logbitp 0 mode))
           (#.+bin-noad+ (logbitp 1 mode))
           (#.+rel-noad+ (logbitp 2 mode))
           (#.+punct-noad+ (logbitp 3 mode))
           (#.+inner-noad+ (logbitp 4 mode))))))
