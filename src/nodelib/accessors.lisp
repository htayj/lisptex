(in-package :lisptex.nodelib)

;;; The get and set functions of node.direct and the few getters of node. The latter check their
;;; argument less than the rest of node: anything but a node gives nil.

(defmacro node-type-case (node &body clauses)
  "CASE over the type of NODE, NIL matching no clause but the last. Types are given by name."
  (let ((id (gensym "ID")))
    `(let ((,id (and ,node (node-id ,node))))
       (declare (ignorable ,id))
       (case ,id
         ,@(loop for (names . body) in clauses
                 collect (if (eq names t)
                             `(t ,@body)
                             `(,(mapcar #'node-type-id names) ,@body)))))))

(defun lenient-node (library state api)
  (if (eq api :direct) (direct-node library state 1) (userdata-node library state 1)))

(defun number-or-zero (state index reader)
  (if (number-p state index) (funcall reader state index) 0))

(defun number-or-null (library state index)
  "The node a setter of node.direct got as a number, NIL for other values."
  (and (number-p state index) (direct-node library state index)))

(defboth "getid" (api)
  (let ((node (lenient-node library state api)))
    (push-integer-or-nil state (and node (node-id node)))
    1))

(defboth "getsubtype" (api)
  (let ((node (lenient-node library state api)))
    (push-integer-or-nil state (and node (node-subtype node)))
    1))

(defdirect "setsubtype"
  (let ((node (direct-node library state 1)))
    (when (and node (number-p state 2))
      (set-node-subtype node (to-quarterword state 2)))
    0))

(defdirect "getexpansion"
  (let ((node (direct-node library state 1)))
    (push-integer-or-nil state (node-type-case node
                                 (("glyph") (glyph-expansion node))
                                 (("kern") (kern-expansion node))))
    1))

(defdirect "setexpansion"
  (let ((node (direct-node library state 1)) (expansion (number-or-zero state 2 #'to-halfword)))
    (node-type-case node
      (("glyph") (setf (glyph-expansion node) expansion))
      (("kern") (setf (kern-expansion node) expansion)))
    0))

(defboth "getfont" (api)
  (let ((node (lenient-node library state api)))
    (node-type-case node
      (("glyph") (push-integer state (glyph-font node)))
      (("math_char" "math_text_char") (push-family-font library state (kernel-fam node)))
      (("delim") (push-family-font library state (delim-small-fam node)))
      (t (push-nil state)))
    1))

(defdirect "setfont"
  (let ((node (direct-node library state 1)))
    (when (glyph-p node)
      (setf (glyph-font node) (to-halfword state 2))
      (when (number-p state 3) (setf (glyph-char node) (to-halfword state 3))))
    0))

(defboth "getchar" (api)
  (let ((node (lenient-node library state api)))
    (push-integer-or-nil state (node-type-case node
                                 (("glyph") (glyph-char node))
                                 (("math_char" "math_text_char") (kernel-char node))
                                 (("delim") (delim-small-char node))))
    1))

(defdirect "setchar"
  (let ((node (direct-node library state 1)))
    (when (number-p state 2)
      (let ((char (to-halfword state 2)))
        (node-type-case node
          (("glyph") (setf (glyph-char node) char))
          (("math_char" "math_text_char") (setf (kernel-char node) char))
          (("delim") (setf (delim-small-char node) char)))))
    0))

(defdirect "getfam"
  (let ((node (direct-node library state 1)))
    (push-integer-or-nil state (node-type-case node
                                 (("math_char" "math_text_char") (kernel-fam node))
                                 (("delim") (delim-small-fam node))
                                 (("fraction" "noad") (noad-fam node))))
    1))

(defdirect "setfam"
  (let ((node (direct-node library state 1)))
    (when (number-p state 2)
      (let ((family (to-halfword state 2)))
        (node-type-case node
          (("math_char" "math_text_char") (setf (kernel-fam node) family))
          (("delim") (setf (delim-small-fam node) family))
          (("fraction" "noad") (setf (noad-fam node) family)))))
    0))

(defmacro define-link-accessors (name types accessor)
  "getNAME and setNAME of node.direct for a field that holds a node."
  `(progn
     (defdirect ,(concatenate 'string "get" name)
       (let ((node (direct-node library state 1)))
         (push-direct library state (node-type-case node (,types (,accessor node))))
         1))
     (defdirect ,(concatenate 'string "set" name)
       (let ((node (direct-node library state 1)))
         (node-type-case node
           (,types (setf (,accessor node) (number-or-null library state 2))))
         0))))

(define-link-accessors "components" ("glyph") glyph-components)
(define-link-accessors "nucleus" ("noad" "accent" "radical") noad-nucleus)
(define-link-accessors "sub" ("noad" "accent" "radical") noad-sub)
(define-link-accessors "sup" ("noad" "accent" "radical") noad-sup)
(define-link-accessors "leader" ("glue") glue-leader)

(defnode "getleader"
  (let ((node (userdata-node library state 1)))
    (push-node library state (and (glue-p node) (glue-leader node)))
    1))

(defdirect "getlang"
  (let ((node (direct-node library state 1)))
    (push-integer-or-nil state (and (glyph-p node) (glyph-language node)))
    1))

(defdirect "setlang"
  (let ((node (direct-node library state 1)))
    (when (and (glyph-p node) (number-p state 2))
      (setf (glyph-language node) (to-halfword state 2)))
    0))

(defdirect "getattributelist"
  (let ((node (direct-node library state 1)))
    (push-direct library state (and node (has-attributes-p node) (node-attr node)))
    1))

(defdirect "setattributelist"
  (let ((node (direct-node library state 1)))
    (when (and node (has-attributes-p node))
      (assign-attributes
       node
       (cond ((number-p state 2)
              (let ((source (direct-node library state 2)))
                (cond ((attribute-list-p source) source)
                      ((and source (has-attributes-p source)) (node-attr source)))))
             ((and (lua:lua-boolean-p state 2) (lua:lua-to-boolean state 2))
              (current-attributes)))))
    0))

(defdirect "getpenalty"
  (let ((node (direct-node library state 1)))
    (push-integer-or-nil state (node-type-case node
                                 (("penalty") (penalty-amount node))
                                 (("disc") (disc-penalty node))))
    1))

(defdirect "setpenalty"
  (let ((node (direct-node library state 1)) (amount (number-or-zero state 2 #'to-halfword)))
    (node-type-case node
      (("penalty") (setf (penalty-amount node) amount))
      (("disc") (setf (disc-penalty node) amount)))
    0))

(defdirect "getkern"
  (let ((node (direct-node library state 1)))
    (node-type-case node
      (("kern")
       (lua:lua-push-number state (kern-width node))
       (cond ((lua:lua-to-boolean state 2)
              (push-integer state (kern-expansion node))
              2)
             (t 1)))
      (("margin_kern") (results (push-integer state (margin-kern-width node))))
      (("math") (results (push-integer state (math-surround node))))
      (t (push-nils 1)))))

(defdirect "setkern"
  (let ((node (direct-node library state 1)))
    (node-type-case node
      (("kern" "margin_kern")
       (let ((width (number-or-zero state 2 #'to-rounded)))
         (if (kern-p node)
             (setf (kern-width node) width)
             (setf (margin-kern-width node) width)))
       (when (number-p state 3) (setf (node-subtype node) (to-quarterword state 3))))
      (("math") (setf (math-surround node) (number-or-zero state 2 #'to-rounded))))
    0))

(defun direction-of (node)
  "The direction of a list, rule or paragraph, or NIL for other nodes."
  (node-type-case node
    (("hlist" "vlist") (box-direction node))
    (("rule") (rule-direction node))
    (("local_par") (local-par-direction node))))

(defun set-direction (node direction)
  (node-type-case node
    (("hlist" "vlist") (setf (box-direction node) direction))
    (("rule") (setf (rule-direction node) direction))
    (("local_par") (setf (local-par-direction node) direction))))

(defdirect "getdir"
  (let ((node (direct-node library state 1)))
    (if (dir-p node)
        (push-text-direction state (dir-direction node) (node-subtype node))
        (push-direction-name state (or (direction-of node) -1)))
    1))

(defdirect "getdirection"
  (let ((node (direct-node library state 1)))
    (cond ((dir-p node)
           (results (push-direction state (dir-direction node))
             (push-boolean state (plusp (node-subtype node)))))
          (t (results (push-direction state (or (direction-of node) -1)))))))

(defdirect "setdir"
  (let ((node (direct-node library state 1)))
    (cond ((dir-p node) (set-text-direction state node 2))
          ((direction-of node) (set-direction node (direction-name-argument state 2))))
    0))

(defdirect "setdirection"
  (let ((node (direct-node library state 1)))
    (cond ((dir-p node)
           (setf (dir-direction node) (direction-argument state 2))
           (when (lua:lua-boolean-p state 3)
             (setf (node-subtype node) (if (lua:lua-to-boolean state 3) 1 0))))
          ((direction-of node) (set-direction node (direction-argument state 2))))
    0))

(defdirect "getoffsets"
  (let ((node (direct-node library state 1)))
    (node-type-case node
      (("glyph") (results (push-integer state (glyph-x-offset node))
                   (push-integer state (glyph-y-offset node))))
      (("rule") (results (push-integer state (rule-left node))
                  (push-integer state (rule-right node))))
      (t 0))))

(defdirect "setoffsets"
  (let ((node (direct-node library state 1)))
    (macrolet ((set-if-number (index place)
                 `(when (number-p state ,index) (setf ,place (to-rounded state ,index)))))
      (node-type-case node
        (("glyph")
         (set-if-number 2 (glyph-x-offset node))
         (set-if-number 3 (glyph-y-offset node)))
        (("rule")
         (set-if-number 2 (rule-left node))
         (set-if-number 3 (rule-right node)))))
    0))

(defboth "getdisc" (api)
  (let ((node (lenient-node library state api)))
    (cond ((disc-p node)
           (let ((heads (list (disc-pre-head node) (disc-post-head node)
                              (disc-replace-head node)))
                 (tails-p (and (lua:lua-boolean-p state 2) (lua:lua-to-boolean state 2))))
             (dolist (head heads)
               (if (eq api :direct)
                   (push-list library state (node-next head) api)
                   (push-link library state (node-next head) api)))
             (when tails-p
               (dolist (head heads) (push-link library state (nesting-tail head) api)))
             (if tails-p 6 3)))
          (t 0))))

(defdirect "setdisc"
  (let ((node (direct-node library state 1)) (top (top state)))
    (when (disc-p node)
      (setf (disc-pre node) (and (> top 1) (direct-node library state 2))
            (disc-post node) (and (> top 2) (direct-node library state 3))
            (disc-replace node) (and (> top 3) (direct-node library state 4)))
      (when (> top 4) (setf (node-subtype node) (to-quarterword state 5)))
      (when (> top 5) (setf (disc-penalty node) (to-halfword state 6))))
    0))

(defun size-of (node)
  "Width, height and depth of a list or rule, or NIL for other nodes."
  (node-type-case node
    (("hlist" "vlist" "unset") (values (box-width node) (box-height node) (box-depth node)))
    (("rule") (values (rule-width node) (rule-height node) (rule-depth node)))))

(defun sized-leader (node)
  (let ((leader (and (glue-p node) (glue-leader node))))
    (and leader (/= (node-id leader) +unset+) leader)))

(defboth "getwhd" (api)
  (let ((node (lenient-node library state api)))
    (cond ((glyph-p node)
           (let ((expansion-p (lua:lua-to-boolean state 2)))
             (multiple-value-bind (width height depth)
                 (call-hook library :char-dimensions (glyph-font node) (glyph-char node))
               (results (push-integer state width) (push-integer state height)
                 (push-integer state depth)))
             (cond (expansion-p (push-integer state (glyph-expansion node)) 4)
                   (t 3))))
          (t (multiple-value-bind (width height depth)
                 (size-of (if (glue-p node) (sized-leader node) node))
               (if width
                   (results (push-integer state width) (push-integer state height)
                     (push-integer state depth))
                   0))))))

(defdirect "setwhd"
  (let* ((node (direct-node library state 1))
         (node (if (glue-p node) (glue-leader node) node)))
    (macrolet ((set-sizes (width height depth)
                 `(progn
                    ,@(loop for place in (list width height depth)
                            for index from 2
                            collect `(when (number-p state ,index)
                                       (setf (,place node) (to-rounded state ,index)))))))
      (node-type-case node
        (("hlist" "vlist" "unset") (set-sizes box-width box-height box-depth))
        (("rule") (set-sizes rule-width rule-height rule-depth))))
    0))

(defun list-of (node)
  (node-type-case node
    (("hlist" "vlist") (box-list node))
    (("sub_box" "sub_mlist") (kernel-list node))
    (("ins") (ins-list node))
    (("adjust") (adjust-list node))))

(defboth "getlist" (api)
  (push-list library state (list-of (lenient-node library state api)) api)
  1)

(defdirect "setlist"
  (let ((node (direct-node library state 1)))
    (macrolet ((set-list (accessor) `(setf (,accessor node) (number-or-null library state 2))))
      (node-type-case node
        (("hlist" "vlist") (set-list box-list))
        (("sub_box" "sub_mlist") (set-list kernel-list))
        (("ins") (set-list ins-list))
        (("adjust") (set-list adjust-list))))
    0))

(defun whatsit-code-p (node &rest names)
  (and (whatsit-p node) (member (whatsit-name (node-subtype node)) names :test #'equal)))

(defdirect "getdata"
  (let ((node (direct-node library state 1)))
    (cond ((glyph-p node) (results (push-integer state (glyph-data node))))
          ((boundary-p node) (results (push-integer state (boundary-value node))))
          ((user-whatsit-p node) (results (push-user-value library state node :direct)))
          ((literal-p node)
           (push-literal-data state node)
           (push-integer state (literal-mode node))
           2)
          ((late-lua-p node) (results (push-late-lua-data library state node)))
          ((set-matrix-p node) (results (push-token-string library state (set-matrix-data node))))
          ((whatsit-code-p node "special" "late_special")
           (results (push-token-string library state (write-whatsit-tokens node))))
          ((whatsit-code-p node "write")
           (results (push-expanded-tokens library state (write-whatsit-tokens node))))
          (t (push-nils 1)))))

(defdirect "setdata"
  (let ((node (direct-node library state 1)))
    (cond ((glyph-p node) (setf (glyph-data node) (to-halfword state 2)))
          ((boundary-p node) (setf (boundary-value node) (to-halfword state 2)))
          ((user-whatsit-p node) (set-user-value library state node 2))
          ((literal-p node)
           (if (lua:lua-table-p state 2)
               (set-literal-tokens library state node 2)
               (set-literal-data library state node 2))
           (when (number-p state 3) (setf (literal-mode node) (to-quarterword state 3))))
          ((late-lua-p node) (set-late-lua-data library state node 2))
          ((set-matrix-p node) (setf (set-matrix-data node) (tokens-argument library state 2)))
          ((whatsit-code-p node "special" "late_special" "write")
           (setf (write-whatsit-tokens node) (tokens-argument library state 2))))
    0))

(defboth "getnext" (api)
  (let ((node (lenient-node library state api)))
    (push-link library state (and node (node-next node)) api)
    1))

(defboth "getprev" (api)
  (let ((node (lenient-node library state api)))
    (push-link library state (and node (node-prev node)) api)
    1))

(defboth "getboth" (api)
  (let ((node (lenient-node library state api)))
    (results (push-link library state (and node (node-prev node)) api)
      (push-link library state (and node (node-next node)) api))))

(defnode "next"
  (let ((node (userdata-node library state 1)))
    (push-node library state (and node (node-next node)))
    1))

(defnode "prev"
  (let ((node (userdata-node library state 1)))
    (push-node library state (and node (node-prev node)))
    1))

(defdirect "setnext"
  (let ((node (direct-node library state 1)))
    (when node (setf (node-next node) (number-or-null library state 2)))
    0))

(defdirect "setprev"
  (let ((node (direct-node library state 1)))
    (when node (setf (node-prev node) (number-or-null library state 2)))
    0))

(defdirect "setboth"
  (let ((node (direct-node library state 1)))
    (when node
      (setf (node-prev node) (number-or-null library state 2)
            (node-next node) (number-or-null library state 3)))
    0))

(defdirect "setlink"
  (let ((head nil) (tail nil))
    (loop for i from 1 to (top state)
          do (cond ((number-p state i)
                    (let ((node (direct-node library state i)))
                      (unless (eq node tail)
                        (cond (tail (setf (node-next tail) node
                                          (prev-of library node) tail))
                              ((> i 1) (setf (node-prev node) nil)))
                        (setf tail node)
                        (unless head (setf head tail)))))
                   (tail (setf (node-next tail) nil))))
    (push-direct library state head)
    1))

(defdirect "setsplit"
  (when (and (number-p state 1) (number-p state 2))
    (let ((left (direct-node library state 1)) (right (direct-node library state 2)))
      (unless (eq left right)
        (setf (prev-of library (next-of library left)) nil
              (next-of library (prev-of library right)) nil))
      (setf (next-of library left) nil
            (prev-of library right) nil)))
  0)

(defdirect "getwidth"
  (let ((node (direct-node library state 1)))
    (flet ((width-and (expansion)
             (cond ((lua:lua-to-boolean state 2)
                    (push-integer state expansion)
                    2)
                   (t 1))))
      (node-type-case node
        (("glyph")
         (lua:lua-push-number state (values (call-hook library :char-dimensions (glyph-font node)
                                                       (glyph-char node))))
         (width-and (glyph-expansion node)))
        (("kern")
         (push-integer state (kern-width node))
         (width-and (kern-expansion node)))
        (("glue" "glue_spec" "math") (results (push-integer state (spacing-width node))))
        (("ins") (results (push-integer state (ins-cost node))))
        (("margin_kern") (results (push-integer state (margin-kern-width node))))
        (t (results (push-integer-or-nil state (values (size-of node)))))))))

(defdirect "setwidth"
  (let ((node (direct-node library state 1)) (width (number-or-zero state 2 #'to-rounded)))
    (node-type-case node
      (("hlist" "vlist" "unset") (setf (box-width node) width))
      (("rule") (setf (rule-width node) width))
      (("glue" "glue_spec" "math") (setf (spacing-width node) width))
      (("kern") (setf (kern-width node) width))
      (("margin_kern") (setf (margin-kern-width node) width))
      (("ins") (setf (ins-cost node) width))
      ;; For a radical LuaTeX sets a word that no Lua function shows.
      (("fraction") (setf (fraction-thickness node) width)))
    0))

(defmacro define-dimension (name position box rule ins fence)
  `(progn
     (defdirect ,(concatenate 'string "get" name)
       (let ((node (direct-node library state 1)))
         (node-type-case node
           (("glyph") (push-char-dimension library state node ,position))
           (("ins") (push-integer state (,ins node)))
           (("fence") (push-integer state (,fence node)))
           (("hlist" "vlist" "unset") (push-integer state (,box node)))
           (("rule") (push-integer state (,rule node)))
           (t (push-nil state)))
         1))
     (defdirect ,(concatenate 'string "set" name)
       (let ((node (direct-node library state 1)) (size (number-or-zero state 2 #'to-rounded)))
         (node-type-case node
           (("hlist" "vlist" "unset") (setf (,box node) size))
           (("rule") (setf (,rule node) size))
           (("fence") (setf (,fence node) size)))
         0))))

(define-dimension "height" 1 box-height rule-height ins-height noad-height)
(define-dimension "depth" 2 box-depth rule-depth ins-depth noad-depth)

(defdirect "getshift"
  (let ((node (direct-node library state 1)))
    (push-integer-or-nil state (node-type-case node (("hlist" "vlist") (box-shift node))))
    1))

(defdirect "setshift"
  (let ((node (direct-node library state 1)))
    (node-type-case node
      (("hlist" "vlist") (setf (box-shift node) (number-or-zero state 2 #'to-rounded))))
    0))

;;; Glue

(defun glue-values (library node)
  "Width, stretch, shrink and the orders of a node that has them, or NIL."
  (node-type-case node
    (("glue" "glue_spec" "math")
     (list (spacing-width node) (spacing-stretch node) (spacing-shrink node)
           (spacing-stretch-order node) (spacing-shrink-order node)))
    (("ins")
     (list (ins-cost node) (ins-depth node) (ins-shrink library node)
           (ins-stretch-order library node) (ins-height node)))))

(defun push-glue (library state node)
  (let ((values (glue-values library node)))
    (cond (values (dolist (value values 5) (push-integer state value)))
          (t (node-type-case node
               (("hlist" "vlist")
                (results (lua:lua-push-number state (single-to-double (box-glue-set node)))
                  (push-integer state (box-glue-order node))
                  (push-integer state (box-glue-sign node)))))))))

(defun set-glue (state node)
  "Set missing values to 0. For a list this returns the last three arguments, as LuaTeX does."
  (flet ((value (index reader) (number-or-zero state index reader)))
    (node-type-case node
      (("glue" "glue_spec" "math")
       (setf (spacing-width node) (value 2 #'to-rounded)
             (spacing-stretch node) (value 3 #'to-rounded)
             (spacing-shrink node) (value 4 #'to-rounded)
             (spacing-stretch-order node) (value 5 #'to-halfword)
             (spacing-shrink-order node) (value 6 #'to-halfword))
       0)
      (("hlist" "vlist")
       (setf (box-glue-set node) (if (number-p state 2) (to-single state 2) 0f0)
             (box-glue-order node) (value 3 #'to-quarterword)
             (box-glue-sign node) (value 4 #'to-quarterword))
       (min 3 (top state)))
      (t 0))))

(defun push-zero-glue-p (library state node)
  (let ((values (glue-values library node)))
    (cond (values (push-boolean state (every #'zerop (subseq values 0 3))) 1)
          (t (node-type-case node
               (("hlist" "vlist")
                (push-boolean state (and (not (sb-ext:float-nan-p (box-glue-set node)))
                                         (zerop (box-glue-set node))
                                         (zerop (box-glue-order node))
                                         (zerop (box-glue-sign node))))
                1))))))

(defun no-glue () (raise "glue (spec) or list expected"))

(defnode "getglue"
  (or (push-glue library state (check-node library state 1)) (no-glue)))
(defdirect "getglue"
  (or (push-glue library state (direct-node library state 1)) 0))
(defnode "setglue" (set-glue state (check-node library state 1)))
(defdirect "setglue" (set-glue state (direct-node library state 1)))
(defnode "is_zero_glue"
  (or (push-zero-glue-p library state (check-node library state 1)) (no-glue)))
(defdirect "is_zero_glue"
  (or (push-zero-glue-p library state (direct-node library state 1)) 0))

(defun round-away (number)
  "C's round, limited to an int as LuaTeX's zround does."
  (declare (type double-float number))
  (cond ((sb-ext:float-nan-p number) 0)
        ((> number 2147483647d0) 2147483647)
        ((< number -2147483647d0) -2147483647)
        ((minusp number) (- (floor (+ (- number) 0.5d0))))
        (t (values (floor (+ number 0.5d0))))))

(defun effective-width (glue parent)
  (let ((width (float (spacing-width glue) 1d0)) (set (single-to-double (box-glue-set parent))))
    (sb-int:with-float-traps-masked (:overflow :invalid :inexact)
      (case (box-glue-sign parent)
        (1 (if (= (spacing-stretch-order glue) (box-glue-order parent))
               (+ width (* (spacing-stretch glue) set))
               width))
        (2 (if (= (spacing-shrink-order glue) (box-glue-order parent))
               (- width (* (spacing-shrink glue) set))
               width))
        (t width)))))

(defboth "effective_glue" (api)
  (let ((glue (lenient-node library state api)))
    (if (not (glue-p glue))
        (push-nil state)
        (let ((parent (if (eq api :direct)
                          (direct-node library state 2)
                          (userdata-node library state 2))))
          (if (and parent (<= (node-id parent) +vlist+))
              (let ((width (effective-width glue parent)))
                (if (lua:lua-to-boolean state 3)
                    (push-integer state (round-away width))
                    (lua:lua-push-number state width)))
              (push-integer state (spacing-width glue)))))
    1))

;;; SyncTeX

(defun synctex-node-p (node)
  (node-type-case node
    (("glyph" "glue" "kern" "hlist" "vlist" "unset" "rule" "math") t)))

(defdirect "set_synctex_fields"
  (let ((node (direct-node library state 1))
        (tag (to-halfword state 2)) (line (to-halfword state 3)))
    (when (synctex-node-p node)
      (unless (zerop tag) (setf (synctex-tag library node) tag))
      (unless (zerop line) (setf (synctex-line library node) line)))
    0))

(defdirect "get_synctex_fields"
  (let ((node (direct-node library state 1)))
    (if (synctex-node-p node)
        (results (push-integer state (synctex-tag library node))
          (push-integer state (synctex-line library node)))
        0)))
