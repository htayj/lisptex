(in-package :lisptex.nodes)

(defvar *copy-datum* nil
  "Called with a kind (:TOKENS or :LUA) and a value whenever a copied node refers to that value
again; returns the value for the copy. NIL shares the value.")

(defvar *release-datum* nil
  "Called with a kind and a value when a flushed node drops the value.")

(defvar *node-copied* nil
  "Called with the copy and the original of a node that can have attributes (properties).")

(defvar *node-flushed* nil
  "Called with every flushed node that can have attributes (properties).")

(defvar *synctex-new-node* nil)
(defvar *synctex-new-glyph* nil)
(defvar *synctex-copy-node* nil)

(defun datum-kind (literal-kind)
  (case literal-kind (0 :tokens) (1 :lua)))

(defun copied-datum (kind value)
  (if (and *copy-datum* kind value) (funcall *copy-datum* kind value) value))

(defun release-datum (kind value)
  (when (and *release-datum* kind value) (funcall *release-datum* kind value)))

(defun make-whatsit-node (subtype)
  (macrolet ((make (constructor) `(,constructor :id +whatsit+ :subtype subtype)))
    (whatsit-case subtype
      ("open" (make %make-open-whatsit))
      (("write" "close" "special" "late_special") (make %make-write-whatsit))
      ("late_lua" (make %make-late-lua))
      ("user_defined" (make %make-user-whatsit))
      (("pdf_literal" "pdf_late_literal") (make %make-literal))
      ("pdf_refobj" (make %make-object-reference))
      ("pdf_annot" (make %make-annotation))
      ("pdf_start_link" (make %make-start-link))
      ("pdf_dest" (make %make-destination))
      ("pdf_action" (make %make-action))
      (("pdf_thread" "pdf_start_thread") (make %make-thread))
      (("pdf_thread_data" "pdf_link_data") (make %make-region))
      ("pdf_colorstack" (make %make-color-stack))
      ("pdf_setmatrix" (make %make-set-matrix))
      ("pdf_link_state" (make %make-link-state))
      (t (make %make-whatsit)))))

(defun make-bare-node (id subtype)
  (macrolet ((make (constructor &rest arguments)
               `(,constructor :id id :subtype subtype ,@arguments)))
    (type-case id
      ("glyph" (make %make-glyph))
      ("glue" (make %make-glue))
      ("kern" (make %make-kern))
      ("penalty" (make %make-penalty))
      (("hlist" "vlist") (make %make-box))
      ("unset" (make %make-box :width +null-flag+ :direction 0))
      ("rule" (make %make-rule))
      ("disc" (make %make-disc))
      ("whatsit" (make-whatsit-node subtype))
      ("math" (make %make-math))
      ("glue_spec" (make %make-glue-spec))
      ("ins" (make %make-ins))
      ("mark" (make %make-mark))
      ("adjust" (make %make-adjust))
      ("boundary" (make %make-boundary))
      ("local_par" (make %make-local-par))
      ("dir" (make %make-dir))
      ("margin_kern" (make %make-margin-kern))
      (("style" "choice") (make %make-choice))
      ("noad" (make %make-noad :fam -1))
      ("radical" (make %make-radical))
      ("fraction" (make %make-fraction :fam -1))
      ("accent" (make %make-accent))
      ("fence" (make %make-fence))
      (("math_char" "math_text_char" "sub_box" "sub_mlist") (make %make-kernel))
      ("delim" (make %make-delim))
      ("page_insert" (make %make-page-insert))
      ("split_insert" (make %make-split-insert))
      ("span" (make %make-span))
      ("nested_list" (make %make-nesting))
      ("attribute" (make %make-attribute))
      ("attribute_list" (make %make-attribute-list))
      (t (make %make-plain)))))

(defun make-static-node (id &optional (subtype 0))
  "A preallocated sentinel node not counted in *USAGE*."
  (unless (known-type-p id)
    (node-error "invalid node type id: ~a" id))
  (when (and (= id +whatsit+) (not (known-whatsit-p subtype)))
    (node-error "invalid whatsit type id: ~a" subtype))
  (make-bare-node id (ldb (byte 16 0) subtype)))

(defun new-node (id &optional (subtype 0))
  "A node of type ID with LuaTeX's initial values and the current attributes."
  (unless (known-type-p id)
    (node-error "invalid node type id: ~a" id))
  (when (and (= id +whatsit+) (not (known-whatsit-p subtype)))
    (node-error "invalid whatsit type id: ~a" subtype))
  (let ((node (make-bare-node id (ldb (byte 16 0) subtype))))
    (count-node id (node-subtype node) 1)
    (when *synctex-new-node*
      (funcall (the function *synctex-new-node*) node id (node-subtype node)))
    (when (type-has-attributes-p id)
      (build-attribute-list node))
    node))

(defun retype-node (node id &optional (subtype (node-subtype node)))
  "Change the type in place. ID must be of a type represented by the same structure."
  (count-node (node-id node) (node-subtype node) -1)
  (setf (node-id node) id
        (node-subtype node) subtype)
  (count-node id subtype 1)
  node)

(defun couple-nodes (a b)
  (setf (node-next a) b
        (node-prev b) a))

(defun uncouple-node (node)
  (setf (node-next node) nil
        (node-prev node) nil))

(defun fix-node-list (head)
  "Set the prev links of a list and return its last node."
  (and head
       (loop for node = head then next
             for next = (node-next node)
             while next do (setf (node-prev next) node)
             finally (return node))))

(defmacro do-nodes ((node head &optional result) &body body)
  "NODE may be flushed or relinked by BODY."
  (let ((next (gensym "NEXT")))
    `(do* ((,node ,head ,next)
           (,next (and ,node (node-next ,node)) (and ,node (node-next ,node))))
          ((null ,node) ,result)
       ,@body)))

(defun free-node-message (action node)
  (if (glyph-p node)
      (format nil "attempt to ~a glyph (~c) node ~d, ignored" action
              (code-char (ldb (byte 8 0) (glyph-char node)))
              (node-number-for-message node))
      (format nil "attempt to ~a ~a node ~d, ignored" action
              (if (= (node-id node) +whatsit+)
                  (or (whatsit-name (node-subtype node)) "(null)")
                  (node-type-name (node-id node)))
              (node-number-for-message node))))

(defmacro copy-fields (copier node &rest accessors)
  `(progn ,@(loop for accessor in accessors
                  collect `(setf (,accessor ,node) (funcall ,copier (,accessor ,node))))))

(defun copy-disc-lists (node)
  (flet ((copied (head)
           (let ((copy (copy-structure head)))
             (when (node-next head)
               (fill-nesting copy (copy-node-list (node-next head))))
             copy)))
    (copy-fields #'copied node disc-pre-head disc-post-head disc-replace-head)))

(defun copy-whatsit-contents (node)
  (flet ((tokens (value) (copied-datum :tokens value)))
    (whatsit-case (node-subtype node)
      (("write" "special" "late_special") (copy-fields #'tokens node write-whatsit-tokens))
      ("late_lua"
       (copy-fields #'tokens node late-lua-name)
       (setf (late-lua-data node)
             (copied-datum (datum-kind (late-lua-kind node)) (late-lua-data node))))
      ("user_defined"
       (let ((value (user-whatsit-value node)))
         (case (code-char (user-whatsit-kind node))
           (#\a (when (attribute-list-p value) (retain-attributes value)))
           (#\l (unless (eql value 0)
                  (setf (user-whatsit-value node) (copied-datum :lua value))))
           (#\n (when (node-p value)
                  (setf (user-whatsit-value node) (copy-node-list value))))
           (#\t (copy-fields #'tokens node user-whatsit-value)))))
      (("pdf_literal" "pdf_late_literal")
       (setf (literal-data node)
             (copied-datum (datum-kind (literal-kind node)) (literal-data node))))
      ("pdf_colorstack"
       (when (<= (color-stack-command node) 1) (copy-fields #'tokens node color-stack-data)))
      ("pdf_setmatrix" (copy-fields #'tokens node set-matrix-data))
      ("pdf_annot" (copy-fields #'tokens node annotation-data))
      ("pdf_start_link"
       (copy-fields #'tokens node start-link-attributes)
       (when (start-link-action node) (incf (action-references (start-link-action node)))))
      ("pdf_dest"
       (when (plusp (destination-named node)) (copy-fields #'tokens node destination-target)))
      (("pdf_thread" "pdf_start_thread")
       (when (plusp (thread-named node)) (copy-fields #'tokens node thread-target))
       (copy-fields #'tokens node thread-attributes)))))

(defun copy-contents (node)
  "Give NODE, a shallow copy, its own sublists. The middle delimiter of a fraction and the skip
of an insertion stay shared, as in LuaTeX."
  (flet ((tokens (value) (copied-datum :tokens value))
         (single (value) (and value (copy-node value))))
    (type-case (node-id node)
      ("glyph" (copy-fields #'copy-node-list node glyph-components))
      ("glue" (copy-fields #'copy-node-list node glue-leader))
      (("hlist" "vlist" "unset") (copy-fields #'copy-node-list node box-list))
      ("disc" (copy-disc-lists node))
      ("ins" (copy-fields #'copy-node-list node ins-list))
      ("margin_kern" (copy-fields #'single node margin-kern-glyph))
      ("mark" (copy-fields #'tokens node mark-tokens))
      ("adjust" (copy-fields #'copy-node-list node adjust-list))
      ("choice"
       (copy-fields #'copy-node-list node choice-display choice-text choice-script
                    choice-script-script))
      ("noad" (copy-fields #'copy-node-list node noad-nucleus noad-sub noad-sup))
      ("radical"
       (copy-fields #'copy-node-list node noad-nucleus noad-sub noad-sup radical-degree)
       (copy-fields #'single node radical-left))
      ("accent"
       (copy-fields #'copy-node-list node noad-nucleus noad-sub noad-sup accent-top accent-bottom
                    accent-overlay))
      ("fence" (copy-fields #'single node fence-delim))
      (("sub_box" "sub_mlist") (copy-fields #'copy-node-list node kernel-list))
      ("fraction"
       (copy-fields #'copy-node-list node fraction-numerator fraction-denominator)
       (copy-fields #'single node fraction-left fraction-right))
      ("local_par" (copy-fields #'copy-node-list node local-par-left-box local-par-right-box))
      ("whatsit" (copy-whatsit-contents node)))))

(defun copy-node (node)
  "A copy of NODE alone, with copies of its sublists, sharing its attribute list."
  (when (node-freed node)
    (warn 'node-warning :message (free-node-message "copy free" node))
    (return-from copy-node (new-node +temp+)))
  (let ((copy (copy-structure node)))
    (count-node (node-id copy) (node-subtype copy) 1)
    (when *synctex-copy-node*
      (funcall (the function *synctex-copy-node*) copy))
    (when (has-attributes-p copy)
      (retain-attributes (attributed-attr copy))
      (setf (node-prev copy) nil)
      (when *node-copied* (funcall *node-copied* copy node)))
    (setf (node-next copy) nil)
    (copy-contents copy)
    copy))

(defun copy-node-list (head &optional end)
  "A copy of the list from HEAD up to but not including END."
  (let ((first nil) (last nil))
    (loop for node = head then (node-next node)
          until (eq node end)
          do (let ((copy (copy-node node)))
               (if last (couple-nodes last copy) (setf first copy))
               (setf last copy)))
    first))

(defun flush-whatsit-contents (node)
  (flet ((tokens (value) (release-datum :tokens value)))
    (whatsit-case (node-subtype node)
      (("special" "late_special") (tokens (write-whatsit-tokens node)))
      ("late_lua"
       (tokens (late-lua-name node))
       (release-datum (datum-kind (late-lua-kind node)) (late-lua-data node)))
      ("user_defined"
       (let ((value (user-whatsit-value node)))
         (case (code-char (user-whatsit-kind node))
           (#\a (when (node-p value) (release-attributes value)))
           ((#\d #\s))
           (#\l (unless (eql value 0) (release-datum :lua value)))
           (#\n (when (node-p value) (flush-node-list value)))
           (#\t (tokens value))
           (t (cerror "Free the node without freeing its value." 'node-error
                      :message "Unidentified user defined whatsit")))))
      (("pdf_literal" "pdf_late_literal")
       (release-datum (datum-kind (literal-kind node)) (literal-data node)))
      ("pdf_colorstack"
       (when (<= (color-stack-command node) 1) (tokens (color-stack-data node))))
      ("pdf_setmatrix" (tokens (set-matrix-data node)))
      ("pdf_annot" (tokens (annotation-data node)))
      ("pdf_start_link"
       (tokens (start-link-attributes node))
       (let ((action (start-link-action node)))
         (when action
           (if (zerop (action-references action))
               (flush-node action)
               (decf (action-references action))))))
      ("pdf_dest" (when (plusp (destination-named node)) (tokens (destination-target node))))
      ("pdf_action"
       (cond ((= (action-kind node) 3) (tokens (action-tokens node)))
             (t (tokens (action-file node))
                (cond ((zerop (action-kind node)) (tokens (action-tokens node)))
                      ((logbitp 0 (action-named node)) (tokens (action-target node))))
                (when (logbitp 1 (action-named node)) (tokens (action-structure node))))))
      (("pdf_thread" "pdf_start_thread")
       (when (plusp (thread-named node)) (tokens (thread-target node)))
       (tokens (thread-attributes node))))))

(defun flush-contents (node)
  (macrolet ((lists (&rest accessors)
               `(progn ,@(loop for accessor in accessors
                               collect `(flush-node-list (,accessor node))))))
    (type-case (node-id node)
      ("glyph" (lists glyph-components))
      ("glue" (lists glue-leader))
      (("hlist" "vlist" "unset") (lists box-list))
      ("disc" (lists disc-pre disc-post disc-replace))
      ("ins" (lists ins-list))
      ("margin_kern" (flush-node (margin-kern-glyph node)))
      ("mark" (release-datum :tokens (mark-tokens node)))
      ("adjust" (lists adjust-list))
      ("choice" (lists choice-display choice-text choice-script choice-script-script))
      ("noad" (lists noad-nucleus noad-sub noad-sup))
      ("radical"
       (lists noad-nucleus noad-sub noad-sup radical-degree)
       (flush-node (radical-left node)))
      ("accent" (lists noad-nucleus noad-sub noad-sup accent-top accent-bottom accent-overlay))
      ("fence" (lists fence-delim))
      (("sub_box" "sub_mlist") (lists kernel-list))
      ("fraction"
       (lists fraction-numerator fraction-denominator)
       (flush-node (fraction-left node))
       (flush-node (fraction-right node)))
      ("local_par" (lists local-par-left-box local-par-right-box))
      ("whatsit" (flush-whatsit-contents node))
      ("align_record" (node-error "flushing weird node type ~d" +align-record+)))))

(defun check-not-freed (node)
  (when (node-freed node)
    (error 'node-error :message (free-node-message "double-free" node))))

(defun flush-node (node)
  "Free NODE, its sublists and its reference to its attributes."
  (when node
    (check-not-freed node)
    (flush-contents node)
    (when (has-attributes-p node)
      (release-attributes (attributed-attr node))
      (when *node-flushed* (funcall *node-flushed* node)))
    (setf (node-next node) nil
          (node-freed node) t)
    (count-node (node-id node) (node-subtype node) -1))
  (values))

(defun flush-node-list (head)
  (when head (check-not-freed head))
  (do-nodes (node head (values))
    (flush-node node)))

(defun raw-glyph ()
  "A glyph without attributes, and without the language defaults of NEW-NODE."
  (count-node +glyph+ 0 1)
  (let ((glyph (%make-glyph :id +glyph+ :language-data 0)))
    (when *synctex-new-glyph*
      (funcall (the function *synctex-new-glyph*) glyph))
    glyph))

(defun new-glyph (font char)
  "A processed glyph. The caller checks that the character exists."
  (let ((glyph (build-attribute-list (raw-glyph))))
    (setf (glyph-font glyph) font
          (glyph-char glyph) char)
    glyph))

(defun new-character (font char language-data)
  "A glyph still to be hyphenated, ligatured and kerned."
  (let ((glyph (new-glyph font char)))
    (setf (node-subtype glyph) 1
          (glyph-language-data glyph) language-data)
    glyph))

(defun new-rule (&optional (subtype 0))
  (new-node +rule+ subtype))

(defun new-null-box (direction)
  (let ((box (new-node +hlist+)))
    (setf (box-direction box) direction)
    box))

(defun new-disc (penalty &optional (subtype 0))
  (let ((disc (new-node +disc+ subtype)))
    (setf (disc-penalty disc) penalty)
    disc))

(defun new-math (surround subtype)
  (let ((math (new-node +math+ subtype)))
    (setf (math-surround math) surround)
    math))

(defun copy-spacing (from to)
  (setf (spacing-width to) (spacing-width from)
        (spacing-stretch to) (spacing-stretch from)
        (spacing-shrink to) (spacing-shrink from)
        (spacing-stretch-order to) (spacing-stretch-order from)
        (spacing-shrink-order to) (spacing-shrink-order from))
  to)

(defun new-spec (&optional spacing)
  "A glue specification with the values of a specification or glue node, or zero."
  (let ((spec (new-node +glue-spec+)))
    (if (or (glue-spec-p spacing) (glue-p spacing))
        (copy-spacing spacing spec)
        spec)))

(defun new-glue (spec &optional (subtype 0))
  (copy-spacing spec (new-node +glue+ subtype)))

(defun new-parameter-glue (spec parameter)
  "Glue from the skip parameter numbered PARAMETER, counting from \\lineskip = 0."
  (new-glue spec (1+ parameter)))

(defun new-kern (width &optional (subtype 0))
  (let ((kern (new-node +kern+ 0)))
    (setf (node-subtype kern) (ldb (byte 16 0) subtype)
          (kern-width kern) width)
    kern))

(defun new-penalty (amount &optional (subtype 0))
  (let ((penalty (new-node +penalty+ subtype)))
    (setf (penalty-amount penalty) amount)
    penalty))

(defun make-local-par (subtype &key (direction 0) (inter-penalty 0) (broken-penalty 0)
                                 left-box right-box)
  "A local_par node with copies of the boxes. The caller runs the insert_local_par callback."
  (let ((node (new-node +local-par+ subtype)))
    (setf (local-par-direction node) direction
          (local-par-inter-penalty node) inter-penalty
          (local-par-broken-penalty node) broken-penalty)
    (when left-box
      (setf (local-par-left-box node) (copy-node-list left-box)
            (local-par-left-width node) (box-width left-box)))
    (when right-box
      (setf (local-par-right-box node) (copy-node-list right-box)
            (local-par-right-width node) (box-width right-box)))
    node))
