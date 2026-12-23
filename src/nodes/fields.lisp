(in-package :lisptex.nodes)

(defstruct (field (:constructor make-field (name hidden reader writer)))
  (name "" :type string)
  (hidden nil :type boolean)
  (reader nil :type (or null function))
  (writer nil :type (or null function)))

(export '(field-name field-hidden field-reader field-writer))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-field (entry)
    (destructuring-bind (name accessor &optional hidden) entry
      `(make-field ,name ,(eq hidden :hidden)
                   ,(and accessor `(lambda (node) (,accessor node)))
                   ,(and accessor `(lambda (value node) (setf (,accessor node) value))))))

  (defparameter *spacing-fields*
    '(("width" spacing-width) ("stretch" spacing-stretch) ("shrink" spacing-shrink)
      ("stretch_order" spacing-stretch-order) ("shrink_order" spacing-shrink-order)))

  (defparameter *script-fields*
    '(("nucleus" noad-nucleus) ("sub" noad-sub) ("sup" noad-sup)))

  (defparameter *region-fields*
    '(("width" region-width) ("depth" region-depth) ("height" region-height))))

(defmacro define-fields (table size lookup &body clauses)
  "Each clause is (names . entries), an entry being (field accessor [:hidden]) or, spliced, the
name of a list of entries. Hidden fields work in NODE-FIELD but are not reported."
  `(progn
     (declaim (type simple-vector ,table))
     (defparameter ,table
       (let ((fields (make-array ,size :initial-element nil)))
         ,@(loop for (names . entries) in clauses
                 for forms = (loop for entry in entries
                                   if (symbolp entry)
                                     append (mapcar #'expand-field (symbol-value entry))
                                   else collect (expand-field entry))
                 append (loop for name in (if (listp names) names (list names))
                              collect `(setf (svref fields ,(funcall lookup name))
                                             (list ,@forms))))
         fields))))

(define-fields *type-fields* 50 node-type-id
  (("hlist" "vlist")
   ("attr" node-attributes) ("width" box-width) ("depth" box-depth) ("height" box-height)
   ("dir" box-direction) ("shift" box-shift) ("glue_order" box-glue-order)
   ("glue_sign" box-glue-sign) ("glue_set" box-glue-set) ("head" box-list))
  ("rule"
   ("attr" node-attributes) ("width" rule-width) ("depth" rule-depth) ("height" rule-height)
   ("dir" rule-direction) ("index" rule-index) ("left" rule-left) ("right" rule-right)
   ("transform" rule-transform :hidden))
  ("ins"
   ("attr" node-attributes) ("cost" ins-cost) ("depth" ins-depth) ("height" ins-height)
   ("spec" ins-split-top) ("head" ins-list))
  ("mark" ("attr" node-attributes) ("class" mark-class) ("mark" mark-tokens))
  ("adjust" ("attr" node-attributes) ("head" adjust-list))
  ("boundary" ("attr" node-attributes) ("value" boundary-value))
  ("disc"
   ("attr" node-attributes) ("pre" disc-pre) ("post" disc-post) ("replace" disc-replace)
   ("penalty" disc-penalty))
  ("local_par"
   ("attr" node-attributes) ("pen_inter" local-par-inter-penalty)
   ("pen_broken" local-par-broken-penalty) ("dir" local-par-direction)
   ("box_left" local-par-left-box) ("box_left_width" local-par-left-width)
   ("box_right" local-par-right-box) ("box_right_width" local-par-right-width))
  ("dir" ("attr" node-attributes) ("dir" dir-direction) ("level" dir-level))
  ("math" ("attr" node-attributes) ("surround" math-surround) *spacing-fields*)
  ("glue" ("attr" node-attributes) ("leader" glue-leader) *spacing-fields*)
  ("kern" ("attr" node-attributes) ("kern" kern-width) ("expansion_factor" kern-expansion))
  ("penalty" ("attr" node-attributes) ("penalty" penalty-amount))
  ("unset"
   ("attr" node-attributes) ("width" box-width) ("depth" box-depth) ("height" box-height)
   ("dir" box-direction) ("shrink" box-shrink) ("glue_order" box-glue-order)
   ("glue_sign" box-glue-sign) ("stretch" box-stretch) ("span" node-subtype) ("head" box-list)
   ("count" node-subtype :hidden))
  ("style" ("attr" node-attributes) ("style" node-subtype))
  ("choice"
   ("attr" node-attributes) ("display" choice-display) ("text" choice-text)
   ("script" choice-script) ("scriptscript" choice-script-script))
  ("noad" ("attr" node-attributes) *script-fields* ("options" noad-options :hidden))
  ("radical"
   ("attr" node-attributes) *script-fields* ("left" radical-left) ("degree" radical-degree)
   ("width" noad-width) ("options" noad-options))
  ("fraction"
   ("attr" node-attributes) ("width" fraction-thickness) ("num" fraction-numerator)
   ("denom" fraction-denominator) ("left" fraction-left) ("right" fraction-right)
   ("middle" fraction-middle) ("fam" noad-fam) ("options" noad-options))
  ("accent"
   ("attr" node-attributes) *script-fields* ("accent" accent-top) ("bot_accent" accent-bottom)
   ("top_accent" accent-top) ("overlay_accent" accent-overlay) ("fraction" accent-fraction))
  ("fence"
   ("attr" node-attributes) ("delim" fence-delim) ("italic" noad-italic) ("height" noad-height)
   ("depth" noad-depth) ("options" noad-options) ("class" fence-class))
  (("math_char" "math_text_char")
   ("attr" node-attributes) ("fam" kernel-fam) ("char" kernel-char))
  (("sub_box" "sub_mlist") ("attr" node-attributes) ("head" kernel-list))
  ("delim"
   ("attr" node-attributes) ("small_fam" delim-small-fam) ("small_char" delim-small-char)
   ("large_fam" delim-large-fam) ("large_char" delim-large-char))
  ("margin_kern" ("attr" node-attributes) ("width" margin-kern-width) ("glyph" margin-kern-glyph))
  ("glyph"
   ("attr" node-attributes) ("char" glyph-char) ("font" glyph-font) ("lang" glyph-language)
   ("left" glyph-left-min) ("right" glyph-right-min) ("uchyph" glyph-uc-hyph)
   ("components" glyph-components) ("xoffset" glyph-x-offset) ("yoffset" glyph-y-offset)
   ("width" nil) ("height" nil) ("depth" nil) ("expansion_factor" glyph-expansion)
   ("data" glyph-data))
  ("page_insert"
   ("height" page-insert-height) ("last_ins_ptr" page-insert-last-insert)
   ("best_ins_ptr" page-insert-best-insert) *spacing-fields*)
  ("split_insert"
   ("height" page-insert-height) ("last_ins_ptr" page-insert-last-insert)
   ("best_ins_ptr" page-insert-best-insert) ("broken_ptr" split-insert-broken-pointer)
   ("broken_ins" split-insert-broken-insert))
  ("attribute" ("number" attribute-number) ("value" attribute-value))
  ("glue_spec" *spacing-fields*))

(define-fields *whatsit-fields* 34 whatsit-code
  ("open"
   ("attr" node-attributes) ("stream" open-whatsit-stream) ("name" open-whatsit-name)
   ("area" open-whatsit-area) ("ext" open-whatsit-extension))
  ("write"
   ("attr" node-attributes) ("stream" write-whatsit-stream) ("data" write-whatsit-tokens))
  ("close" ("attr" node-attributes) ("stream" write-whatsit-stream))
  (("special" "late_special") ("attr" node-attributes) ("data" write-whatsit-tokens))
  (("save_pos" "pdf_end_link" "pdf_end_thread" "pdf_save" "pdf_restore") ("attr" node-attributes))
  ("late_lua"
   ("attr" node-attributes) ("reg" late-lua-register) ("data" late-lua-data)
   ("name" late-lua-name) ("string" late-lua-data))
  ("user_defined"
   ("attr" node-attributes) ("user_id" user-whatsit-number) ("type" user-whatsit-kind)
   ("value" user-whatsit-value))
  (("pdf_literal" "pdf_late_literal")
   ("attr" node-attributes) ("mode" literal-mode) ("data" literal-data))
  ("pdf_refobj" ("attr" node-attributes) ("objnum" object-reference-object))
  ("pdf_annot"
   ("attr" node-attributes) *region-fields* ("objnum" annotation-object)
   ("data" annotation-data))
  ("pdf_start_link"
   ("attr" node-attributes) *region-fields* ("objnum" start-link-object)
   ("link_attr" start-link-attributes) ("action" start-link-action))
  ("pdf_dest"
   ("attr" node-attributes) *region-fields* ("named_id" destination-named)
   ("dest_id" destination-target) ("dest_type" destination-kind) ("xyz_zoom" destination-zoom)
   ("objnum" destination-object))
  ("pdf_action"
   ("action_type" action-kind) ("named_id" action-named) ("action_id" action-target)
   ("file" action-file) ("new_window" action-new-window) ("data" action-tokens)
   ("struct_id" action-structure))
  (("pdf_thread" "pdf_start_thread")
   ("attr" node-attributes) *region-fields* ("named_id" thread-named)
   ("thread_id" thread-target) ("thread_attr" thread-attributes))
  ("pdf_colorstack"
   ("attr" node-attributes) ("stack" color-stack-stack) ("cmd" color-stack-command)
   ("data" color-stack-data) ("command" color-stack-command :hidden))
  ("pdf_setmatrix" ("attr" node-attributes) ("data" set-matrix-data))
  ("pdf_link_state" ("attr" node-attributes) ("value" link-state-value)))

(defun node-attributes (node)
  (attributed-attr node))

(defun (setf node-attributes) (list node)
  (assign-attributes node list)
  list)

(defun type-fields (id subtype)
  (if (= id +whatsit+) (svref *whatsit-fields* subtype) (svref *type-fields* id)))

(defun node-fields (id &optional subtype)
  "The table node.fields returns, as an alist from index to field name."
  (unless (known-type-p id)
    (node-error "invalid node type id: ~a" id))
  (when (and (= id +whatsit+) (not (known-whatsit-p subtype)))
    (node-error "invalid whatsit type id: ~a" subtype))
  (let ((linked (type-has-subtype-p id)))
    (append (and linked '((-1 . "prev")))
            '((0 . "next") (1 . "id"))
            (and linked '((2 . "subtype")))
            (loop for field in (type-fields id subtype)
                  unless (field-hidden field)
                    collect (field-name field) into names
                  finally (return (number-from (if linked 3 2) names))))))

(defparameter *link-fields*
  (macrolet ((fields (&rest entries) `(list ,@(mapcar #'expand-field entries))))
    (fields ("next" node-next) ("prev" node-prev) ("id" node-id) ("subtype" node-subtype))))

(defun find-field (node name)
  "The FIELD called NAME of the type of NODE, or NIL. LIST is another name for HEAD."
  (let ((name (if (string= name "list") "head" name)))
    (flet ((find-in (fields) (find name fields :key #'field-name :test #'string=)))
      (or (find-in *link-fields*)
          (find-in (type-fields (node-id node) (node-subtype node)))))))

(defun required-field (node name)
  (or (find-field node name)
      (node-error "field ~a does not exist in a node of type ~a" name
                  (node-type-name (node-id node)))))

(defun node-field (node name)
  "The value of the field with LuaTeX's NAME. Glyph dimensions belong to the font: they are
fields without a reader, and an error here."
  (let ((reader (field-reader (required-field node name))))
    (unless reader (node-error "field ~a is stored in the font" name))
    (funcall reader node)))

(defun (setf node-field) (value node name)
  (let ((writer (field-writer (required-field node name))))
    (unless writer (node-error "field ~a is stored in the font" name))
    (funcall writer value node)))
