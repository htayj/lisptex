(in-package :lisptex.nodelib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *subtype* '(("subtype" :quarterword node-subtype)))
  (defparameter *fixed-subtype*
    '(("subtype" :forms (push-integer state (node-subtype node)) :ignore)))
  (defparameter *spacing*
    '(("width" :rounded spacing-width) ("stretch" :rounded spacing-stretch)
      ("shrink" :rounded spacing-shrink)
      ("stretch_order" :quarterword spacing-stretch-order)
      ("shrink_order" :quarterword spacing-shrink-order)))
  (defparameter *scripts*
    '(("nucleus" :link noad-nucleus) ("sub" :link noad-sub) ("sup" :link noad-sup)))
  (defparameter *box-size*
    '(("width" :rounded box-width) ("height" :rounded box-height) ("depth" :rounded box-depth)
      ("list" :list box-list) ("head" :list box-list)
      ("direction" :direction box-direction) ("dir" :direction-name box-direction)
      ("glue_order" :quarterword box-glue-order) ("glue_sign" :quarterword box-glue-sign)))
  (defparameter *region*
    '(("width" :rounded region-width) ("depth" :rounded region-depth)
      ("height" :rounded region-height))))

(defun push-char-dimension (library state glyph which)
  (push-integer state (nth which (multiple-value-list
                                  (call-hook library :char-dimensions
                                             (glyph-font glyph) (glyph-char glyph))))))

(defun push-family-font (library state family)
  (push-integer state (call-hook library :family-font family 0)))

(define-field-entries *type-entries* 50 node-type-id
  (("hlist" "vlist") *subtype* *box-size*
   ("shift" :rounded box-shift) ("glue_set" :single box-glue-set))
  (("unset") *fixed-subtype* *box-size*
   ("shrink" :rounded box-shrink) ("stretch" :rounded box-stretch)
   ("count" :quarterword node-subtype))
  (("rule") *subtype*
   ("width" :rounded rule-width) ("height" :rounded rule-height) ("depth" :rounded rule-depth)
   ("left" :rounded rule-left) ("right" :rounded rule-right)
   ("direction" :direction rule-direction) ("dir" :direction-name rule-direction)
   ("index" :integer rule-index) ("transform" :rounded rule-transform))
  ;; In LuaTeX the glue fields share memory with the cost and the dimensions.
  (("ins") *subtype*
   ("cost" :integer ins-cost) ("depth" :rounded ins-depth) ("height" :rounded ins-height)
   ("list" :list ins-list) ("head" :list ins-list)
   ("width" :rounded ins-cost) ("stretch" :rounded ins-depth)
   ("shrink" :rounded (ins-shrink library node))
   ("stretch_order" :quarterword (ins-stretch-order library node))
   ("shrink_order" :quarterword ins-height))
  (("mark") *subtype* ("class" :integer mark-class) ("mark" :token-table mark-tokens))
  (("adjust") *subtype* ("list" :list adjust-list) ("head" :list adjust-list))
  (("boundary") *subtype* ("value" :integer boundary-value))
  (("disc") *subtype*
   ("pre" :disc disc-pre) ("post" :disc disc-post) ("replace" :disc disc-replace)
   ("penalty" :quarterword disc-penalty))
  (("local_par")
   ("pen_inter" :integer local-par-inter-penalty)
   ("pen_broken" :integer local-par-broken-penalty)
   ("direction" :direction local-par-direction) ("dir" :direction-name local-par-direction)
   ("box_left" :forms (push-link library state (local-par-left-box node) api)
               (setf (local-par-left-box node) (link-argument library state index :node)))
   ("box_left_width" :rounded local-par-left-width)
   ("box_right" :forms (push-link library state (local-par-right-box node) api)
                (setf (local-par-right-box node) (link-argument library state index :node)))
   ("box_right_width" :rounded local-par-right-width))
  (("dir")
   ("subtype" (:read :quarterword) node-subtype)
   ("direction" :direction dir-direction)
   ("dir" :forms (push-text-direction state (dir-direction node) (node-subtype node))
          (set-text-direction state node index))
   ("level" :integer dir-level))
  (("math") *subtype* *spacing* ("surround" :rounded math-surround))
  (("glue") *subtype* *spacing* ("leader" :link glue-leader))
  (("glue_spec") *spacing*)
  (("kern") *subtype*
   ("kern" :rounded kern-width) ("expansion_factor" :rounded kern-expansion))
  (("penalty") *fixed-subtype* ("penalty" :integer penalty-amount))
  (("style") *fixed-subtype*
   ;; setfield of node.direct takes the style from its second argument, the name of the field.
   ("style" :forms (push-math-style state (node-subtype node))
            (setf (node-subtype node)
                  (wrap-quarterword (math-style-argument state (if (eq api :direct) 2 index))))))
  (("choice") *subtype*
   ("display" :link choice-display) ("text" :link choice-text) ("script" :link choice-script)
   ("scriptscript" :link choice-script-script))
  (("noad") *subtype* *scripts* ("options" :quarterword noad-options))
  (("radical") *subtype* *scripts*
   ("left" :link radical-left) ("degree" :link radical-degree) ("width" :rounded noad-width)
   ("options" :integer noad-options))
  (("fraction") *subtype*
   ("width" :rounded fraction-thickness) ("num" :link fraction-numerator)
   ("denom" :link fraction-denominator) ("left" :link fraction-left)
   ("right" :link fraction-right) ("middle" :link fraction-middle) ("fam" :integer noad-fam)
   ("options" :integer noad-options))
  (("accent") *subtype* *scripts*
   ("top_accent" :link accent-top) ("accent" :link accent-top) ("bot_accent" :link accent-bottom)
   ("overlay_accent" :link accent-overlay) ("fraction" :rounded accent-fraction))
  (("fence") *subtype*
   ("delim" :link fence-delim) ("italic" :rounded noad-italic) ("height" :rounded noad-height)
   ("depth" :rounded noad-depth) ("options" :integer noad-options) ("class" :integer fence-class))
  (("math_char" "math_text_char") *subtype*
   ("fam" :integer kernel-fam) ("char" :integer kernel-char)
   ("font" :forms (push-family-font library state (kernel-fam node)) nil))
  (("sub_box" "sub_mlist") *subtype* ("list" :list kernel-list) ("head" :list kernel-list))
  (("delim") *subtype*
   ("small_fam" :integer delim-small-fam) ("small_char" :integer delim-small-char)
   ("large_fam" :integer delim-large-fam) ("large_char" :integer delim-large-char))
  (("margin_kern") *subtype*
   ("width" :rounded margin-kern-width) ("glyph" :link margin-kern-glyph)
   ;; The two libraries disagree about this name.
   ("kern" :forms (if (eq api :direct)
                      (push-integer state (margin-kern-width node))
                      (push-nil state))
           (if (eq api :direct)
               (cannot-set state node 2)
               (setf (margin-kern-width node) (to-rounded state index)))))
  (("glyph") *subtype*
   ("font" :integer glyph-font) ("char" :integer glyph-char)
   ("xoffset" :rounded glyph-x-offset) ("yoffset" :rounded glyph-y-offset)
   ("data" :integer glyph-data)
   ("width" :forms (push-char-dimension library state node 0) :ignore)
   ("height" :forms (push-char-dimension library state node 1) :ignore)
   ("depth" :forms (push-char-dimension library state node 2) :ignore)
   ("expansion_factor" :rounded glyph-expansion) ("components" :link glyph-components)
   ("lang" :integer glyph-language) ("left" :integer glyph-left-min)
   ("right" :integer glyph-right-min) ("uchyph" :integer glyph-uc-hyph))
  (("page_insert") *subtype*
   ("last_ins_ptr" :link page-insert-last-insert) ("best_ins_ptr" :link page-insert-best-insert))
  (("split_insert") *subtype*
   ("last_ins_ptr" :link page-insert-last-insert) ("best_ins_ptr" :link page-insert-best-insert)
   ("broken_ptr" :link split-insert-broken-pointer)
   ("broken_ins" :link split-insert-broken-insert))
  (("attribute") *fixed-subtype*
   ("number" :integer attribute-number) ("value" :integer attribute-value))
  (("attribute_list") *fixed-subtype*))

(define-field-entries *whatsit-entries* 34 whatsit-code
  (("open")
   ("stream" :integer open-whatsit-stream) ("name" :string open-whatsit-name)
   ("area" :string open-whatsit-area) ("ext" :string open-whatsit-extension))
  (("write")
   ;; setfield of node.direct stores a new stream as the tokens to write.
   ("stream" :forms (push-integer state (write-whatsit-stream node))
             (if (eq api :direct)
                 (setf (write-whatsit-tokens node) (tokens-argument library state index))
                 (setf (write-whatsit-stream node) (to-halfword state index))))
   ("data" :written-tokens write-whatsit-tokens))
  (("close") ("stream" :integer write-whatsit-stream))
  (("special" "late_special") ("data" :tokens write-whatsit-tokens))
  (("late_lua")
   ("data" :forms (push-late-lua-data library state node)
           (set-late-lua-data library state node index))
   ("string" :forms (push-late-lua-data library state node)
             (set-late-lua-data library state node index))
   ("token" :forms (push-late-lua-data library state node)
            (set-late-lua-tokens library state node index))
   ("name" :forms (push-token-string library state (late-lua-name node))
           (set-late-lua-name library state node index)))
  (("user_defined")
   ("user_id" :integer user-whatsit-number) ("type" :integer user-whatsit-kind)
   ("value" :forms (push-user-value library state node api)
            (set-user-value library state node index)))
  (("pdf_literal" "pdf_late_literal")
   ("mode" :quarterword literal-mode)
   ("data" :forms (push-literal-data state node) (set-literal-data library state node index))
   ("string" :forms (push-literal-data state node) (set-literal-data library state node index))
   ("token" :forms (push-literal-data state node) (set-literal-tokens library state node index)))
  (("pdf_refobj") ("objnum" :integer object-reference-object))
  (("pdf_annot") *region*
   ("objnum" :integer annotation-object) ("data" :tokens annotation-data))
  (("pdf_start_link") *region*
   ("objnum" :integer start-link-object) ("link_attr" :tokens start-link-attributes)
   ;; setfield of node.direct looks for the action at the wrong place of the stack.
   ("action" :forms (push-node library state (start-link-action node))
             (set-link-action node (and (eq api :node)
                                        (link-argument library state index :node)))))
  (("pdf_dest") *region*
   ("named_id" :quarterword destination-named)
   ("dest_id" :forms (push-number-or-tokens library state (= (destination-named node) 1)
                                            (destination-target node))
              (setf (destination-target node)
                    (number-or-tokens-argument library state (= (destination-named node) 1) index)))
   ("dest_type" :quarterword destination-kind) ("xyz_zoom" :integer destination-zoom)
   ("objnum" :integer destination-object))
  (("pdf_action")
   ("action_type" :quarterword action-kind) ("named_id" :quarterword action-named)
   ("action_id" :forms (push-number-or-tokens library state (logbitp 0 (action-named node))
                                              (action-target node))
                (setf (action-target node)
                      (number-or-tokens-argument library state (logbitp 0 (action-named node))
                                                 index)))
   ("file" :tokens action-file) ("new_window" :integer action-new-window)
   ("data" :tokens action-tokens)
   ("struct_id" :forms (if (member (action-structure node) '(nil 0))
                           (push-nil state)
                           (push-number-or-tokens library state (logbitp 1 (action-named node))
                                                  (action-structure node)))
                (setf (action-structure node)
                      (if (lua:lua-nil-p state index)
                          0
                          (number-or-tokens-argument library state
                                                     (logbitp 1 (action-named node)) index)))))
  (("pdf_thread" "pdf_start_thread") *region*
   ("named_id" :quarterword thread-named)
   ("thread_id" :forms (push-number-or-tokens library state (= (thread-named node) 1)
                                              (thread-target node))
                (setf (thread-target node)
                      (number-or-tokens-argument library state (= (thread-named node) 1) index)))
   ("thread_attr" :tokens thread-attributes))
  (("pdf_colorstack")
   ("stack" :integer color-stack-stack) ("command" :integer color-stack-command)
   ("data" :tokens color-stack-data))
  (("pdf_setmatrix") ("data" :tokens set-matrix-data))
  (("pdf_link_state")
   ("value" :forms (push-nil state) (setf (link-state-value node) (to-halfword state index)))))

(defun find-entry (node key)
  (declare (type node node))
  (let ((id (node-id node)))
    (find key (the list (if (= id +whatsit+)
                            (svref *whatsit-entries* (node-subtype node))
                            (svref *type-entries* id)))
          :key #'entry-key :test #'eq)))

(defun cannot-set (state node name-index)
  "nodelib_cantset"
  (raise "You cannot set field ~a in a node of type ~a"
         (let ((octets (octets-argument state name-index))) (if octets (c-text octets) "(null)"))
         (node-type-name (node-id node))))

(defparameter *silent-whatsits*
  (append '(5 6 15) (mapcar #'whatsit-code '("pdf_thread_data" "pdf_link_data")))
  "Assignments to unknown fields of these do nothing.")

(defun assignment-impossible (library state node api)
  (let ((id (node-id node)))
    (cond ((= id +style+))
          ((and (= id +whatsit+)
                (or (member (node-subtype node) *silent-whatsits*)
                    (and (eq api :direct) (= (node-subtype node) +pdf-link-state+)))))
          ((or (= id +whatsit+) (svref *type-entries* id)) (cannot-set state node 2))
          (t (raise "You can't assign to this ~a node (~d)~%" (node-type-name id)
                    (node-number library node))))))

(defun attribute-or-nil (node number)
  (let ((value (has-attribute node number)))
    (and (> value +unused-attribute+) value)))

(defun push-integer-or-nil (state integer)
  (if integer (push-integer state integer) (push-nil state)))

(defun push-field (library state node api)
  "getfield, with the name at index 2."
  (cond ((number-p state 2)
         (push-integer-or-nil state (attribute-or-nil node (to-halfword state 2))))
        (t
         (let ((key (to-key state 2)) (id (node-id node)))
           (case key
             (:id (push-integer state id))
             (:next (push-link library state (node-next node) api))
             (:prev
              ;; The value of an attribute node lies where other nodes have their previous node.
              (cond ((/= id +attribute+) (push-link library state (node-prev node) api))
                    ((zerop (attribute-value node)) (push-nil state))
                    ((eq api :direct) (push-integer state (attribute-value node)))
                    (t (push-userdata library state (attribute-value node)))))
             (:attr
              (cond ((not (has-attributes-p node)) (push-nil state))
                    ((eq api :direct)
                     (push-integer state (node-number library (node-attr node))))
                    (t (push-node library state (node-attr node)))))
             (t
              (if (and (eq key :subtype) (or (eq api :direct) (= id +whatsit+)))
                  (push-integer state (if (= id +glue-spec+) 0 (node-subtype node)))
                  (let ((entry (find-entry node key)))
                    (if (and entry (entry-reader entry))
                        (funcall (the function (entry-reader entry)) library state node api)
                        (push-nil state))))))))))

(defun set-link (library state node api key)
  (let ((new (link-argument library state 3 api)))
    (when (and new (= (node-id new) +glue-spec+))
      (raise "You can't assign a glue_spec node to a ~(~a~) field~%" key))
    (cond ((eq key :next) (setf (node-next node) new))
          ((= (node-id node) +attribute+)
           (setf (attribute-value node) (node-number library new)))
          (t (setf (node-prev node) new)))))

(defun assign-attribute (node number value)
  (if (= value +unused-attribute+)
      (unset-attribute node number value)
      (set-attribute node number value)))

(defun assign-field (library state node api)
  "setfield, with the name at index 2 and the value at index 3."
  (cond ((number-p state 2)
         (unless (= (top state) 3) (raise "incorrect number of arguments"))
         (assign-attribute node (to-halfword state 2) (to-halfword state 3)))
        (t
         (let ((key (to-key state 2)))
           (case key
             ((:next :prev) (set-link library state node api key))
             (:attr
              (when (has-attributes-p node)
                (set-attribute-list node (link-argument library state 3 api))))
             (t
              (if (and (eq key :subtype) (= (node-id node) +whatsit+))
                  (set-node-subtype node (to-quarterword state 3))
                  (let ((entry (find-entry node key)))
                    (if (and entry (entry-writer entry)
                             (not (and (eq api :direct) (eq key :value)
                                       (= (node-id node) +whatsit+)
                                       (= (node-subtype node) +pdf-link-state+))))
                        (funcall (the function (entry-writer entry)) library state node 3 api)
                        (assignment-impossible library state node api))))))))))

(defun field-name-p (node key)
  "get_node_field_id: whether node.fields lists KEY for the type of NODE."
  (let ((id (node-id node)))
    (case key
      ((nil) nil)
      ((:next :id) t)
      ((:subtype :prev) (has-subtype-p node))
      (:attr (has-attributes-p node))
      (t (let ((key (if (eq key :list) :head key)))
           (find key (node-fields id (node-subtype node))
                 :key (lambda (entry) (define-key (cdr entry)))))))))

(defun index-node (library state)
  "The node of the metamethods, which LuaTeX does not check."
  (let ((number (userdata-number state 1)))
    (if number
        (or-null-node library (numbered-node library number))
        (raise "node expected"))))

(defun metamethod-index (library state)
  (push-field library state (index-node library state) :node)
  1)

(defun metamethod-newindex (library state)
  (assign-field library state (index-node library state) :node)
  0)

(defnode "getfield"
  (let ((node (userdata-node library state 1)))
    (cond (node
           (lua:lua-set-top state 2)
           (push-field library state node :node)
           1)
          (t (push-nils 1)))))

(defdirect "getfield"
  (push-field library state (required-node library state 1 :direct) :direct)
  1)

(defnode "setfield"
  (let ((node (userdata-node library state 1)))
    (when node
      (lua:lua-set-top state 3)
      (assign-field library state node :node))
    0))

(defdirect "setfield"
  (assign-field library state (required-node library state 1 :direct) :direct)
  0)

(defnode "has_field"
  (push-boolean state (and (not (lua:lua-nil-p state 1))
                           (field-name-p (check-node library state 1) (to-key state 2))))
  1)

(defdirect "has_field"
  (let ((node (direct-node library state 1)))
    (push-boolean state (and node (field-name-p node (to-key state 2))))
    1))

(defun node-text (library node tag)
  (flet ((link (node) (if node (format nil "~6d" (node-number library node)) "   nil")))
    (format nil "<~a ~a < ~6d > ~a : ~a ~d>" tag
            (link (and (/= (node-id node) +attribute+) (node-prev node)))
            (node-number library node) (link (node-next node))
            (node-type-name (node-id node)) (node-subtype node))))

(defnode "tostring"
  (lua:lua-push-string state (node-text library (check-node library state 1) "node"))
  1)

(defdirect "tostring"
  (let ((node (direct-node library state 1)))
    (if node (lua:lua-push-string state (node-text library node "direct")) (push-nil state))
    1))

;;; Types and names

(defun type-name-argument (state index names)
  "The code of the type or whatsit called by the string at INDEX, or NIL."
  (let ((octets (octets-argument state index)))
    (and octets (car (rassoc (c-text octets) names :test #'string=)))))

(defun valid-id-argument (state index names known-p what)
  (cond ((string-p state index)
         (or (type-name-argument state index names)
             (raise "invalid ~a type id: ~a" what (c-text (octets-argument state index)))))
        ((number-p state index)
         (let ((id (to-halfword state index)))
           (if (funcall known-p id) id (raise "invalid ~a type id: ~d" what id))))
        (t (raise "invalid ~a type id" what))))

(defun known-type-p (id) (<= 0 id 49))
(defun known-whatsit-p (subtype) (or (<= 0 subtype 9) (<= 15 subtype 33)))

(defun push-names (state alist)
  "A table from integer to name, or nil for an empty ALIST."
  (cond ((null alist) (push-nil state))
        (t (lua:lua-new-table state)
           (loop for (index . name) in alist
                 do (lua:lua-push-string state name)
                    (lua:lua-raw-set-i state -2 index))))
  1)

(defnode "id"
  (push-integer-or-nil state (and (string-p state 1) (type-name-argument state 1 (node-types))))
  1)

(defnode "subtype"
  (push-integer-or-nil state
                       (and (string-p state 1) (type-name-argument state 1 (node-whatsits))))
  1)

(defnode "type"
  (cond ((number-p state 1)
         (let ((id (to-halfword state 1)))
           (if (known-type-p id)
               (lua:lua-push-string state (node-type-name id))
               (push-nil state))))
        ((userdata-node library state 1) (lua:lua-push-string state "node"))
        (t (push-nil state)))
  1)

(defnode "types" (push-names state (node-types)))
(defnode "whatsits" (push-names state (node-whatsits)))

(defnode "fields"
  (let ((id (valid-id-argument state 1 (node-types) #'known-type-p "node")))
    (push-names state
                (if (= id +whatsit+)
                    (node-fields id (valid-id-argument state 2 (node-whatsits) #'known-whatsit-p
                                                       "whatsit"))
                    (node-fields id)))))

(defnode "values"
  (push-names state (and (string-p state 1) (node-values (c-text (octets-argument state 1))))))

(defnode "subtypes"
  (push-names state (cond ((string-p state 1) (node-subtypes (c-text (octets-argument state 1))))
                          ((number-p state 1) (node-subtypes (to-halfword state 1))))))

(defun subtype-position (state index id)
  "The position of a subtype name in its table, which LuaTeX uses in place of the subtype itself."
  (let ((names (and (not (member id (list +glue-spec+ +style+ +choice+))) (node-subtypes id)))
        (name (c-text (octets-argument state index))))
    (or (position name names :key #'cdr :test #'string=) -1)))

(defun fresh-node (id subtype)
  "NEW-NODE, but as in LuaTeX only hlist and vlist nodes start without a direction."
  (let ((node (new-node id subtype)))
    (when (= id +unset+) (setf (box-direction node) 0))
    node))

(defun new-node-argument (state)
  (let ((id (cond ((number-p state 1)
                   (let ((id (to-halfword state 1))) (and (known-type-p id) id)))
                  ((string-p state 1) (type-name-argument state 1 (node-types))))))
    (unless id (raise "invalid node id for creating new node"))
    (fresh-node id
              (cond ((= id +whatsit+)
                     (or (cond ((number-p state 2)
                                (let ((subtype (to-halfword state 2)))
                                  (and (known-whatsit-p subtype) subtype)))
                               ((string-p state 2) (type-name-argument state 2 (node-whatsits))))
                         (raise "creating a whatsit requires the subtype number as a second ~
                                 argument")))
                    ((number-p state 2) (to-halfword state 2))
                    ((string-p state 2) (subtype-position state 2 id))
                    (t 0)))))

(defboth "new" (api)
  (push-link library state (new-node-argument state) api)
  1)
