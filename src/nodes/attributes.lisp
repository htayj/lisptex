(in-package :lisptex.nodes)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-named-case (key clauses lookup)
    `(case ,key
       ,@(loop for (names . body) in clauses
               collect (if (member names '(t otherwise))
                           `(t ,@body)
                           `(,(loop for name in (if (listp names) names (list names))
                                    collect (or (funcall lookup name)
                                                (error "unknown name ~s" name)))
                             ,@body))))))

(defmacro type-case (id &body clauses)
  "CASE over node types given by name."
  (expand-named-case id clauses #'node-type-id))

(defmacro whatsit-case (subtype &body clauses)
  "CASE over whatsit subtypes given by name."
  (expand-named-case subtype clauses #'whatsit-code))

(declaim (type (simple-array fixnum (*)) *usage*))
(defvar *usage* (make-array 84 :element-type 'fixnum :initial-element 0)
  "Live nodes per type, followed by live whatsits per subtype.")

(declaim (inline count-node))
(defun count-node (id subtype change)
  (declare (type (unsigned-byte 8) id) (type quarterword subtype) (type (integer -1 1) change))
  (incf (aref *usage* (if (= id +whatsit+) (+ 50 subtype) id)) change))

(defun reset-node-usage ()
  (fill *usage* 0))

(defun node-usage ()
  "Live nodes as a list of (name . count), in the order of status.node_mem_usage, which has no
room for the last whatsit, pdf_link_state."
  (loop for count across *usage*
        for i from 0 below 83
        when (plusp count)
          collect (cons (if (< i 50) (node-type-name i) (or (whatsit-name (- i 50)) "(null)")) count)))

(defun node-usage-string ()
  (format nil "~:{~d ~a~:^, ~}"
          (loop for (name . count) in (node-usage) collect (list count name))))

(defvar *attribute-source* nil
  "NIL while no attribute register has ever been set. Otherwise a function returning the set
registers as a list of (number . value) in ascending order.")

(declaim (type (or null attribute-list (eql :disabled)) *attribute-cache*))
(defvar *attribute-cache* :disabled)

(defun invalidate-attribute-cache ()
  "To be called whenever an attribute register changes."
  (setf *attribute-cache* :disabled))

(defun make-attribute-node (number value)
  (count-node +attribute+ 0 1)
  (%make-attribute :id +attribute+ :number number :value value))

(defun make-attribute-head (references)
  (count-node +attribute-list+ 0 1)
  (%make-attribute-list :id +attribute-list+ :references references))

(defun update-attribute-cache ()
  (let ((pairs (funcall (the function *attribute-source*))))
    (setf *attribute-cache*
          (and pairs
               (let* ((head (make-attribute-head 0)) (tail head))
                 (loop for (number . value) in pairs
                       for node = (make-attribute-node number value)
                       do (setf (node-next tail) node
                                tail node))
                 head)))))

(defun build-attribute-list (node)
  "Give the fresh NODE the current attributes."
  (when *attribute-source*
    (when (or (null *attribute-cache*) (eq *attribute-cache* :disabled))
      (update-attribute-cache))
    (let ((cache *attribute-cache*))
      (when cache
        (incf (attribute-list-references cache))
        (setf (attributed-attr node) cache))))
  node)

(defun current-attributes ()
  "The shared list of current attributes, not counted as a reference."
  (when *attribute-source*
    (when (eq *attribute-cache* :disabled)
      (update-attribute-cache))
    *attribute-cache*))

(defun retain-attributes (list)
  (when list (incf (attribute-list-references list))))

(defun release-attributes (list)
  (when list
    (unless (attribute-list-p list)
      (node-error "trying to delete an attribute reference of a non attribute node"))
    (decf (attribute-list-references list))
    (cond ((zerop (attribute-list-references list))
           (when (eq list *attribute-cache*)
             (setf *attribute-cache* :disabled))
           (loop for node = list then (node-next node)
                 while node
                 do (setf (node-freed node) t)
                    (count-node (node-id node) 0 -1)))
          ((minusp (attribute-list-references list))
           (setf (attribute-list-references list) 0)))))

(defun assign-attributes (node new)
  "Make NEW, an attribute list or NIL, the attributes of NODE."
  (let ((old (attributed-attr node)))
    (unless (eq old new)
      (release-attributes old)
      (retain-attributes new)
      (setf (attributed-attr node) new))))

(defun copy-attributes (list)
  "A copy of the whole LIST that nothing refers to yet."
  (let* ((head (make-attribute-head 0)) (tail head))
    (loop for node = (node-next list) then (node-next node)
          while node
          do (let ((copy (make-attribute-node (attribute-number node) (attribute-value node))))
               (setf (node-next tail) copy
                     tail copy)))
    head))

(defun attribute-pairs (list)
  (and list
       (loop for node = (node-next list) then (node-next node)
             while node
             collect (cons (attribute-number node) (attribute-value node)))))

(defun position-before (list number)
  "How many entries precede the place of NUMBER, and the entry there or after it."
  (loop for node = (node-next list) then (node-next node)
        for position from 0
        while (and node (< (attribute-number node) number))
        finally (return (values position node))))

(defun store-in-list (list position number value)
  (let* ((before (loop with node = list
                       repeat position do (setf node (node-next node))
                       finally (return node)))
         (at (node-next before)))
    (if (and at (= (attribute-number at) number))
        (setf (attribute-value at) value)
        (let ((new (make-attribute-node number value)))
          (setf (node-next new) at
                (node-next before) new)))))

(defun holds-value-p (entry number value)
  (and entry (= (attribute-number entry) number) (= (attribute-value entry) value)))

(defun new-attribute-list (number value)
  (let ((head (make-attribute-head 1)))
    (setf (node-next head) (make-attribute-node number value))
    head))

(defun set-list-attribute (list number value)
  "Set an attribute in LIST itself, creating a list with one reference if LIST is NIL."
  (if (null list)
      (new-attribute-list number value)
      (multiple-value-bind (position entry) (position-before list number)
        (unless (holds-value-p entry number value)
          (store-in-list list position number value))
        list)))

(defun own-attributes (node)
  "Make sure NODE does not share its attribute list, and return the list."
  (let ((list (attributed-attr node)))
    (cond ((> (attribute-list-references list) 1)
           (let ((copy (copy-attributes list)))
             (release-attributes list)
             (setf (attribute-list-references copy) 1
                   (attributed-attr node) copy)))
          ((eq list *attribute-cache*)
           (let ((copy (copy-attributes list)))
             (setf (attribute-list-references copy) 1
                   (attributed-attr node) copy)))
          (t list))))

(defun set-attribute (node number value)
  (when (and (not (node-freed node)) (has-attributes-p node))
    (let ((list (attributed-attr node)))
      (if (null list)
          (setf (attributed-attr node) (new-attribute-list number value))
          (multiple-value-bind (position entry) (position-before list number)
            (unless (holds-value-p entry number value)
              (cond ((zerop (attribute-list-references list))
                     (node-warning "node ~d has an attribute list that is free already, case 1"
                                   (node-number-for-message node))
                     (setf (attribute-list-references list) 1))
                    (t (setf list (own-attributes node))))
              (store-in-list list position number value))))))
  (values))

(defun unset-attribute (node number &optional (value +unused-attribute+))
  "Unset attribute NUMBER if its value is VALUE, or whatever its value is by default. Return the
old value. As in LuaTeX the entry stays in the list, holding +UNUSED-ATTRIBUTE+."
  (cond ((node-freed node) +unused-attribute+)
        ((not (has-attributes-p node)) 0)
        (t
         (let ((list (attributed-attr node)))
           (cond ((null list) +unused-attribute+)
                 ((zerop (attribute-list-references list))
                  (node-warning "node ~d has an attribute list that is free already, case 2"
                                (node-number-for-message node))
                  +unused-attribute+)
                 (t
                  (multiple-value-bind (position entry) (position-before list number)
                    (if (and entry (= (attribute-number entry) number))
                        (let* ((old (attribute-value entry))
                               (list (own-attributes node)))
                          (when (or (= value +unused-attribute+) (= value old))
                            (store-in-list list position number +unused-attribute+))
                          old)
                        +unused-attribute+))))))))

(defun has-attribute (node number &optional (value +unused-attribute+))
  "The value of attribute NUMBER, or +UNUSED-ATTRIBUTE+ if it is unset or is not VALUE."
  (let ((list (and (has-attributes-p node) (attributed-attr node))))
    (or (and list
             (let ((entry (nth-value 1 (position-before list number))))
               (and entry
                    (= (attribute-number entry) number)
                    (or (= value +unused-attribute+) (= value (attribute-value entry)))
                    (attribute-value entry))))
        +unused-attribute+)))
