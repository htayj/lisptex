(in-package :lisptex.nodelib)

;;; The fields of getfield and setfield. A reader is called with (library state node api) and pushes
;;; one value or, as LuaTeX does in one case, nothing. A writer is called with
;;; (library state node index api). API is :NODE or :DIRECT.

(defparameter *direction-names* #("TLT" "TRT" "LTL" "RTT"))
(defparameter *direction-keys* (map 'list #'define-key *direction-names*))
(defparameter *text-direction-keys*
  (loop for name across *direction-names*
        for direction from 0
        collect (list (define-key (concatenate 'string "+" name)) direction 0)
        collect (list (define-key (concatenate 'string "-" name)) direction 1)))

(defparameter *math-styles*
  #("display" "crampeddisplay" "text" "crampedtext" "script" "crampedscript" "scriptscript"
    "crampedscriptscript"))
(defparameter *math-style-keys* (map 'list #'define-key *math-styles*))

(defun push-direction (state direction)
  (if (minusp direction) (push-nil state) (push-integer state direction)))

(defun push-direction-name (state direction)
  (if (minusp direction)
      (push-nil state)
      (lua:lua-push-string state (svref *direction-names* direction))))

(defun push-text-direction (state direction subtype)
  (if (minusp direction)
      (push-nil state)
      (lua:lua-push-string state (format nil "~:[+~;-~]~a" (plusp subtype)
                                         (svref *direction-names* direction)))))

(defun bad-direction (state index)
  (if (string-p state index)
      (raise "Bad direction specifier ~a" (c-text (lua:lua-to-bytes state index)))
      (raise "Direction specifiers have to be strings")))

(defun direction-name-argument (state index)
  "nodelib_getdir_par"
  (or (position (to-key state index) *direction-keys*)
      (bad-direction state index)))

(defun direction-argument (state index)
  "nodelib_getdirection"
  (unless (number-p state index) (raise "Direction specifiers have to be numbers"))
  (let ((direction (to-halfword state index)))
    (if (<= 0 direction 3) direction 0)))

(defun set-text-direction (state node index)
  "nodelib_setdir_text"
  (destructuring-bind (&optional direction subtype)
      (rest (assoc (to-key state index) *text-direction-keys*))
    (unless direction (bad-direction state index))
    (setf (dir-direction node) direction
          (node-subtype node) subtype)))

(defun math-style-argument (state index)
  "assign_math_style"
  (cond ((number-p state index) (to-halfword state index))
        ((position (to-key state index) *math-style-keys*))
        (t 2)))

(defun push-math-style (state style)
  (if (< style (length *math-styles*))
      (lua:lua-push-string state (svref *math-styles* style))
      (push-nil state)))

(defun wrong-structure (expected)
  (raise "node library: this field can only hold ~a" expected))

(defun set-attribute-list (node list)
  (unless (typep list '(or null attribute-list)) (wrong-structure "an attribute list"))
  (assign-attributes node list))

(defun set-link-action (node action)
  (unless (typep action '(or null action)) (wrong-structure "a pdf_action whatsit"))
  (setf (start-link-action node) action))

(defun refobj-number (node)
  "The objnum of a pdf_refobj. A pdf_link_state given that subtype shows its value there, the two
sharing a memory word in LuaTeX; lualinksplit.lua reads link states that way."
  (if (typep node 'link-state) (link-state-value node) (object-reference-object node)))

(defun (setf refobj-number) (value node)
  (if (typep node 'link-state)
      (setf (link-state-value node) value)
      (setf (object-reference-object node) value)))

(defun set-node-subtype (node subtype)
  "Whatsits are different structures: one can only become a whatsit with the same fields."
  (cond ((/= (node-id node) +whatsit+) (setf (node-subtype node) subtype))
        ((= subtype (node-subtype node)))
        ((and (typep node 'link-state) (= subtype 18)) (retype-node node +whatsit+ subtype))
        ((not (and (typep subtype '(or (integer 0 9) (integer 15 33)))
                   (let ((model (new-node +whatsit+ subtype)))
                     (prog1 (eq (type-of model) (type-of node)) (flush-node model)))))
         (raise "node library: a ~a whatsit cannot become one with subtype ~d"
                (or (whatsit-name (node-subtype node)) (node-subtype node)) subtype))
        (t (retype-node node +whatsit+ subtype))))

(defun user-value-kind (node)
  (let ((kind (user-whatsit-kind node)))
    (if (<= 0 kind 127) (code-char kind) #\d)))

(defun push-user-value (library state node api)
  (let ((value (user-whatsit-value node)))
    (case (user-value-kind node)
      ((#\a #\n)
       (if (eq api :direct)
           (push-integer state (data-integer library value))
           (push-node library state (data-node library value))))
      (#\l (if (or (eql value 0) (not (integerp value)))
               (push-nil state)
               (lua:lua-push-raw-ref state value)))
      (#\s (push-tex-string state (if (typep value '(or string integer)) value "")))
      (#\t (push-token-table library state value))
      (t (push-integer state (data-integer library value))))))

(defun set-user-value (library state node index)
  (setf (user-whatsit-value node)
        (case (user-value-kind node)
          ((#\a #\n) (or (link-argument library state index :node) 0))
          (#\l
           (let ((new (make-reference state index)) (old (user-whatsit-value node)))
             (when (and (integerp old) (/= old 0)) (lua:lua-raw-unref state old))
             new))
          (#\s (string-argument state index))
          (#\t (or (tokens-argument library state index) 0))
          (t (to-rounded state index)))))

(defun push-literal-data (state node)
  "get_pdf_literal_direct_value, which pushes nothing for a literal made of tokens."
  (when (and (= (literal-kind node) 1) (integerp (literal-data node)))
    (lua:lua-push-raw-ref state (literal-data node))))

(defun set-literal-tokens (library state node index)
  (setf (literal-data node) (tokens-argument library state index)
        (literal-kind node) 0))

(defun set-literal-data (library state node index)
  (if (library-ini-version-p library)
      (set-literal-tokens library state node index)
      (setf (literal-data node) (make-reference state index)
            (literal-kind node) 1)))

(defun push-late-lua-data (library state node)
  (let ((data (late-lua-data node)))
    (case (late-lua-kind node)
      (0 (push-token-string library state data))
      (1 (lua:lua-push-raw-ref state data))
      (2 (push-integer state data)))))

(defun release-late-lua-data (library node)
  (let ((data (late-lua-data node)))
    (when data
      (case (late-lua-kind node)
        (0 (release-datum library :tokens data))
        (1 (release-datum library :lua data))))))

(defun set-late-lua-tokens (library state node index)
  (release-late-lua-data library node)
  (setf (late-lua-data node) (tokens-argument library state index)
        (late-lua-kind node) 0))

(defun set-late-lua-data (library state node index)
  (cond ((library-ini-version-p library) (set-late-lua-tokens library state node index))
        (t (release-late-lua-data library node)
           (multiple-value-bind (data kind)
               (if (number-p state index)
                   (values (to-halfword state index) 2)
                   (values (make-reference state index) 1))
             (setf (late-lua-data node) data
                   (late-lua-kind node) kind)))))

(defun set-late-lua-name (library state node index)
  (let ((old (late-lua-name node)))
    (when old (release-datum library :tokens old)))
  (setf (late-lua-name node) (tokens-argument library state index)))

(defun push-number-or-tokens (library state tokens-p value)
  (if tokens-p
      (push-token-string library state value)
      (push-integer state (data-integer library value))))

(defun number-or-tokens-argument (library state tokens-p index)
  (if tokens-p (tokens-argument library state index) (to-halfword state index)))

(defstruct (node-field-entry (:conc-name entry-) (:constructor make-entry (key reader writer)))
  (key nil :type symbol)
  (reader nil :type (or null function))
  (writer nil :type (or null function)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *field-kinds*
    ;; Kind, form pushing the field PLACE, form setting it.
    '((:integer (push-integer state place) (setf place (to-halfword state index)))
      (:quarterword (push-integer state place) (setf place (to-quarterword state index)))
      (:rounded (push-integer state place) (setf place (to-rounded state index)))
      (:single (lua:lua-push-number state (single-to-double place))
       (setf place (to-single state index)))
      (:link (push-link library state place api)
       (setf place (link-argument library state index api)))
      ;; Reading the first node of a sublist cuts its link to the previous node.
      (:list (push-list library state place api)
       (setf place (link-argument library state index api)))
      (:disc (if (eq api :node)
                 (push-list library state place api)
                 (push-link library state place api))
       (setf place (link-argument library state index api)))
      (:direction (push-direction state place) (setf place (direction-argument state index)))
      (:direction-name (push-direction-name state place)
       (setf place (direction-name-argument state index)))
      (:tokens (push-token-string library state place)
       (setf place (tokens-argument library state index)))
      (:token-table (push-token-table library state place)
       (setf place (tokens-argument library state index)))
      (:written-tokens (push-expanded-tokens library state place)
       (setf place (tokens-argument library state index)))
      (:string (push-tex-string state place) (setf place (string-argument state index)))))

  (defun expand-kind (kind place)
    "The two forms for a field of KIND. (:READ KIND) and (:WRITE KIND) leave one of them out."
    (destructuring-bind (reader writer)
        (rest (or (assoc (if (consp kind) (second kind) kind) *field-kinds*)
                  (error "unknown field kind ~s" kind)))
      (let ((forms (list (subst place 'place reader) (subst place 'place writer))))
        (case (and (consp kind) (first kind))
          (:read (list (first forms) nil))
          (:write (list nil (second forms)))
          (t forms))))))

(defun single-to-double (single)
  (sb-int:with-float-traps-masked (:overflow :invalid :inexact)
    (coerce single 'double-float)))

(defun push-list (library state node api)
  (when node (setf (node-prev node) nil))
  (push-link library state node api))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-entry (entry)
    "ENTRY is (name kind accessor), or (name :forms read-form write-form). A form NIL means that the
  operation is not possible, and :IGNORE that it does nothing."
    (destructuring-bind (name kind . rest) entry
      (destructuring-bind (reader writer)
          (if (eq kind :forms) rest (expand-kind kind (if (consp (first rest)) (first rest) `(,(first rest) node))))
        (flet ((wrap (lambda-list form)
                 (and form
                      `(lambda ,lambda-list
                         (declare (ignorable ,@lambda-list))
                         ,(if (eq form :ignore) nil form)))))
          `(make-entry (define-key ,name)
                       ,(wrap '(library state node api) reader)
                       ,(wrap '(library state node index api) writer)))))))

(defmacro define-field-entries (table size code &body clauses)
  "Each clause is (type-names . entries); an entry that is a symbol names a list of entries."
  `(progn
     (declaim (type simple-vector ,table))
     (defparameter ,table
       (let ((table (make-array ,size :initial-element nil)))
         ,@(loop for (names . entries) in clauses
                 collect `(let ((entries (list ,@(loop for entry in entries
                                                       append (if (symbolp entry)
                                                                  (mapcar #'expand-entry
                                                                          (symbol-value entry))
                                                                  (list (expand-entry entry)))))))
                            (dolist (name ',names)
                              (setf (svref table (,code name)) entries))))
         table))))
