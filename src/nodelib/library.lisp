(in-package :lisptex.nodelib)

(deftype halfword () '(signed-byte 32))

(define-condition not-wired (error)
  ((name :initarg :name :reader not-wired-name))
  (:report (lambda (condition stream)
             (format stream "node library: hook ~(~a~) is not wired" (not-wired-name condition)))))

(defparameter *hooks*
  '((:hpack "(list width mode direction) -> box, badness. Modes 0 exactly, 1 additional, 2
cal_expand_ratio, 3 subst_ex_font; direction -1 when not given.")
    (:vpack "(list height mode direction) -> box, badness. The depth limit is \\maxdimen.")
    (:natural-sizes "(first end glue-set glue-sign glue-order direction) -> width, height, depth of
the list from FIRST up to but not including END, which may be NIL.")
    (:ligaturing "(head tail) -> tail. LuaTeX's handle_ligaturing: HEAD is a nesting node before the
list, TAIL its last node or NIL.")
    (:kerning "(head tail) -> tail. LuaTeX's handle_kerning, called like :LIGATURING.")
    (:hyphenating "(first last). LuaTeX's hnj_hyphenation.")
    (:mlist-to-hlist "(mlist penalties-p style) -> first node of the horizontal list.")
    (:family-font "(family size) -> font number. LuaTeX's fam_fnt.")
    (:protrusion-skippable "(node) -> boolean. LuaTeX's cp_skipable.")
    (:interline-glue "(prevdepth height) -> new glue. \\lineskip or adjusted \\baselineskip for a
box of HEIGHT.")
    (:make-extensible "(font char size overlap horizontal-p attributes) -> box.")
    (:char-dimensions "(font char) -> width, height, depth.")
    (:get-box "(register) -> box or NIL.")
    (:set-box "(register box global-p) -> true if it failed.")
    (:named-box "(name) -> register number a \\chardef or \\mathchardef of that name (octets) holds,
or -1.")
    (:expand-tokens "(tokens) -> expanded tokens, for the text of a \\write that holds control
sequences.")
    (:userdata-token "(state index) -> packed token of the token userdata at INDEX.")
    (:append-node "(node). LuaTeX's tail_append. By default nodes go to a list of the library.")
    (:pop-tail "() -> last node of the current list, removed from it, or NIL.")
    (:fatal-error "(tag message). LuaTeX's normal_error, which ends the run. By default a Lua error,
which Lua code can catch.")
    (:warning "(tag message). LuaTeX's normal_warning. By default a Lisp warning."))
  "What the library needs from the engine: names and descriptions.")

(defun hook-names () (mapcar #'first *hooks*))

(defun hook-documentation (name)
  (second (or (assoc name *hooks*) (error "~s is not a hook of the node library" name))))

(defstruct (node-library (:conc-name library-) (:constructor %make-node-library))
  "The node library of one Lua state."
  (state nil :type (or null lua:lua-state))
  (hooks (make-hash-table :test 'eq) :type hash-table)
  ;; Implements the engine protocol of lisptex.tokens; used to print token lists.
  (environment (make-instance 'tokens:standalone-env))
  (ini-version-p t :type boolean)
  (fix-node-lists 1 :type integer)
  (properties-enabled-p nil :type boolean)
  (properties-use-metatable-p nil :type boolean)
  (numbers nil)
  (null-node (new-node +glue-spec+) :type node)
  (extras (make-hash-table :test 'eq :weakness :key) :type hash-table)
  (token-references (make-hash-table :test 'eq :weakness :key) :type hash-table)
  ;; Registry references.
  (metatable-ref 0 :type fixnum)
  (properties-ref 0 :type fixnum)
  (indirect-properties-ref 0 :type fixnum)
  (iterator-refs (make-hash-table :test 'equal) :type hash-table))

(defmethod print-object ((library node-library) stream)
  (print-unreadable-object (library stream :type t :identity t)))

(defun library-hook (library name)
  (hook-documentation name)
  (values (gethash name (library-hooks library))))

(defun (setf library-hook) (function library name)
  (hook-documentation name)
  (check-type function (or null function symbol))
  (setf (gethash name (library-hooks library)) function))

(defun call-hook (library name &rest arguments)
  (declare (dynamic-extent arguments))
  (let ((function (gethash name (library-hooks library))))
    (unless function (error 'not-wired :name name))
    (apply function arguments)))
