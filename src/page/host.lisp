(in-package :lisptex.page)

(defconstant +awful-bad+ #x3fffffff)
(defconstant +deplorable+ 100000)
(defconstant +inf-penalty+ 10000)
(defconstant +eject-penalty+ -10000)

(defconstant +empty+ 0)
(defconstant +inserts-only+ 1)
(defconstant +box-there+ 2)

(declaim (inline int32))
(defun int32 (n)
  "C's int arithmetic, which LuaTeX lets overflow in the page totals."
  (declare (type integer n))
  (- (logand (+ n #x80000000) #xffffffff) #x80000000))

(defmacro int+ (&rest terms) `(int32 (+ ,@terms)))
(defmacro int- (&rest terms) `(int32 (- ,@terms)))

(defclass page-host ()
  ()
  (:documentation "What the page builder needs from the engine: the equivalents table, the box
registers, the output routine and the error routine."))

(defgeneric parameter (host name)
  (:documentation "The integer or dimension parameter NAME: :VSIZE, :MAX-DEPTH, :SPLIT-MAX-DEPTH,
:TRACING-PAGES, :HOLDING-INSERTS, :SAVING-VDISCARDS, :MAX-DEAD-CYCLES, :OUTPUT-BOX,
:IGNORE-PRIMITIVE-ERROR, :VBADNESS or :VFUZZ."))

(defgeneric (setf parameter) (value host name)
  (:documentation "Store VALUE directly into parameter NAME without a save-stack entry."))

(defgeneric glue-parameter (host name)
  (:documentation "The glue parameter :TOP-SKIP or :SPLIT-TOP-SKIP as a glue or specification node,
or NIL for zero glue."))

(defgeneric insert-count (host class) (:documentation "\\count CLASS"))
(defgeneric insert-dimen (host class) (:documentation "\\dimen CLASS"))
(defgeneric insert-skip (host register)
  (:documentation "\\skip REGISTER as a glue or specification node, or NIL for zero glue. REGISTER
is the insertion class unless the build_page_insert hook chose another."))

(defgeneric box-register (host number)
  (:documentation "The box in \\box NUMBER or NIL. Setting it stores the box at the current
level without a save stack entry, as LuaTeX's direct assignments to box(n) do."))
(defgeneric (setf box-register) (box host number))

(defgeneric define-output-penalty (host value)
  (:documentation "Assign \\outputpenalty globally."))

(defgeneric output-routine-p (host)
  (:documentation "True if \\output is not empty."))

(defgeneric start-output (host)
  (:documentation "Enter the output routine: push the nest in internal vertical mode, begin the
token list of \\output inside an output group, and scan its left brace. The builder has already
set the output box and marked the output as active."))

(defgeneric ship-out (host box)
  (:documentation "The default output routine's ship_out of BOX, which now belongs to the
host. It has to reset the builder's DEAD-CYCLES as ship_out does."))

(define-condition page-error (error)
  ((id :initarg :id :reader page-error-id)
   (message :initarg :message :reader page-error-message)
   (help :initarg :help :reader page-error-help))
  (:report (lambda (c s) (write-string (page-error-message c) s))))

(defgeneric report-page-error (host id message help &key ignored)
  (:documentation "TeX's print_err of MESSAGE, the HELP lines and error(); the builder carries
on when this returns. IGNORED is true for an error \\ignoreprimitiveerror downgrades to a note.")
  (:method (host id message help &key ignored)
    (declare (ignore host))
    (unless ignored
      (cerror "Carry on as TeX does." 'page-error :id id :message message :help help))))

(defgeneric contribution-tail-changed (host tail)
  (:documentation "The builder emptied or refilled the contribution list, whose last node is now
TAIL (the head node if the list is empty). The nest's outermost tail has to follow.")
  (:method (host tail) (declare (ignore host tail)) nil))

(defgeneric retain-tokens (host tokens)
  (:documentation "add_token_ref for the token list of a mark.")
  (:method (host tokens) (declare (ignore host tokens)) nil))

(defgeneric release-tokens (host tokens)
  (:documentation "delete_token_ref for the token list of a mark.")
  (:method (host tokens) (declare (ignore host tokens)) nil))

(defclass simple-host (page-host)
  ((parameters :initarg :parameters :initform '() :accessor host-parameters
               :documentation "A property list; missing parameters have INITEX values.")
   (glue-parameters :initarg :glue-parameters :initform '() :accessor host-glue-parameters)
   (boxes :initform (make-hash-table) :reader host-boxes)
   (counts :initform (make-hash-table) :reader host-counts)
   (dimens :initform (make-hash-table) :reader host-dimens)
   (skips :initform (make-hash-table) :reader host-skips)
   (output-penalty :initform 0 :accessor host-output-penalty)
   (output-routine :initarg :output-routine :initform nil :accessor host-output-routine
                   :documentation "A function of no arguments called when the output starts.")
   (shipper :initarg :shipper :initform nil :accessor host-shipper
            :documentation "A function of the box shipped out by default.")
   (errors :initform '() :accessor host-errors
           :documentation "The identifiers of the errors reported, latest first."))
  (:documentation "A host holding everything in tables, for tests and for use without an engine."))

(defparameter *initex-parameters*
  '(:vsize 0 :max-depth 0 :split-max-depth 0 :tracing-pages 0 :holding-inserts 0
    :saving-vdiscards 0 :max-dead-cycles 25 :output-box 255 :ignore-primitive-error 0))

(defmethod parameter ((host simple-host) name)
  (getf (host-parameters host) name (getf *initex-parameters* name 0)))

(defmethod (setf parameter) (value (host simple-host) name)
  (setf (getf (host-parameters host) name) value))

(defmethod glue-parameter ((host simple-host) name)
  (getf (host-glue-parameters host) name))

(defmethod (setf glue-parameter) (value (host simple-host) name)
  (setf (getf (host-glue-parameters host) name) value))

(defmethod insert-count ((host simple-host) class) (gethash class (host-counts host) 0))
(defmethod insert-dimen ((host simple-host) class) (gethash class (host-dimens host) 0))
(defmethod insert-skip ((host simple-host) register) (gethash register (host-skips host)))
(defmethod (setf insert-count) (value (host simple-host) class)
  (setf (gethash class (host-counts host)) value))
(defmethod (setf insert-dimen) (value (host simple-host) class)
  (setf (gethash class (host-dimens host)) value))
(defmethod (setf insert-skip) (value (host simple-host) register)
  (setf (gethash register (host-skips host)) value))

(defmethod box-register ((host simple-host) number) (gethash number (host-boxes host)))
(defmethod (setf box-register) (box (host simple-host) number)
  (setf (gethash number (host-boxes host)) box))

(defmethod define-output-penalty ((host simple-host) value)
  (setf (host-output-penalty host) value))

(defmethod output-routine-p ((host simple-host))
  (and (host-output-routine host) t))

(defmethod start-output ((host simple-host))
  (funcall (host-output-routine host)))

(defmethod ship-out ((host simple-host) box)
  (if (host-shipper host)
      (funcall (host-shipper host) box)
      (flush-node-list box)))

(defmethod report-page-error ((host simple-host) id message help &key ignored)
  (declare (ignore message help ignored))
  (push id (host-errors host)))
