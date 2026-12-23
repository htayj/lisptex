(in-package #:lisptex.commands)

(defun command-name (code)
  "The name token.commands() and token.create(name).cmdname give command CODE."
  (declare (type (integer 0) code))
  (and (< code (length *command-names*)) (svref *command-names* code)))

(defun command-code (name)
  (declare (type string name))
  (position name *command-names* :test #'string=))

(defconstant +prim-size+ 2100)
(defconstant +prim-prime+ 1777)

(defun primitive-hash (name)
  (declare (type string name))
  (let ((hash 0))
    (declare (type (unsigned-byte 16) hash))
    (loop for byte across (sb-ext:string-to-octets name :external-format :utf-8)
          do (setf hash (mod (+ hash hash byte) +prim-prime+)))
    hash))

(defun primitive-slots ()
  "The names as LuaTeX's primitive hash table holds them. Its slot order is the order
of tex.primitives() and tex.extraprimitives()."
  (let ((text (make-array (1+ +prim-size+) :initial-element nil))
        (next (make-array (1+ +prim-size+) :element-type 'fixnum :initial-element 0))
        (used +prim-size+))
    (loop for (name) in *primitive-rows*
          do (let ((slot (1+ (primitive-hash name))))
               (loop
                 (cond ((equal (svref text slot) name) (return))
                       ((plusp (aref next slot)) (setf slot (aref next slot)))
                       (t
                        (when (svref text slot)
                          (loop do (decf used) while (svref text used))
                          (setf (aref next slot) used
                                slot used))
                        (setf (svref text slot) name)
                        (return))))))
    text))

(defun names-where (predicate)
  (let ((origins (make-hash-table :test 'equal)))
    (loop for (name nil nil nil origin) in *primitive-rows*
          do (setf (gethash name origins) origin))
    (loop for name across (subseq (primitive-slots) 0 +prim-size+)
          when (and name (funcall predicate (gethash name origins)))
            collect name)))

(defun primitive-names ()
  "tex.primitives()."
  (names-where (constantly t)))

(defun extra-primitives (&rest sets)
  "tex.extraprimitives: the primitives of SETS, each :TEX, :CORE, :ETEX or :LUATEX.
Without SETS, the e-TeX and LuaTeX ones."
  (let ((sets (or sets '(:etex :luatex))))
    (names-where (lambda (origin) (member origin sets)))))

(defun initially-defined-p (origin)
  "True when INITEX defines primitives of ORIGIN before any tex.enableprimitives."
  (and (member origin '(:tex :core)) t))

(defun install-primitives (eqtb)
  "Enter every primitive into EQTB in LuaTeX's order, which fixes control sequence ids."
  (declare (type eqtb eqtb))
  (loop for (name command chr offset origin) in *primitive-rows*
        do (install-primitive eqtb name command chr offset origin)))

(defun make-primitive-eqtb (&rest arguments &key host zero-glue hash-extra save-size)
  "MAKE-EQTB with this module's primitives. Use this rather than INSTALL-PRIMITIVES on
an empty table: the frozen control sequences are only set up while the table is made."
  (declare (ignore host zero-glue hash-extra save-size))
  (apply #'make-eqtb :primitives *primitive-rows* arguments))

(defun enable-primitives (eqtb names &optional (prefix ""))
  "tex.enableprimitives."
  (declare (type eqtb eqtb) (type list names) (type string prefix))
  (dolist (name names)
    (enable-primitive eqtb name prefix)))

(defconstant +marks-code+ 5)

(defun print-umathchar (eqtb chr stream)
  "LuaTeX decodes the packed value as a signed 32-bit int with C's truncating division,
so from family 128 upwards the class it prints can be one more than the class defined."
  (declare (type (signed-byte 33) chr))
  (let* ((value (if (>= chr #x80000000) (- chr #x100000000) chr))
         (packed (logand (truncate value #x200000) #x7FF)))
    (print-esc eqtb "Umathchar" stream)
    (print-math-code (mod packed 8) (floor packed 8) (ldb (byte 21 0) value) stream)))

(defun print-cmd-chr (eqtb command chr stream)
  "Symbolic form of a command code and its modifier."
  (declare (type eqtb eqtb) (type (integer 0) command))
  (if (= command +xmath-given-cmd+)
      (print-umathchar eqtb chr stream)
      (lisptex.eqtb:print-cmd-chr eqtb command chr stream)))

(defgeneric host-print-mark (host mark stream)
  (:documentation
   "Print the token list of the current MARK: 0 top, 1 first, 2 bot, 3 split first,
4 split bot, all of mark class zero.")
  (:method ((host host) mark stream)
    (declare (ignore mark stream))
    (values)))

(defun print-meaning (eqtb command chr stream &key line-breaks)
  "print_meaning: what \\meaning, and with LINE-BREAKS what \\show, prints for
\(COMMAND, CHR). For a macro CHR is whatever HOST-PRINT-TOKEN-LIST accepts."
  (declare (type eqtb eqtb) (type (integer 0) command))
  (print-cmd-chr eqtb command chr stream)
  (flet ((separator ()
           (write-char #\: stream)
           (when line-breaks (terpri stream))))
    (cond ((>= command +call-cmd+)
           (separator)
           (when chr
             (host-print-token-list (eqtb-host eqtb) chr 10000000 stream)))
          ((and (= command +top-bot-mark-cmd+) (< chr +marks-code+))
           (separator)
           (host-print-mark (eqtb-host eqtb) chr stream)))))

(defun meaning-string (eqtb location &key line-breaks)
  "The \\meaning of the control sequence at LOCATION."
  (declare (type eqtb eqtb) (type integer location))
  (with-output-to-string (stream)
    (print-meaning eqtb (eq-type eqtb location) (equiv eqtb location) stream
                   :line-breaks line-breaks)))
