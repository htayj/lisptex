(in-package #:lisptex.eqtb)

(define-condition capacity-exceeded (error)
  ((name :initarg :name :reader capacity-exceeded-name)
   (size :initarg :size :reader capacity-exceeded-size))
  (:report (lambda (condition stream)
             (format stream "TeX capacity exceeded, sorry [~A=~D]"
                     (capacity-exceeded-name condition) (capacity-exceeded-size condition)))))

(define-condition confusion (error)
  ((place :initarg :place :reader confusion-place))
  (:report (lambda (condition stream)
             (format stream "This can't happen (~A)" (confusion-place condition)))))

(defclass host () ()
  (:documentation
   "The parts of the engine the table of equivalents calls out to. Token lists, glue
specifications, nodes and shapes are opaque here; subclasses know how to print and
release them."))

(defgeneric host-diagnostic (host text fresh-line-p)
  (:documentation
   "Emit TEXT between begin_diagnostic and end_diagnostic(false). FRESH-LINE-P asks for
print_nl before the text; a new line always follows it.")
  (:method ((host host) text fresh-line-p)
    (declare (ignore text fresh-line-p))
    (values)))

(defgeneric host-diagnostic-operations (host operations fresh-line-p)
  (:documentation
   "Like HOST-DIAGNOSTIC, but with the text as print operations so that a printer can
break lines where LuaTeX does. The default joins them up and calls HOST-DIAGNOSTIC.")
  (:method ((host host) operations fresh-line-p)
    (host-diagnostic host
                     (with-output-to-string (stream)
                       (write-print-operations operations stream))
                     fresh-line-p)))

(defgeneric host-line (host)
  (:documentation "The current input line, recorded when a group starts.")
  (:method ((host host)) 0))

(defgeneric host-destroy (host command value)
  (:documentation "The table dropped its reference to VALUE, held under COMMAND.")
  (:method ((host host) command value)
    (declare (ignore command value))
    (values)))

(defgeneric host-reinsert-token (host token more-p)
  (:documentation
   "Push an \\aftergroup token back onto the input. Tokens arrive last-saved first; MORE-P
is true when TOKEN goes in front of one already pushed for this group.")
  (:method ((host host) token more-p)
    (declare (ignore token more-p))
    (values)))

(defgeneric host-group-ending (host eqtb)
  (:documentation
   "Called when a group is about to be popped, with SAVE-PTR at its boundary and
CUR-BOUNDARY still current: the place for LuaTeX's grp_stack check and for dropping the
attribute list cache.")
  (:method ((host host) eqtb)
    (declare (ignore eqtb))
    (values)))

(defgeneric host-print-token-list (host value limit stream)
  (:method ((host host) value limit stream)
    (declare (ignore limit))
    (princ value stream)))

(defgeneric host-print-glue (host value unit stream)
  (:method ((host host) value unit stream)
    (princ value stream)
    (tprint-text unit stream)))

(defgeneric host-print-box (host value stream)
  (:documentation "show_node_list with depth_threshold 0 and breadth_max 1.")
  (:method ((host host) value stream)
    (princ value stream)))

(defgeneric host-print-shape (host location value stream)
  (:documentation
   "Print the non-null shape VALUE of \\parshape or an e-TeX penalty array at LOCATION.")
  (:method ((host host) location value stream)
    (declare (ignore location))
    (princ value stream)))

(defgeneric host-print-font-selector (host font stream)
  (:documentation "The font name, and its size when that is not the design size.")
  (:method ((host host) font stream)
    (princ font stream)))

(defgeneric host-print-font-identifier (host eqtb font stream)
  (:method ((host host) eqtb font stream)
    (print-esc eqtb (or (cs-text eqtb (+ +font-id-base+ font)) "") stream)))

(defgeneric host-protected-macro-p (host value)
  (:method ((host host) value)
    (declare (ignore value))
    nil))

(defgeneric host-math-family-changed (host eqtb family size font level)
  (:documentation "fixup_math_parameters, run between a family assignment and its trace.")
  (:method ((host host) eqtb family size font level)
    (declare (ignore eqtb family size font level))
    (values)))

(defgeneric host-error (host message help)
  (:documentation
   "A recoverable TeX error: print_err of MESSAGE, the HELP lines, then error().")
  (:method ((host host) message help)
    (declare (ignore help))
    (warn "~A" message)))
