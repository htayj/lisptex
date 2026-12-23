(in-package #:lisptex.eqtb)

;;; LuaTeX breaks transcript lines differently for text sent through tprint, print and
;;; print_ln, so traces are recorded as operations that a printer can replay. An
;;; operation is (:TPRINT . string), (:PRINT . string), (:CODE . code point), (:NEWLINE)
;;; for print_ln or (:FRESH-LINE) for print_nlp.

(defclass operation-stream (sb-gray:fundamental-character-output-stream)
  ((operations :initform '() :accessor operations)))

(defun record (stream kind argument)
  (let ((last (first (operations stream))))
    (if (and (member kind '(:print :tprint)) (eq kind (car last)))
        (setf (cdr last) (concatenate 'string (cdr last) argument))
        (push (cons kind argument) (operations stream)))))

(defmethod sb-gray:stream-write-char ((stream operation-stream) char)
  (if (char= char #\Newline)
      (record stream :newline nil)
      (record stream :print (string char)))
  char)

(defmethod sb-gray:stream-write-string ((stream operation-stream) string
                                        &optional (start 0) end)
  (record stream :print (subseq string start end))
  string)

(defmethod sb-gray:stream-fresh-line ((stream operation-stream))
  (record stream :fresh-line nil)
  t)

(defmethod sb-gray:stream-line-column ((stream operation-stream))
  nil)

(defun call-with-print-operations (function)
  "Call FUNCTION with a stream and return what it printed there as operations."
  (declare (type function function))
  (let ((stream (make-instance 'operation-stream)))
    (funcall function stream)
    (nreverse (operations stream))))

(defun write-print-operations (operations stream)
  "The text of OPERATIONS, ignoring line breaking."
  (loop for (kind . argument) in operations
        do (ecase kind
             ((:print :tprint) (write-string argument stream))
             (:code (write-char (code-char argument) stream))
             (:newline (terpri stream))
             (:fresh-line (fresh-line stream)))))

(defun tprint-text (text stream)
  "Print TEXT as LuaTeX prints a C string."
  (declare (type string text))
  (if (typep stream 'operation-stream)
      (when (plusp (length text))
        (record stream :tprint text))
      (write-string text stream)))

(defun print-code (code stream)
  "LuaTeX's print of a character code."
  (declare (type (integer 0) code))
  (when (< code char-code-limit)
    (if (typep stream 'operation-stream)
        (record stream :code code)
        (write-char (code-char code) stream))))

(defun print-code-point (code stream)
  "For host print methods: a character that LuaTeX prints by its code."
  (print-code code stream))
