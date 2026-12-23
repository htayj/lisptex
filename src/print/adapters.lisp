(in-package #:lisptex.print)

(defgeneric host-printer (host)
  (:documentation "The printer an engine object writes to."))

(defclass printing-host (lisptex.eqtb:host)
  ((printer :initarg :printer :accessor host-printer))
  (:documentation "An eqtb host whose traces go to a printer."))

(defmethod lisptex.eqtb:host-diagnostic ((host printing-host) text fresh-line-p)
  (let ((p (host-printer host)))
    (with-diagnostic (p)
      (when fresh-line-p (print-nlp p))
      (lprint p text))))

(defun replay-print-operations (p operations)
  "Print OPERATIONS, as recorded by lisptex.eqtb:call-with-print-operations."
  (loop for (kind . argument) in operations
        do (ecase kind
             (:print (lprint p argument))
             (:tprint (tprint p argument))
             (:code (print-code p argument))
             (:newline (print-ln p))
             (:fresh-line (print-nlp p))))
  (values))

(defmethod lisptex.eqtb:host-diagnostic-operations ((host printing-host) operations fresh-line-p)
  (let ((p (host-printer host)))
    (with-diagnostic (p)
      (when fresh-line-p (print-nlp p))
      (replay-print-operations p operations))))

(defclass printing-env ()
  ((printer :initarg :printer :accessor host-printer))
  (:documentation
   "Mixin for a tokenizer environment that reports tokenizer errors through a printer."))

(defmethod lisptex.tokens:tokenizer-error ((env printing-env) kind &rest arguments)
  (declare (ignore arguments))
  (let ((p (host-printer env)))
    (flet ((report-while-scanning (message &rest help)
             (setf (printer-deletions-allowed p) nil)
             (apply #'tex-error p message help)
             (setf (printer-deletions-allowed p) t)))
      (ecase kind
        (:six-hex-digits (tex-error p "^^^^^^ needs six hex digits"))
        (:six-hex-digits-end-of-input (tex-error p "^^^^^^ needs six hex digits, end of input"))
        (:four-hex-digits (tex-error p "^^^^ needs four hex digits"))
        (:four-hex-digits-end-of-input (tex-error p "^^^^ needs four hex digits, end of input"))
        (:invalid-utf8
         (report-while-scanning "String contains an invalid utf-8 sequence"
                                "A funny symbol that I can't read has just been (re)read."
                                "Just continue, I'll change it to 0xFFFD."))
        (:invalid-character
         (report-while-scanning "Text line contains an invalid character"
                                "A funny symbol that I can't read has just been input."
                                "Continue, and I'll forget that it ever happened."))
        (:interwoven-alignment-preambles
         (fatal-error p "(interwoven alignment preambles are not allowed)"))))))
