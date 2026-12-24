(in-package :lisptex.main)

(defparameter +version+ "0.0.1")

(defun banner (options)
  (format nil "This is lisptex, Version ~A~:[~;  (INITEX)~]" +version+ (options-ini options)))

(defclass octet-relay (sb-gray:fundamental-binary-output-stream)
  ((target :initarg :target :reader relay-target))
  (:documentation "Binary output stream that forwards each octet to a character stream."))

(defmethod sb-gray:stream-write-byte ((stream octet-relay) byte)
  (write-char (code-char byte) (relay-target stream))
  byte)

(defmethod sb-gray:stream-finish-output ((stream octet-relay))
  (finish-output (relay-target stream)))

(defmethod sb-gray:stream-force-output ((stream octet-relay))
  (force-output (relay-target stream)))

(defmethod stream-element-type ((stream octet-relay))
  '(unsigned-byte 8))

(defun process-output-p (stream)
  (and (typep stream 'synonym-stream)
       (eq (synonym-stream-symbol stream) 'sb-sys:*stdout*)))

(defun run-engine (options terminal)
  "Run one job described by OPTIONS, writing terminal output to TERMINAL; return the exit code."
  (finish-output terminal)
  (lisptex.engine:run-job
   (lisptex.engine:make-job
    :first-line (options-first-line options)
    :ini (options-ini options)
    :interaction (options-interaction options)
    :jobname (options-jobname options)
    :output-directory (options-output-directory options)
    :halt-on-error (options-halt-on-error options)
    :file-line-error (options-file-line-error options)
    :lua-init (options-lua-init options)
    :lua-only (options-lua-only options)
    :format (options-format options)
    :safer (options-safer options)
    :shell-escape (options-shell-escape options)
    :arguments (options-arguments options)
    :script-index (options-script-index options)
    :banner (format nil "This is lisptex, Version ~A " +version+)
    :terminal (unless (process-output-p terminal)
                (make-instance 'octet-relay :target terminal)))))
