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

(defun make-job (options terminal)
  (lisptex.engine:make-job
   :first-line (options-first-line options)
   :input-name (options-input-name options)
   :ini (options-ini options)
   :interaction (options-interaction options)
   :jobname (options-jobname options)
   :progname (options-progname options)
   :utc (options-utc options)
   :output-directory (or (options-output-directory options)
                         (uiop:getenvp "TEXMF_OUTPUT_DIRECTORY"))
   :halt-on-error (options-halt-on-error options)
   :file-line-error (options-file-line-error options)
   :check-dvi-total-pages (options-check-dvi-total-pages options)
   :format (options-format options)
   :after-format (lambda () (apply-parameter-options options))
   :synctex (options-synctex options)
   :lua-init (options-lua-init options)
   :lua-only (options-lua-only options)
   :lua-debug (options-lua-debug options)
   :safer (options-safer options)
   :shell-escape (options-shell-escape options)
   :shell-flag (options-shell-flag options)
   :shell-restricted-flag (options-shell-restricted options)
   :cnf-lines (options-cnf-lines options)
   :kpathsea-debug (options-kpathsea-debug options)
   :arguments (options-arguments options)
   :script-index (options-script-index options)
   :banner (format nil "This is lisptex, Version ~A " +version+)
   :terminal (unless (process-output-p terminal)
               (make-instance 'octet-relay :target terminal))
   :stdin (when (process-output-p terminal)
            (lisptex.engine::make-stdin-stream))))

(defun run-jobname ()
  "The name of the job that ran, or NIL if it did not get as far as opening its log."
  (and *run-engine*
       (let ((lisptex.engine::*e* *run-engine*))
         lisptex.engine::job-name)))

(defun run-engine (options terminal)
  "Run one job described by OPTIONS, writing terminal output to TERMINAL; return the exit code."
  (finish-output terminal)
  (let ((lisptex.lualibs:*engine* (options-engine options))
        (lisptex.lualibs:*socket* (options-socket options))
        (*run-options* options)
        (*run-engine* nil)
        (*recorder*
          (and (options-recorder options)
               (not (options-lua-only options))
               (make-recorder (or (effective-progname options) "luatex")
                              (let ((directory (options-output-directory options)))
                                (and directory
                                     (uiop:ensure-directory-pathname
                                      (merge-pathnames
                                       (sb-ext:parse-native-namestring directory)))))))))
    (unwind-protect (lisptex.engine:run-job (make-job options terminal))
      (when *recorder*
        (finish-recorder *recorder* (run-jobname))))))
