(in-package :lisptex.main)

(defparameter +version+ "0.0.1")

(defun log-pathname (options)
  (let ((directory (options-output-directory options))
        (name (concatenate 'string (effective-jobname options) ".log")))
    (uiop:parse-native-namestring
     (if directory
         (concatenate 'string (string-right-trim "/" directory) "/" name)
         name))))

(defun banner (options)
  (format nil "This is lisptex, Version ~A~:[~;  (INITEX)~]" +version+ (options-ini options)))

(defun run-engine (options terminal)
  "Run one job described by OPTIONS, writing terminal output to TERMINAL; return the exit code."
  (let ((unimplemented "! lisptex: the engine is not implemented yet."))
    (with-open-file (log (log-pathname options)
                         :direction :output :if-exists :supersede :external-format :utf-8)
      (format log "~A~%**~A~%~A~%" (banner options) (options-first-line options) unimplemented))
    (format terminal "~A~%" (banner options))
    (unless (eq :batchmode (options-interaction options))
      (format terminal "~A~%Transcript written on ~A.log.~%"
              unimplemented (effective-jobname options)))
    1))
