(in-package :lisptex.harness)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defparameter *tool-timeout* 60
  "Seconds before a program that inspects or renders an output is killed.")

(define-condition tool-error (error)
  ((command :initarg :command :reader tool-error-command)
   (reason :initarg :reason :reader tool-error-reason))
  (:report (lambda (condition stream)
             (format stream "~{~A~^ ~}: ~A" (tool-error-command condition)
                     (tool-error-reason condition)))))

(defun read-file-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun write-file-octets (path octets)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :element-type '(unsigned-byte 8))
    (write-sequence octets stream)))

(defun octets-text (octets)
  (sb-ext:octets-to-string octets :external-format :latin-1))

(defun tool-environment ()
  (cons "LC_ALL=C" (remove-if (lambda (entry) (uiop:string-prefix-p "LC_ALL=" entry))
                              (sb-ext:posix-environ))))

(defun start-tool (command)
  "Start COMMAND, whose octets can be read from the process output."
  (let ((program (or (search-path-for (first command))
                     (error 'tool-error :command command :reason "no such program in PATH"))))
    (sb-ext:run-program program (rest command)
                        :wait nil :input nil :output :stream :error nil
                        :external-format :latin-1 :environment (tool-environment))))

(defun call-with-tool-output (function command &key (accept '(0)))
  "Call FUNCTION with a binary stream of what COMMAND prints. Return its value and the exit code."
  (let* ((process (start-tool command))
         (timer (sb-ext:make-timer (lambda ()
                                     (when (sb-ext:process-alive-p process)
                                       (sb-ext:process-kill process sb-posix:sigkill)))
                                   :thread t)))
    (sb-ext:schedule-timer timer *tool-timeout*)
    (unwind-protect
         (let ((value (funcall function (sb-ext:process-output process))))
           (sb-ext:process-wait process)
           (let ((code (sb-ext:process-exit-code process)))
             (cond ((not (eq :exited (sb-ext:process-status process)))
                    (error 'tool-error :command command
                                       :reason (format nil "killed by signal ~D" code)))
                   ((not (member code accept))
                    (error 'tool-error :command command
                                       :reason (format nil "exit code ~D" code))))
             (values value code)))
      (sb-ext:unschedule-timer timer)
      (when (sb-ext:process-alive-p process)
        (sb-ext:process-kill process sb-posix:sigkill)
        (sb-ext:process-wait process))
      (sb-ext:process-close process))))

(defun read-all-text (stream)
  (with-output-to-string (output)
    (loop with buffer = (make-string 65536)
          for end = (read-sequence buffer stream)
          while (plusp end)
          do (write-string buffer output :end end))))

(defun tool-text (command &key (accept '(0)))
  (call-with-tool-output #'read-all-text command :accept accept))
