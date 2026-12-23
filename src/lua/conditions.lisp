(in-package #:lisptex.lua)

(define-condition lua-condition (error)
  ((state :initarg :state :initform nil :reader lua-condition-state)
   (status :initarg :status :initform nil :reader lua-condition-status)
   (message :initarg :message :initform "" :reader lua-condition-message)
   (traceback :initarg :traceback :initform nil :reader lua-condition-traceback)
   (error-object :initarg :error-object :initform nil :reader lua-condition-error-object))
  (:report (lambda (c stream)
             (format stream "Lua error~@[ (~A)~]: ~A~@[~%~A~]"
                     (lua-condition-status c)
                     (lua-condition-message c)
                     (lua-condition-traceback c)))))

(define-condition lua-syntax-error (lua-condition) ())
(define-condition lua-runtime-error (lua-condition) ())
(define-condition lua-memory-error (lua-condition) ())
(define-condition lua-gc-error (lua-condition) ())
(define-condition lua-handler-error (lua-condition) ())
(define-condition lua-file-error (lua-condition) ())
(define-condition lua-argument-error (lua-condition) ())
(define-condition lua-state-closed-error (lua-condition) ())

(define-condition lua-raise-error (lua-condition) ())

(defun lua-error (control &rest args)
  (let ((msg (if args
                 (apply #'format nil control args)
                 (princ-to-string control))))
    (error 'lua-raise-error :message msg :error-object msg)))

(defun lua-raise (value)
  (error 'lua-raise-error
         :message (typecase value
                    (string value)
                    ((array (unsigned-byte 8) (*)) (%report-text (lua-octets value)))
                    (t (princ-to-string value)))
         :error-object value))
