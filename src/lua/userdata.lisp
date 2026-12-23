(in-package #:lisptex.lua)

(defvar *defined-metatables* (make-hash-table :test #'equal))

(defstruct (metatable-spec (:constructor %make-metatable-spec))
  (name "" :type string)
  (methods nil :type list)
  (metamethods nil :type list)
  (finalizer nil :type (or null function)))

(defun %normalize-mt-name (name)
  (etypecase name
    (string name)
    (symbol
     (let ((spec (gethash name *defined-metatables*)))
       (if spec
           (metatable-spec-name spec)
           (string-downcase (symbol-name name)))))))

(defun lua-register-metatable (state type-name &key methods metamethods finalizer)
  (declare (type lua-state state))
  (let* ((l (%state-ptr state))
         (core (lua-state-core state))
         (mt-name (%normalize-mt-name type-name)))
    (with-lua-stack-guard (state 0)
      (%lual-newmetatable l mt-name)
      ;; Always install the safe handle-releasing __gc callback.
      (lua-push-string state "__gc")
      (%lua-pushcclosure l (cffi:callback %lua-userdata-gc-cb) 0)
      (%lua-rawset l -3)
      (let ((has-custom-index nil))
        (dolist (entry metamethods)
          (let ((mm-name (car entry))
                (mm-fn (cdr entry)))
            (when (string= mm-name "__gc")
              (error 'lua-argument-error
                     :state state
                     :message "Use :finalizer instead of overriding __gc on managed userdata"))
            (when (string= mm-name "__index")
              (setf has-custom-index t))
            (lua-push-string state mm-name)
            (lua-push-function state mm-fn)
            (%lua-rawset l -3)))
        (when methods
          (%lua-createtable l 0 (length methods))
          (dolist (entry methods)
            (lua-push-string state (car entry))
            (lua-push-function state (cdr entry))
            (%lua-rawset l -3))
          (lua-push-string state (if has-custom-index "__methods" "__index"))
          (%lua-rotate l -2 1)
          (%lua-rawset l -3)))
      (%lua-pop l 1))
    (setf (gethash mt-name (state-core-metatables core))
          (or finalizer :no-finalizer))
    mt-name))

(defun install-lua-metatable (state name)
  (declare (type lua-state state))
  (let ((spec (or (gethash name *defined-metatables*)
                  (when (stringp name)
                    (gethash name *defined-metatables*)))))
    (unless spec
      (error 'lua-argument-error
             :state state
             :message (format nil "Unknown declarative Lua metatable ~S" name)))
    (lua-register-metatable state
                            (metatable-spec-name spec)
                            :methods (metatable-spec-methods spec)
                            :metamethods (metatable-spec-metamethods spec)
                            :finalizer (metatable-spec-finalizer spec))))

(defun %ensure-metatable-installed (state type-name)
  (let* ((core (lua-state-core state))
         (mt-name (%normalize-mt-name type-name))
         (entry (gethash mt-name (state-core-metatables core))))
    (unless entry
      (let ((spec (or (gethash type-name *defined-metatables*)
                      (gethash mt-name *defined-metatables*))))
        (if spec
            (progn
              (install-lua-metatable state type-name)
              (setf entry (gethash mt-name (state-core-metatables core))))
            (error 'lua-argument-error
                   :state state
                   :message (format nil "Lua metatable ~S is not registered in this state"
                                    type-name)))))
    (values mt-name (if (eq entry :no-finalizer) nil entry))))

(defun %fn-ref-form-p (body)
  (and (= (length body) 1)
       (let ((form (first body)))
         (or (symbolp form)
             (and (consp form) (eq (first form) 'function))))))

(defun %compile-handler-clause (kind rest strings)
  (ecase kind
    ((:method :metamethod)
     (destructuring-bind (lua-key &rest body) rest
       (if (%fn-ref-form-p body)
           `(cons ,lua-key (lua-wrap-lisp-function ,(first body) :strings ,strings))
           (destructuring-bind (lambda-list &body fn-body) body
             `(cons ,lua-key
                    (lua-wrap-lisp-function (lambda ,lambda-list ,@fn-body)
                                            :strings ,strings))))))
    ((:state-method :state-metamethod)
     (destructuring-bind (lua-key lambda-list &body fn-body) rest
       `(cons ,lua-key
              (lua-wrap-lisp-function (lambda ,lambda-list ,@fn-body)
                                      :pass-state t :strings ,strings))))
    ((:raw-method :raw-metamethod)
     (destructuring-bind (lua-key &rest body) rest
       (if (%fn-ref-form-p body)
           `(cons ,lua-key ,(first body))
           (destructuring-bind (lambda-list &body fn-body) body
             `(cons ,lua-key (lambda ,lambda-list ,@fn-body))))))))

(defmacro define-lua-metatable (name (&key lua-name finalizer (strings :octets)) &body clauses)
  (let ((mt-str (or lua-name (string-downcase (symbol-name name))))
        (method-forms nil)
        (mm-forms nil)
        (fin-form finalizer))
    (dolist (clause clauses)
      (ecase (first clause)
        ((:method :state-method :raw-method)
         (push (%compile-handler-clause (first clause) (rest clause) strings) method-forms))
        ((:metamethod :state-metamethod :raw-metamethod)
         (push (%compile-handler-clause (first clause) (rest clause) strings) mm-forms))
        (:finalizer
         (destructuring-bind (lambda-list &body fn-body) (rest clause)
           (setf fin-form `(lambda ,lambda-list ,@fn-body))))))
    `(eval-when (:load-toplevel :execute)
       (let ((spec (%make-metatable-spec
                    :name ,mt-str
                    :methods (list ,@(nreverse method-forms))
                    :metamethods (list ,@(nreverse mm-forms))
                    :finalizer ,fin-form)))
         (setf (gethash ',name *defined-metatables*) spec
               (gethash ,mt-str *defined-metatables*) spec)
         ',name))))

(defun lua-push-userdata (state object type-name)
  (declare (type lua-state state))
  (multiple-value-bind (mt-name finalizer)
      (%ensure-metatable-installed state type-name)
    (%push-managed-ud state object mt-name finalizer))
  (values))

(defun lua-test-userdata (state idx type-name)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (mt-name (%normalize-mt-name type-name))
         (ud (%lual-testudata l idx mt-name)))
    (%read-managed-ud-ptr state ud)))

(defun lua-check-userdata (state idx type-name)
  (declare (type lua-state state)
           (type fixnum idx))
  (multiple-value-bind (obj valid-p)
      (lua-test-userdata state idx type-name)
    (unless valid-p
      (error 'lua-argument-error
             :state state
             :message (format nil "Expected live userdata of type ~A at stack index ~D"
                              (%normalize-mt-name type-name) idx)))
    obj))

(defun lua-userdata-object (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (unless (= (%lua-type l idx) +lua-tuserdata+)
      (return-from lua-userdata-object (values nil nil)))
    (%read-managed-ud-ptr state (%lua-touserdata l idx))))

(defun lua-userdata-valid-p (state idx &optional type-name)
  (declare (type lua-state state)
           (type fixnum idx))
  (multiple-value-bind (obj valid-p)
      (if type-name
          (lua-test-userdata state idx type-name)
          (lua-userdata-object state idx))
    (declare (ignore obj))
    valid-p))
