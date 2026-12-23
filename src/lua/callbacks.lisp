(in-package #:lisptex.lua)

(defvar *push-error-object-fn* nil)

(defun %push-callback-error (state err-obj fallback-msg)
  (let ((l (lua-state-ptr state)))
    (%lua-checkstack l 2)
    (%lua-pushboolean l 0)
    (cond
      ((stringp err-obj)
       (lua-push-string state err-obj))
      ((and *push-error-object-fn* err-obj)
       (handler-case
           (funcall *push-error-object-fn* state err-obj)
         (serious-condition ()
           (lua-push-string state (or fallback-msg "(error pushing Lua error object)")))))
      (t
       (lua-push-string state (or fallback-msg "Lua callback error"))))))

(cffi:defcallback %lisp-callback-dispatch :int ((l lua-state-ptr))
  ;; Two-layer shield: handler-case converts Lisp conditions to (false, msg)
  ;; returned normally to Lua's wrapper, and unwind-protect with return-from
  ;; intercepts any raw non-local transfer (throw/return-from) so Lisp never
  ;; unwinds across C frames and Lua never longjmps across Lisp frames.
  (let ((completed nil))
    (block callback-exit
      (unwind-protect
          (handler-case
              (let ((state (%resolve-lua-state l)))
                (unless state
                  (%lua-checkstack l 2)
                  (%lua-pushboolean l 0)
                  (%lua-pushstring l "Unregistered Lua state in Lisp callback")
                  (setf completed t)
                  (return-from callback-exit 2))
                (let ((ud (%lua-touserdata l (%lua-upvalueindex 1))))
                  (multiple-value-bind (fn valid-p)
                      (%read-managed-ud-ptr state ud)
                    (unless (and valid-p (functionp fn))
                      (%lua-checkstack l 2)
                      (%lua-pushboolean l 0)
                      (%lua-pushstring l "Invalid or released Lisp callback handle")
                      (setf completed t)
                      (return-from callback-exit 2))
                    (let ((nret (%with-lisp-float-modes (funcall fn state))))
                      (unless (and (typep nret 'fixnum) (>= nret 0))
                        (%push-callback-error
                         state nil
                         (format nil "Lisp Lua callback must return a non-negative fixnum, got ~S"
                                 nret))
                        (setf completed t)
                        (return-from callback-exit 2))
                      (%lua-checkstack l 1)
                      (%lua-pushboolean l 1)
                      (when (plusp nret)
                        (%lua-rotate l (- (1+ nret)) 1))
                      (setf completed t)
                      (return-from callback-exit (1+ nret))))))
            (lua-raise-error (c)
              (let ((state (%resolve-lua-state l)))
                (if state
                    (%push-callback-error state
                                          (lua-condition-error-object c)
                                          (lua-condition-message c))
                    (progn
                      (%lua-checkstack l 2)
                      (%lua-pushboolean l 0)
                      (%lua-pushstring l (lua-condition-message c)))))
              (setf completed t)
              (return-from callback-exit 2))
            (lua-condition (c)
              (let ((state (%resolve-lua-state l)))
                (if state
                    (let ((object (lua-condition-error-object c)))
                      (%push-callback-error state
                                            (if (%octet-vector-p object)
                                                object
                                                (lua-condition-message c))
                                            (lua-condition-message c)))
                    (progn
                      (%lua-checkstack l 2)
                      (%lua-pushboolean l 0)
                      (%lua-pushstring l (lua-condition-message c)))))
              (setf completed t)
              (return-from callback-exit 2))
            (serious-condition (c)
              (let ((state (%resolve-lua-state l))
                    (msg (princ-to-string c)))
                (if state
                    (%push-callback-error state msg msg)
                    (progn
                      (%lua-checkstack l 2)
                      (%lua-pushboolean l 0)
                      (%lua-pushstring l msg))))
              (setf completed t)
              (return-from callback-exit 2)))
        (unless completed
          (ignore-errors
            (%lua-checkstack l 2)
            (%lua-pushboolean l 0)
            (%lua-pushstring l "Non-local Lisp exit intercepted across Lua C boundary"))
          (return-from callback-exit 2))))))

(defun lua-push-function (state fn)
  (declare (type lua-state state)
           (type function fn))
  (let* ((l (%state-ptr state))
         (core (lua-state-core state)))
    (unless (lua-check-stack state 3)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (%lua-rawgeti l +lua-registryindex+ (state-core-wrap-fn-ref core))
    (%push-managed-ud state fn *callback-handle-mt-name*)
    (%lua-pushcclosure l (cffi:callback %lisp-callback-dispatch) 1)
    (%pcall-with-msgh state 1 1)
    (values)))

(defun lua-register-function (state name fn)
  (declare (type lua-state state)
           (type lua-string-designator name)
           (type function fn))
  (lua-push-function state fn)
  (lua-set-global state name)
  (values))
