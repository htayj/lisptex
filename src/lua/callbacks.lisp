(in-package #:lisptex.lua)

(defvar *push-error-object-fn* nil)

(defvar *return-to-lua-hook* nil
  "A function called when a Lisp library function hands control back to Lua, or NIL. A host whose
output is buffered apart from C's stdout flushes it here, so that what Lua writes with io.write
comes after what the host printed before.")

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

(defun %dispatch-callback (l)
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
                    (let ((nret (unwind-protect (%with-lisp-float-modes (funcall fn state))
                                  (when *return-to-lua-hook* (funcall *return-to-lua-hook*)))))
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

(cffi:defcallback %lisp-callback-dispatch :int ((l lua-state-ptr))
  (%dispatch-callback l))

(defparameter *library-chunks* '("=(lisptex-helpers)" "=[lualibs " "=[luakpse " "=[texlib ")
  "How the sources of Lua code that stands for C code of LuaTeX begin.")

(defun %frame-position (l)
  "luaL_where: the source and line of the Lua code that called the running C function, as octets, or
NIL if C code called it. Frames of *LIBRARY-CHUNKS* do not count."
  (cffi:with-foreign-object (record :uint8 +lua-debug-size+)
    (loop for level from 1
          until (zerop (%lua-getstack l level record))
          do (%lua-getinfo l "Sl" record)
             (let ((source (cffi:foreign-string-to-lisp
                            (cffi:mem-ref record :pointer +lua-debug-source+)
                            :encoding :latin-1 :max-chars 32))
                   (line (cffi:mem-ref record :int +lua-debug-currentline+)))
               (unless (some (lambda (chunk) (eql 0 (search chunk source))) *library-chunks*)
                 (return
                   (and (plusp line)
                        (lua-octets (format nil "~a:~d: "
                                            (cffi:foreign-string-to-lisp
                                             (cffi:inc-pointer record +lua-debug-short-src+)
                                             :encoding :latin-1)
                                            line)
                                    :encoding :latin-1))))))))

(defun %add-position (l)
  "Put the position before the error on the stack top if it is a string."
  (when (= (%lua-type l -1) +lua-tstring+)
    (let ((position (%frame-position l)))
      (when position
        (let ((message (concatenate 'octets position (%read-lua-bytes-raw l -1))))
          (%lua-pop l 1)
          (cffi:with-pointer-to-vector-data (pointer message)
            (%lua-pushlstring l pointer (length message))))))))

(cffi:defcallback %lisp-function-dispatch :int ((l lua-state-ptr))
  ;; For the trampoline: the number of results, or -1 with the error on the stack top.
  (let ((count (%dispatch-callback l)))
    (declare (type fixnum count))
    (cond ((zerop (%lua-toboolean l (- count)))
           (%add-position l)
           -1)
          (t (1- count)))))

(defun %state-trampoline (core)
  (or (state-core-trampoline core)
      (setf (state-core-trampoline core)
            (%make-trampoline (cffi:callback %lisp-function-dispatch)
                              (cffi:foreign-symbol-pointer "lua_error")))))

(defun lua-push-function (state fn)
  (declare (type lua-state state)
           (type function fn))
  (let* ((l (%state-ptr state))
         (core (lua-state-core state)))
    (unless (lua-check-stack state 3)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (let ((trampoline (%state-trampoline core)))
      (cond (trampoline
             (%push-managed-ud state fn *callback-handle-mt-name*)
             (%lua-pushcclosure l trampoline 1))
            (t
             (%lua-rawgeti l +lua-registryindex+ (state-core-wrap-fn-ref core))
             (%push-managed-ud state fn *callback-handle-mt-name*)
             (%lua-pushcclosure l (cffi:callback %lisp-callback-dispatch) 1)
             (%pcall-with-msgh state 1 1))))
    (values)))

(defun lua-register-function (state name fn)
  (declare (type lua-state state)
           (type lua-string-designator name)
           (type function fn))
  (lua-push-function state fn)
  (lua-set-global state name)
  (values))
