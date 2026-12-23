(in-package #:lisptex.lua)

(defun %call-with-optional-c-string (str fn)
  (if str
      (cffi:with-foreign-string (cstr str :encoding :utf-8)
        (funcall fn cstr))
      (funcall fn (cffi:null-pointer))))

(defun lua-load-bytes (state bytes &key (chunk-name "=(load)") mode)
  (declare (type lua-state state)
           (type string chunk-name))
  (let* ((l (%state-ptr state))
         (vec (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
                  bytes
                  (make-array (length bytes)
                              :element-type '(unsigned-byte 8)
                              :initial-contents bytes)))
         (len (length vec)))
    (declare (type (simple-array (unsigned-byte 8) (*)) vec)
             (type fixnum len))
    (unless (lua-check-stack state 1)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (let ((status
            (%call-with-optional-c-string
             mode
             (lambda (mode-ptr)
               (if (zerop len)
                   (cffi:with-foreign-string (empty "")
                     (%lual-loadbufferx l empty 0 chunk-name mode-ptr))
                   (cffi:with-pointer-to-vector-data (ptr vec)
                     (%lual-loadbufferx l ptr len chunk-name mode-ptr)))))))
      (unless (= status +lua-ok+)
        (%signal-lua-status state status :from-msgh nil))
      t)))

(defun lua-load-string (state code &key (chunk-name "=(load)") mode)
  (declare (type lua-state state)
           (type string code chunk-name))
  (lua-load-bytes state
                  (sb-ext:string-to-octets code :external-format :utf-8)
                  :chunk-name chunk-name
                  :mode mode))

(defun lua-load-file (state pathname &key mode)
  (declare (type lua-state state))
  (let ((l (%state-ptr state))
        (path-str (namestring pathname)))
    (unless (lua-check-stack state 1)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (let ((status
            (%call-with-optional-c-string
             mode
             (lambda (mode-ptr)
               (%lual-loadfilex l path-str mode-ptr)))))
      (unless (= status +lua-ok+)
        (%signal-lua-status state status :from-msgh nil))
      t)))

(defun lua-pcall (state nargs &optional (nresults +lua-multret+))
  (declare (type lua-state state)
           (type fixnum nargs nresults))
  (%pcall-with-msgh state nargs nresults))

(defun %call-top-and-collect (state args)
  (declare (type lua-state state)
           (type list args))
  (let ((nargs (length args)))
    (declare (type fixnum nargs))
    (when (plusp nargs)
      (unless (lua-check-stack state nargs)
        (error 'lua-memory-error :state state :message "Lua stack overflow pushing call arguments"))
      (dolist (arg args)
        (lua-push-lisp state arg)))
    (let* ((nres (lua-pcall state nargs +lua-multret+))
           (base (- (lua-get-top state) nres)))
      (declare (type fixnum nres base))
      (if (zerop nres)
          (values)
          (let ((results (loop for i fixnum from 1 to nres
                               collect (lua-to-lisp state (+ base i)))))
            (lua-pop state nres)
            (values-list results))))))

(defun lua-eval (state code &key (chunk-name "=(eval)") args mode)
  (declare (type lua-state state)
           (type string code chunk-name))
  (with-lua-stack-guard (state 0)
    (lua-load-string state code :chunk-name chunk-name :mode mode)
    (%call-top-and-collect state args)))

(defun lua-do-string (state code &key (chunk-name "=(load)") args mode)
  (declare (type lua-state state)
           (type string code chunk-name))
  (lua-eval state code :chunk-name chunk-name :args args :mode mode))

(defun lua-do-file (state pathname &key args mode)
  (declare (type lua-state state))
  (with-lua-stack-guard (state 0)
    (lua-load-file state pathname :mode mode)
    (%call-top-and-collect state args)))

(defun lua-call-global (state name &rest args)
  (declare (type lua-state state)
           (type string name))
  (with-lua-stack-guard (state 0)
    (lua-get-global state name)
    (%call-top-and-collect state args)))

(defun lua-call-ref (state ref &rest args)
  (declare (type lua-state state)
           (type lua-ref-object ref))
  (with-lua-stack-guard (state 0)
    (lua-push-ref state ref)
    (%call-top-and-collect state args)))
