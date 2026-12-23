(in-package #:lisptex.lua)

(defun %check-load-status (state status)
  (unless (= status +lua-ok+)
    (%signal-lua-status state status :from-msgh nil))
  t)

(defun lua-load-bytes (state bytes &key (chunk-name "=(load)") mode)
  (declare (type lua-state state)
           (type lua-string-designator chunk-name))
  (let* ((l (%state-ptr state))
         (vec (if (typep bytes 'octets) bytes (coerce bytes 'octets)))
         (buffer (if (zerop (length vec)) (lua-octets " ") vec)))
    (declare (type octets vec buffer))
    (unless (lua-check-stack state 1)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (%check-load-status
     state
     (%with-c-string (name chunk-name)
       (%with-c-string (mode-ptr mode)
         (cffi:with-pointer-to-vector-data (ptr buffer)
           (%with-lua-float-modes
             (%lual-loadbufferx l ptr (length vec) name mode-ptr))))))))

(defun lua-load-string (state code &key (chunk-name "=(load)") mode)
  (declare (type lua-state state)
           (type lua-string-designator code chunk-name))
  (lua-load-bytes state (lua-octets code) :chunk-name chunk-name :mode mode))

(defun lua-load-file (state file &key mode)
  "FILE is a pathname, a native namestring, or the octets of one."
  (declare (type lua-state state))
  (let ((l (%state-ptr state)))
    (unless (lua-check-stack state 1)
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (%check-load-status
     state
     (%with-c-string (name (if (pathnamep file) (uiop:native-namestring file) file))
       (%with-c-string (mode-ptr mode)
         (%with-lua-float-modes
           (%lual-loadfilex l name mode-ptr)))))))

(defun lua-pcall (state nargs &optional (nresults +lua-multret+))
  (declare (type lua-state state)
           (type fixnum nargs nresults))
  (%pcall-with-msgh state nargs nresults))

(defun lua-call (state args &key (strings :octets))
  "Pop the function on top of the stack, call it with the list ARGS and return its converted results."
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
                               collect (lua-to-lisp state (+ base i) :strings strings))))
            (lua-pop state nres)
            (values-list results))))))

(defun lua-eval (state code &key (chunk-name "=(eval)") args mode (strings :octets))
  (declare (type lua-state state)
           (type lua-string-designator code chunk-name))
  (with-lua-stack-guard (state 0)
    (lua-load-string state code :chunk-name chunk-name :mode mode)
    (lua-call state args :strings strings)))

(defun lua-do-string (state code &key (chunk-name "=(load)") args mode (strings :octets))
  (declare (type lua-state state)
           (type lua-string-designator code chunk-name))
  (lua-eval state code :chunk-name chunk-name :args args :mode mode :strings strings))

(defun lua-do-file (state pathname &key args mode (strings :octets))
  (declare (type lua-state state))
  (with-lua-stack-guard (state 0)
    (lua-load-file state pathname :mode mode)
    (lua-call state args :strings strings)))

(defun lua-call-global (state name &rest args)
  (declare (type lua-state state)
           (type lua-string-designator name))
  (with-lua-stack-guard (state 0)
    (lua-get-global state name)
    (lua-call state args)))

(defun lua-call-ref (state ref &rest args)
  (declare (type lua-state state)
           (type lua-ref-object ref))
  (with-lua-stack-guard (state 0)
    (lua-push-ref state ref)
    (lua-call state args)))
