(in-package #:lisptex.lua)

(declaim (inline lua-get-top lua-set-top lua-pop lua-push-value
                 lua-rotate lua-copy lua-insert lua-remove lua-replace
                 lua-abs-index lua-check-stack lua-type-code))

(defun lua-get-top (state)
  (declare (type lua-state state))
  (the fixnum (%lua-gettop (%state-ptr state))))

(defun lua-set-top (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-settop (%state-ptr state) idx)
  (values))

(defun lua-pop (state n)
  (declare (type lua-state state)
           (type fixnum n))
  (%lua-pop (%state-ptr state) n)
  (values))

(defun lua-push-value (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-pushvalue (%state-ptr state) idx)
  (values))

(defun lua-rotate (state idx n)
  (declare (type lua-state state)
           (type fixnum idx n))
  (%lua-rotate (%state-ptr state) idx n)
  (values))

(defun lua-copy (state from-idx to-idx)
  (declare (type lua-state state)
           (type fixnum from-idx to-idx))
  (%lua-copy (%state-ptr state) from-idx to-idx)
  (values))

(defun lua-insert (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-rotate (%state-ptr state) idx 1)
  (values))

(defun lua-remove (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (%lua-rotate l idx -1)
    (%lua-pop l 1))
  (values))

(defun lua-replace (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (%lua-copy l -1 idx)
    (%lua-pop l 1))
  (values))

(defun lua-abs-index (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (the fixnum (%lua-absindex (%state-ptr state) idx)))

(defun lua-check-stack (state extra)
  (declare (type lua-state state)
           (type fixnum extra))
  (not (zerop (%lua-checkstack (%state-ptr state) extra))))

(defmacro with-lua-stack-guard ((state &optional (expected-delta nil)) &body body)
  (let ((s (gensym "STATE"))
        (top (gensym "TOP"))
        (delta (gensym "DELTA"))
        (normal (gensym "NORMAL")))
    `(let* ((,s ,state)
            (,top (lua-get-top ,s))
            (,delta ,expected-delta)
            (,normal nil))
       (unwind-protect
           (multiple-value-prog1
               (progn ,@body)
             (setf ,normal t)
             (when ,delta
               (let ((actual (- (lua-get-top ,s) ,top)))
                 (unless (= actual ,delta)
                   (lua-set-top ,s ,top)
                   (error 'lua-runtime-error
                          :state ,s
                          :message (format nil "Lua stack imbalance: expected delta ~D, got ~D"
                                           ,delta actual))))))
         (unless ,normal
           (when (lua-state-open-p ,s)
             (lua-set-top ,s ,top)))))))

;; Type inspection

(defun lua-type-code (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (the fixnum (%lua-type (%state-ptr state) idx)))

(defun lua-type (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (ecase (lua-type-code state idx)
    (#.+lua-tnone+ :none)
    (#.+lua-tnil+ :nil)
    (#.+lua-tboolean+ :boolean)
    (#.+lua-tlightuserdata+ :lightuserdata)
    (#.+lua-tnumber+ :number)
    (#.+lua-tstring+ :string)
    (#.+lua-ttable+ :table)
    (#.+lua-tfunction+ :function)
    (#.+lua-tuserdata+ :userdata)
    (#.+lua-tthread+ :thread)))

(defun lua-type-name (state idx-or-code)
  (declare (type lua-state state)
           (type fixnum idx-or-code))
  (%lua-typename (%state-ptr state) (lua-type-code state idx-or-code)))

(defun lua-nil-p (state idx)
  (= (lua-type-code state idx) +lua-tnil+))

(defun lua-boolean-p (state idx)
  (= (lua-type-code state idx) +lua-tboolean+))

(defun lua-number-p (state idx)
  (= (lua-type-code state idx) +lua-tnumber+))

(defun lua-integer-p (state idx)
  (not (zerop (%lua-isinteger (%state-ptr state) idx))))

(defun lua-string-p (state idx)
  (= (lua-type-code state idx) +lua-tstring+))

(defun lua-table-p (state idx)
  (= (lua-type-code state idx) +lua-ttable+))

(defun lua-function-p (state idx)
  (= (lua-type-code state idx) +lua-tfunction+))

(defun lua-userdata-p (state idx)
  (= (lua-type-code state idx) +lua-tuserdata+))

(defun lua-lightuserdata-p (state idx)
  (= (lua-type-code state idx) +lua-tlightuserdata+))

(defun lua-thread-p (state idx)
  (= (lua-type-code state idx) +lua-tthread+))

(defun lua-none-p (state idx)
  (= (lua-type-code state idx) +lua-tnone+))

(defun lua-none-or-nil-p (state idx)
  (<= (lua-type-code state idx) +lua-tnil+))

;; Push primitives

(defun lua-push-nil (state)
  (declare (type lua-state state))
  (%lua-pushnil (%state-ptr state))
  (values))

(defun lua-push-boolean (state value)
  (declare (type lua-state state))
  (%lua-pushboolean (%state-ptr state) (if (and value (not (eq value :false))) 1 0))
  (values))

(defun lua-push-integer (state n)
  (declare (type lua-state state))
  (unless (typep n '(signed-byte 64))
    (error 'lua-argument-error
           :state state
           :message (format nil "Integer ~S out of signed 64-bit Lua integer range" n)))
  (%lua-pushinteger (%state-ptr state) n)
  (values))

(defun lua-push-number (state n)
  (declare (type lua-state state)
           (type real n))
  (%lua-pushnumber (%state-ptr state) (coerce n 'double-float))
  (values))

(defun lua-push-bytes (state bytes)
  (declare (type lua-state state))
  (let* ((l (%state-ptr state))
         (vec (if (typep bytes 'octets) bytes (coerce bytes 'octets))))
    (declare (type octets vec))
    (if (zerop (length vec))
        (%lua-pushstring l "")
        (cffi:with-pointer-to-vector-data (ptr vec)
          (%lua-pushlstring l ptr (length vec)))))
  (values))

(defun lua-push-string (state string &key (encoding :utf-8))
  "Push a Lisp string encoded with ENCODING, or an octet vector unchanged."
  (declare (type lua-state state)
           (type lua-string-designator string))
  (lua-push-bytes state (lua-octets string :encoding encoding)))

(defun lua-push-lightuserdata (state pointer)
  (declare (type lua-state state))
  (%lua-pushlightuserdata (%state-ptr state) pointer)
  (values))

(defun lua-push-global-table (state)
  (declare (type lua-state state))
  (%lua-rawgeti (%state-ptr state) +lua-registryindex+ +lua-ridx-globals+)
  (values))

(defun lua-create-table (state &optional (narr 0) (nrec 0))
  (declare (type lua-state state)
           (type fixnum narr nrec))
  (%lua-createtable (%state-ptr state) narr nrec)
  (values))

(defun lua-new-table (state)
  (declare (type lua-state state))
  (%lua-createtable (%state-ptr state) 0 0)
  (values))

;; Access primitives

(defun lua-to-boolean (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (not (zerop (%lua-toboolean (%state-ptr state) idx))))

(defun lua-to-integer (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (cffi:with-foreign-object (isnum :int)
      (let ((val (%lua-tointegerx l idx isnum)))
        (values val (not (zerop (cffi:mem-ref isnum :int))))))))

(defun lua-to-number (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (cffi:with-foreign-object (isnum :int)
      (let ((val (%lua-tonumberx l idx isnum)))
        (values val (not (zerop (cffi:mem-ref isnum :int))))))))

(defun %read-lua-bytes-raw (l idx)
  (cffi:with-foreign-object (len-ptr 'lua-size-t)
    (let ((ptr (%lua-tolstring l idx len-ptr)))
      (when (cffi:null-pointer-p ptr)
        (return-from %read-lua-bytes-raw nil))
      (let* ((len (cffi:mem-ref len-ptr 'lua-size-t))
             (buf (make-array len :element-type '(unsigned-byte 8))))
        (declare (type fixnum len)
                 (type (simple-array (unsigned-byte 8) (*)) buf))
        (dotimes (i len buf)
          (setf (aref buf i) (cffi:mem-aref ptr :uint8 i)))))))

(defun lua-to-bytes (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let ((l (%state-ptr state)))
    (unless (= (%lua-type l idx) +lua-tstring+)
      (return-from lua-to-bytes nil))
    (%read-lua-bytes-raw l idx)))

(defun lua-to-string (state idx &key coerce (encoding :utf-8))
  "Decode the Lua string at IDX. Signals LUA-ARGUMENT-ERROR when it is not valid in ENCODING;
use LUA-TO-BYTES for the exact value."
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (tp (%lua-type l idx)))
    (cond
      ((= tp +lua-tstring+)
       (lua-text (%read-lua-bytes-raw l idx) :encoding encoding))
      ((and coerce (= tp +lua-tnumber+))
       (%lua-pushvalue l idx)
       (unwind-protect (lua-text (%read-lua-bytes-raw l -1) :encoding encoding)
         (%lua-pop l 1)))
      (t nil))))

(defun lua-to-pointer (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-topointer (%state-ptr state) idx))

(defun lua-raw-len (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-rawlen (%state-ptr state) idx))

;; Raw table & metatable operations

(defun lua-raw-get (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-rawget (%state-ptr state) idx))

(defun lua-raw-set (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-rawset (%state-ptr state) idx)
  (values))

(defun lua-raw-get-i (state idx n)
  (declare (type lua-state state)
           (type fixnum idx)
           (type (signed-byte 64) n))
  (%lua-rawgeti (%state-ptr state) idx n))

(defun lua-raw-set-i (state idx n)
  (declare (type lua-state state)
           (type fixnum idx)
           (type (signed-byte 64) n))
  (%lua-rawseti (%state-ptr state) idx n)
  (values))

(defun lua-get-metatable (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (not (zerop (%lua-getmetatable (%state-ptr state) idx))))

(defun lua-set-metatable (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-setmetatable (%state-ptr state) idx)
  (values))

(defun lua-get-uservalue (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-getuservalue (%state-ptr state) idx))

(defun lua-set-uservalue (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-setuservalue (%state-ptr state) idx)
  (values))

(defun lua-raw-equal-p (state idx1 idx2)
  (declare (type lua-state state)
           (type fixnum idx1 idx2))
  (not (zerop (%lua-rawequal (%state-ptr state) idx1 idx2))))

;; Internal protected helper invocation (never lets Lua longjmp cross Lisp frames)

(defun %status-to-condition-class (status)
  (declare (type fixnum status))
  (case status
    (#.+lua-errsyntax+ 'lua-syntax-error)
    (#.+lua-errrun+ 'lua-runtime-error)
    (#.+lua-errmem+ 'lua-memory-error)
    (#.+lua-errgcmm+ 'lua-gc-error)
    (#.+lua-errerr+ 'lua-handler-error)
    (#.+lua-errfile+ 'lua-file-error)
    (otherwise 'lua-runtime-error)))

(defun %extract-error-info-and-pop (l from-msgh)
  (flet ((octets-at-top ()
           (when (= (%lua-type l -1) +lua-tstring+)
             (%read-lua-bytes-raw l -1))))
    (cond
      ((and from-msgh (= (%lua-type l -1) +lua-ttable+))
       (%lua-rawgeti l -1 2)
       (let ((message (or (octets-at-top) (lua-octets ""))))
         (%lua-pop l 1)
         (%lua-rawgeti l -1 3)
         (let ((traceback (octets-at-top)))
           (%lua-pop l 1)
           (%lua-rawgeti l -1 1)
           (let ((object
                   (case (%lua-type l -1)
                     (#.+lua-tnumber+
                      (if (not (zerop (%lua-isinteger l -1)))
                          (%lua-tointegerx l -1 (cffi:null-pointer))
                          (%lua-tonumberx l -1 (cffi:null-pointer))))
                     (#.+lua-tboolean+ (if (zerop (%lua-toboolean l -1)) :false t))
                     (#.+lua-tnil+ nil)
                     (t message))))
             (%lua-pop l 2)
             (values (%report-text message) (and traceback (%report-text traceback)) object)))))
      (t
       (let ((message (or (octets-at-top) (lua-octets ""))))
         (%lua-pop l 1)
         (values (%report-text message) nil message))))))

(defun %signal-lua-status (state status &key (from-msgh nil))
  (let ((l (lua-state-ptr state)))
    (multiple-value-bind (msg tb err-obj)
        (%extract-error-info-and-pop l from-msgh)
      (error (%status-to-condition-class status)
             :state state
             :status status
             :message msg
             :traceback tb
             :error-object err-obj))))

(defun lua-raw-pcall (state nargs nresults &optional (handler 0))
  "lua_pcall: return the status. After an error the error value is on the stack top. HANDLER is the
index of a message handler, 0 for none."
  (declare (type lua-state state)
           (type fixnum nargs nresults handler))
  (%lua-pcall (%state-ptr state) nargs nresults handler))

(defun %pcall-with-msgh (state nargs nresults)
  (declare (type lua-state state)
           (type fixnum nargs nresults))
  (let* ((l (%state-ptr state))
         (core (lua-state-core state))
         (func-idx (%lua-absindex l (- (+ nargs 1))))
         (base (- func-idx 1)))
    (declare (type fixnum func-idx base))
    (unless (not (zerop (%lua-checkstack l 2)))
      (error 'lua-memory-error :state state :message "Lua stack overflow"))
    (%lua-rawgeti l +lua-registryindex+ (state-core-msgh-ref core))
    (%lua-rotate l func-idx 1)
    (let ((status (%lua-pcall l nargs nresults func-idx)))
      (declare (type fixnum status))
      (cond
        ((= status +lua-ok+)
         (%lua-rotate l func-idx -1)
         (%lua-pop l 1)
         (the fixnum (- (%lua-gettop l) base)))
        (t
         ;; Stack has [..., msgh, err_obj]; remove msgh leaving only err_obj on top, then pop in signal.
         (%lua-rotate l func-idx -1)
         (%lua-pop l 1)
         (%signal-lua-status state status :from-msgh t))))))

(declaim (inline %plain-table-p))
(defun %plain-table-p (l abs-idx)
  (declare (type fixnum abs-idx))
  (and (= (%lua-type l abs-idx) +lua-ttable+)
       (let ((has-mt (%lua-getmetatable l abs-idx)))
         (if (zerop has-mt)
             t
             (progn (%lua-pop l 1) nil)))))

;; Metamethod-aware protected table, global, and operator access

(defun lua-get-table (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (if (%plain-table-p l abs-idx)
        (%lua-rawget l abs-idx)
        (let ((core (lua-state-core state)))
          (%lua-rawgeti l +lua-registryindex+ (state-core-get-helper-ref core))
          (%lua-pushvalue l abs-idx)
          (%lua-rotate l -3 -1)
          (%pcall-with-msgh state 2 1)
          (%lua-type l -1)))))

(defun lua-set-table (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (if (%plain-table-p l abs-idx)
        (%lua-rawset l abs-idx)
        (let ((core (lua-state-core state)))
          ;; Stack has [..., key, val]; call safe_set(t, key, val) consuming key and val.
          (%lua-rawgeti l +lua-registryindex+ (state-core-set-helper-ref core))
          (%lua-pushvalue l abs-idx)
          (%lua-rotate l -4 2)
          (%pcall-with-msgh state 3 0))))
  (values))

(defun lua-get-field (state idx field)
  (declare (type lua-state state)
           (type fixnum idx)
           (type lua-string-designator field))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (lua-push-string state field)
    (lua-get-table state abs-idx)))

(defun lua-set-field (state idx field)
  (declare (type lua-state state)
           (type fixnum idx)
           (type lua-string-designator field))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (lua-push-string state field)
    (%lua-rotate l -2 1)
    (lua-set-table state abs-idx))
  (values))

(defun lua-get-i (state idx n)
  (declare (type lua-state state)
           (type fixnum idx)
           (type (signed-byte 64) n))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (if (%plain-table-p l abs-idx)
        (%lua-rawgeti l abs-idx n)
        (progn
          (%lua-pushinteger l n)
          (lua-get-table state abs-idx)))))

(defun lua-set-i (state idx n)
  (declare (type lua-state state)
           (type fixnum idx)
           (type (signed-byte 64) n))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx)))
    (if (%plain-table-p l abs-idx)
        (%lua-rawseti l abs-idx n)
        (progn
          (%lua-pushinteger l n)
          (%lua-rotate l -2 1)
          (lua-set-table state abs-idx))))
  (values))

(defun lua-get-global (state name)
  (declare (type lua-state state)
           (type lua-string-designator name))
  (let ((l (%state-ptr state))
        (ok nil))
    (%lua-rawgeti l +lua-registryindex+ +lua-ridx-globals+)
    (unwind-protect
        (progn
          (lua-get-field state -1 name)
          (%lua-rotate l -2 1)
          (%lua-pop l 1)
          (setf ok t)
          (%lua-type l -1))
      (unless ok
        (%lua-pop l 1)))))

(defun lua-set-global (state name)
  (declare (type lua-state state)
           (type lua-string-designator name))
  (let ((l (%state-ptr state)))
    (%lua-rawgeti l +lua-registryindex+ +lua-ridx-globals+)
    (%lua-rotate l -2 1)
    (unwind-protect
        (lua-set-field state -2 name)
      (%lua-pop l 1)))
  (values))

(defun lua-next (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx))
         (core (lua-state-core state)))
    (%lua-rawgeti l +lua-registryindex+ (state-core-next-helper-ref core))
    (%lua-pushvalue l abs-idx)
    (%lua-rotate l -3 -1)
    (let ((nres (%pcall-with-msgh state 2 +lua-multret+)))
      (cond
        ((or (zerop nres)
             (= (%lua-type l (- nres)) +lua-tnil+))
         (%lua-pop l nres)
         nil)
        (t
         (when (> nres 2)
           (%lua-pop l (- nres 2)))
         (when (= nres 1)
           (%lua-pushnil l))
         t)))))

(defun lua-equal-p (state idx1 idx2)
  (declare (type lua-state state)
           (type fixnum idx1 idx2))
  (let* ((l (%state-ptr state))
         (a (%lua-absindex l idx1))
         (b (%lua-absindex l idx2))
         (core (lua-state-core state)))
    (%lua-rawgeti l +lua-registryindex+ (state-core-eq-helper-ref core))
    (%lua-pushvalue l a)
    (%lua-pushvalue l b)
    (%pcall-with-msgh state 2 1)
    (prog1 (not (zerop (%lua-toboolean l -1)))
      (%lua-pop l 1))))

(defun lua-less-than-p (state idx1 idx2)
  (declare (type lua-state state)
           (type fixnum idx1 idx2))
  (let* ((l (%state-ptr state))
         (a (%lua-absindex l idx1))
         (b (%lua-absindex l idx2))
         (core (lua-state-core state)))
    (%lua-rawgeti l +lua-registryindex+ (state-core-lt-helper-ref core))
    (%lua-pushvalue l a)
    (%lua-pushvalue l b)
    (%pcall-with-msgh state 2 1)
    (prog1 (not (zerop (%lua-toboolean l -1)))
      (%lua-pop l 1))))

(defun lua-len (state idx)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx))
         (core (lua-state-core state)))
    (%lua-rawgeti l +lua-registryindex+ (state-core-len-helper-ref core))
    (%lua-pushvalue l abs-idx)
    (%pcall-with-msgh state 1 1)
    (prog1 (%lua-tointegerx l -1 (cffi:null-pointer))
      (%lua-pop l 1))))
