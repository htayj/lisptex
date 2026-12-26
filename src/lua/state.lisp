(in-package #:lisptex.lua)

(defconstant +ud-magic+ #x4C545544)
(defconstant +ud-size+ 16)
(defconstant +ud-off-magic+ 0)
(defconstant +ud-off-state-id+ 4)
(defconstant +ud-off-handle-id+ 8)
(defconstant +ud-off-generation+ 12)

(defparameter *callback-handle-mt-name* "lisptex.internal.callback_handle")

(defstruct (handle-table (:constructor %make-handle-table))
  (objects (make-array 64 :initial-element nil) :type simple-vector)
  (finalizers (make-array 64 :initial-element nil) :type simple-vector)
  (generations (make-array 64 :element-type '(unsigned-byte 32) :initial-element 1)
   :type (simple-array (unsigned-byte 32) (*)))
  (free-list nil :type list)
  (next-slot 0 :type fixnum)
  (live-count 0 :type fixnum))

(defun %handle-table-grow (tbl)
  (declare (type handle-table tbl))
  (let* ((old-objs (handle-table-objects tbl))
         (old-fins (handle-table-finalizers tbl))
         (old-gens (handle-table-generations tbl))
         (old-cap (length old-objs))
         (new-cap (* old-cap 2))
         (new-objs (make-array new-cap :initial-element nil))
         (new-fins (make-array new-cap :initial-element nil))
         (new-gens (make-array new-cap :element-type '(unsigned-byte 32) :initial-element 1)))
    (declare (type fixnum old-cap new-cap))
    (replace new-objs old-objs)
    (replace new-fins old-fins)
    (replace new-gens old-gens)
    (setf (handle-table-objects tbl) new-objs
          (handle-table-finalizers tbl) new-fins
          (handle-table-generations tbl) new-gens)
    tbl))

(defun %handle-alloc (tbl object &optional finalizer)
  (declare (type handle-table tbl))
  (let ((slot (if (handle-table-free-list tbl)
                  (pop (handle-table-free-list tbl))
                  (let ((idx (handle-table-next-slot tbl)))
                    (when (>= idx (length (handle-table-objects tbl)))
                      (%handle-table-grow tbl))
                    (setf (handle-table-next-slot tbl) (1+ idx))
                    idx))))
    (declare (type fixnum slot))
    (setf (svref (handle-table-objects tbl) slot) object
          (svref (handle-table-finalizers tbl) slot) finalizer)
    (incf (handle-table-live-count tbl))
    (values slot (aref (handle-table-generations tbl) slot))))

(declaim (inline %handle-get))
(defun %handle-get (tbl slot generation)
  (declare (type handle-table tbl)
           (type fixnum slot)
           (type (unsigned-byte 32) generation))
  (let ((gens (handle-table-generations tbl)))
    (if (and (>= slot 0)
             (< slot (handle-table-next-slot tbl))
             (= (aref gens slot) generation))
        (values (svref (handle-table-objects tbl) slot) t)
        (values nil nil))))

(defun %handle-free (tbl slot generation)
  (declare (type handle-table tbl)
           (type fixnum slot)
           (type (unsigned-byte 32) generation))
  (let ((gens (handle-table-generations tbl)))
    (when (and (>= slot 0)
               (< slot (handle-table-next-slot tbl))
               (= (aref gens slot) generation))
      (let ((obj (svref (handle-table-objects tbl) slot))
            (fin (svref (handle-table-finalizers tbl) slot))
            (next-gen (logand #xFFFFFFFF (1+ generation))))
        (when (zerop next-gen)
          (setf next-gen 1))
        (setf (aref gens slot) next-gen
              (svref (handle-table-objects tbl) slot) nil
              (svref (handle-table-finalizers tbl) slot) nil)
        (push slot (handle-table-free-list tbl))
        (decf (handle-table-live-count tbl))
        (values obj fin t)))))

(defun %handle-table-clear (tbl)
  (declare (type handle-table tbl))
  (let ((objs (handle-table-objects tbl))
        (fins (handle-table-finalizers tbl))
        (limit (handle-table-next-slot tbl)))
    (declare (type fixnum limit))
    (dotimes (i limit)
      (setf (svref objs i) nil
            (svref fins i) nil))
    (setf (handle-table-free-list tbl) nil
          (handle-table-next-slot tbl) 0
          (handle-table-live-count tbl) 0)))

(defstruct (state-core (:constructor %make-state-core))
  (id 0 :type (unsigned-byte 32))
  (main-ptr (cffi:null-pointer))
  (open-p t :type boolean)
  (handles (%make-handle-table) :type handle-table)
  (metatables (make-hash-table :test #'equal) :type hash-table)
  (trampoline nil)
  (wrap-fn-ref +lua-noref+ :type fixnum)
  (msgh-ref +lua-noref+ :type fixnum)
  (get-helper-ref +lua-noref+ :type fixnum)
  (set-helper-ref +lua-noref+ :type fixnum)
  (len-helper-ref +lua-noref+ :type fixnum)
  (eq-helper-ref +lua-noref+ :type fixnum)
  (lt-helper-ref +lua-noref+ :type fixnum)
  (next-helper-ref +lua-noref+ :type fixnum)
  (gc-helper-ref +lua-noref+ :type fixnum))

(defstruct (lua-state (:constructor %make-lua-state))
  (ptr (cffi:null-pointer))
  (core nil :type (or null state-core)))

(defvar *next-state-id* 0)
(defvar *state-registry* (make-hash-table :test #'eql))
#+sb-thread
(defvar *state-registry-lock* (sb-thread:make-mutex :name "lisptex-lua-state-registry"))

(defmacro %with-state-registry-lock (&body body)
  #+sb-thread `(sb-thread:with-mutex (*state-registry-lock*) ,@body)
  #-sb-thread `(progn ,@body))

(defun %alloc-state-id ()
  (%with-state-registry-lock
    (let ((id (logand #xFFFFFFFF (incf *next-state-id*))))
      (if (zerop id)
          (setf *next-state-id* 1)
          id))))

(defun %register-state (state)
  (declare (type lua-state state))
  (%with-state-registry-lock
    (setf (gethash (cffi:pointer-address (lua-state-ptr state)) *state-registry*)
          state)))

(defun %unregister-state (ptr)
  (%with-state-registry-lock
    (remhash (cffi:pointer-address ptr) *state-registry*)))

(sb-ext:defglobal **last-resolved-state** nil)

(defun %find-lua-state (raw-ptr)
  (let ((found (%with-state-registry-lock
                 (gethash (cffi:pointer-address raw-ptr) *state-registry*))))
    (when found
      (return-from %find-lua-state found))
    (%lua-rawgeti raw-ptr +lua-registryindex+ +lua-ridx-mainthread+)
    (let ((main-ptr (%lua-tothread raw-ptr -1)))
      (%lua-pop raw-ptr 1)
      (when (not (cffi:null-pointer-p main-ptr))
        (let ((main-state (%with-state-registry-lock
                            (gethash (cffi:pointer-address main-ptr) *state-registry*))))
          (when main-state
            (%make-lua-state :ptr raw-ptr :core (lua-state-core main-state))))))))

(defun %resolve-lua-state (raw-ptr)
  (let ((last **last-resolved-state**))
    (if (and (lua-state-p last)
             (cffi:pointer-eq raw-ptr (lua-state-ptr last))
             (state-core-open-p (lua-state-core last)))
        last
        (let ((state (%find-lua-state raw-ptr)))
          (when state (setf **last-resolved-state** state))
          state))))

(declaim (inline %state-ptr))
(defun %state-ptr (state)
  (declare (type lua-state state))
  (let ((core (lua-state-core state)))
    (unless (and core (state-core-open-p core))
      (error 'lua-state-closed-error
             :state state
             :message "Attempt to use a closed Lua state"))
    (lua-state-ptr state)))

(defun lua-state-open-p (state)
  (and (lua-state-p state)
       (let ((core (lua-state-core state)))
         (and core (state-core-open-p core)))))

(defun lua-handle-count (state)
  (declare (type lua-state state))
  (%state-ptr state)
  (handle-table-live-count (state-core-handles (lua-state-core state))))

(defun lua-version (state)
  (let* ((l (%state-ptr state))
         (vptr (%lua-version l)))
    (if (cffi:null-pointer-p vptr)
        0.0d0
        (cffi:mem-ref vptr 'lua-number))))

(cffi:defcallback %lua-panic-handler :int ((l lua-state-ptr))
  (handler-case
      (let ((msg (if (= (%lua-type l -1) +lua-tstring+)
                     (%report-text (%read-lua-bytes-raw l -1))
                     "(non-string panic object)")))
        (format *error-output* "~&lisptex.lua PANIC (unprotected Lua error): ~A~%" msg)
        (finish-output *error-output*))
    (serious-condition () nil))
  0)

(cffi:defcallback %lua-traceback-cb :int ((l lua-state-ptr))
  ;; Runs inside Lua's pcall message handler; only calls luaL_traceback (never throws e).
  (let ((completed nil))
    (block tb-exit
      (unwind-protect
          (handler-case
              (let* ((tp (%lua-type l 1))
                     (msg-ptr (if (= tp +lua-tstring+)
                                  (%lua-tolstring l 1 (cffi:null-pointer))
                                  (cffi:null-pointer))))
                (%lual-traceback l l msg-ptr 2)
                (setf completed t)
                (return-from tb-exit 1))
            (serious-condition ()
              (%lua-pushstring l "(traceback unavailable)")
              (setf completed t)
              (return-from tb-exit 1)))
        (unless completed
          (handler-case (%lua-pushstring l "(traceback interrupted)")
            (serious-condition () nil))
          (return-from tb-exit 1))))))

(cffi:defcallback %lua-userdata-gc-cb :int ((l lua-state-ptr))
  ;; Never calls throwing Lua C APIs; releases Lisp handle and runs optional finalizer safely.
  (let ((completed nil))
    (block gc-exit
      (unwind-protect
          (handler-case
              (let ((ud (%lua-touserdata l 1)))
                (unless (cffi:null-pointer-p ud)
                  (let ((magic (cffi:mem-ref ud :uint32 +ud-off-magic+)))
                    (when (= magic +ud-magic+)
                      (let ((state-id (cffi:mem-ref ud :uint32 +ud-off-state-id+))
                            (handle-id (cffi:mem-ref ud :int32 +ud-off-handle-id+))
                            (generation (cffi:mem-ref ud :uint32 +ud-off-generation+)))
                        (when (>= handle-id 0)
                          (setf (cffi:mem-ref ud :int32 +ud-off-handle-id+) -1)
                          (let ((state (%resolve-lua-state l)))
                            (when state
                              (let ((core (lua-state-core state)))
                                (when (= (state-core-id core) state-id)
                                  (multiple-value-bind (obj fin freed-p)
                                      (%handle-free (state-core-handles core) handle-id generation)
                                    (when (and freed-p fin)
                                      (handler-case (funcall fin obj)
                                        (serious-condition () nil)))))))))))))
                (setf completed t)
                (return-from gc-exit 0))
            (serious-condition ()
              (setf completed t)
              (return-from gc-exit 0)))
        (unless completed
          (return-from gc-exit 0))))))

(cffi:defcfun ("luaopen_base" %luaopen-base) :int (l lua-state-ptr))

(defun %load-internal-chunk (l source name)
  (declare (type string source name))
  (let ((octets (lua-octets source)))
    (cffi:with-pointer-to-vector-data (ptr octets)
      (let ((status (%with-c-string (chunk name)
                      (%lual-loadbufferx l ptr (length octets) chunk (cffi:null-pointer)))))
        (unless (= status +lua-ok+)
          (let ((err (%report-text (%read-lua-bytes-raw l -1))))
            (%lua-pop l 1)
            (error "Internal Lua helper compilation failed (~A): ~A" name err)))))))

(defun %init-base-primitives-table (l open-libs)
  (if open-libs
      (progn
        (%lua-rawgeti l +lua-registryindex+ +lua-ridx-globals+)
        t)
      ;; Temporarily swap _G so luaopen_base populates a private table without polluting _G.
      (progn
        (%lua-rawgeti l +lua-registryindex+ +lua-ridx-globals+)
        (%lua-createtable l 0 32)
        (%lua-pushvalue l -1)
        (%lua-rawseti l +lua-registryindex+ +lua-ridx-globals+)
        (%lua-pushcclosure l (cffi:foreign-symbol-pointer "luaopen_base") 0)
        (let ((st (%lua-pcall l 0 1 0)))
          (when (= st +lua-ok+)
            (%lua-pop l 1)))
        ;; Stack: [orig_G, base_tbl]. Restore orig_G into LUA_RIDX_GLOBALS.
        (%lua-pushvalue l -2)
        (%lua-rawseti l +lua-registryindex+ +lua-ridx-globals+)
        (%lua-rotate l -2 1)
        (%lua-pop l 1)
        t)))

(defparameter *internal-helpers-lua*
  "local base, c_tb = ...
local err_fn = base.error
local next_fn = base.next
local pcall_fn = base.pcall
local tostring_fn = base.tostring
local type_fn = base.type
local cg_fn = base.collectgarbage

local function check(ok, ...)
  if ok then
    return ...
  end
  err_fn((...), 3)
end

-- Used only where there is no trampoline. Calling pass keeps check from being a tail call, which would take the frame of the library
-- function, and with it its name, out of tracebacks.
local function pass(...) return ... end

local function wrap_fn(raw_c_closure)
  return function(...)
    return pass(check(raw_c_closure(...)))
  end
end

local function msgh(err)
  local msg
  if type_fn(err) == 'string' then
    msg = err
  else
    local ok, s = pcall_fn(tostring_fn, err)
    if ok and type_fn(s) == 'string' then
      msg = s
    else
      msg = '(error object is a ' .. type_fn(err) .. ' value)'
    end
  end
  local tb = c_tb(msg)
  return { err, msg, tb }
end

local function safe_get(t, k) return t[k] end
local function safe_set(t, k, v) t[k] = v end
local function safe_len(t) return #t end
local function safe_eq(a, b) return a == b end
local function safe_lt(a, b) return a < b end
local function safe_next(t, k) return next_fn(t, k) end
local function safe_gc(what, data) return cg_fn(what, data) end

return wrap_fn, msgh, safe_get, safe_set, safe_len, safe_eq, safe_lt, safe_next, safe_gc
")

(defun %install-internal-helpers (state open-libs)
  (let* ((l (lua-state-ptr state))
         (core (lua-state-core state)))
    ;; Register internal callback-handle metatable with __gc.
    (%lual-newmetatable l *callback-handle-mt-name*)
    (%lua-pushstring l "__gc")
    (%lua-pushcclosure l (cffi:callback %lua-userdata-gc-cb) 0)
    (%lua-rawset l -3)
    (%lua-pop l 1)

    ;; Compile & execute internal helpers chunk.
    (%load-internal-chunk l *internal-helpers-lua* "=(lisptex-helpers)")
    (%init-base-primitives-table l open-libs)
    (%lua-pushcclosure l (cffi:callback %lua-traceback-cb) 0)
    (let ((status (%lua-pcall l 2 9 0)))
      (unless (= status +lua-ok+)
        (let ((err (%report-text (%read-lua-bytes-raw l -1))))
          (%lua-pop l 1)
          (error "Failed to initialize internal Lua helpers: ~A" err))))
    ;; Pop in reverse order into registry refs.
    (setf (state-core-gc-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-next-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-lt-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-eq-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-len-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-set-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-get-helper-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-msgh-ref core) (%lual-ref l +lua-registryindex+)
          (state-core-wrap-fn-ref core) (%lual-ref l +lua-registryindex+))
    state))

(defun make-lua-state (&key (open-libs t))
  (%ensure-liblua-loaded)
  (let ((l (%lual-newstate)))
    (when (cffi:null-pointer-p l)
      (error 'lua-memory-error :message "luaL_newstate returned NULL"))
    (let* ((core (%make-state-core :id (%alloc-state-id)
                                   :main-ptr l
                                   :open-p t))
           (state (%make-lua-state :ptr l :core core))
           (success nil))
      (unwind-protect
          (progn
            (%lua-atpanic l (cffi:callback %lua-panic-handler))
            (let ((ver (lua-version state)))
              (unless (= (truncate ver) +lua-version-num+)
                (error "Expected Lua 5.3 (version ~D), got ~A" +lua-version-num+ ver)))
            (%register-state state)
            (when open-libs
              (%lual-openlibs l))
            (%install-internal-helpers state open-libs)
            (setf success t)
            state)
        (unless success
          (close-lua-state state))))))

(defun close-lua-state (state)
  (declare (type lua-state state))
  (let ((core (lua-state-core state)))
    (when (and core (state-core-open-p core))
      (let ((main-ptr (state-core-main-ptr core)))
        (unwind-protect
            ;; Call lua_close while state is still registered so __gc callbacks resolve cleanly.
            (%with-lua-float-modes (%lua-close main-ptr))
          (setf (state-core-open-p core) nil
                **last-resolved-state** nil)
          (%unregister-state main-ptr)
          (%handle-table-clear (state-core-handles core))
          (%free-trampoline (shiftf (state-core-trampoline core) nil))
          (clrhash (state-core-metatables core))))))
  (values))

(defmacro with-lua-state ((var &key (open-libs t)) &body body)
  `(let ((,var (make-lua-state :open-libs ,open-libs)))
     (unwind-protect
         (progn ,@body)
       (close-lua-state ,var))))

(defun lua-gc (state what &optional (data 0))
  (declare (type lua-state state)
           (type fixnum what data))
  (let ((l (%state-ptr state)))
    (cond
      ;; Run collect/step through protected collectgarbage helper so __gc errors never longjmp into Lisp.
      ((or (= what +lua-gccollect+) (= what +lua-gcstep+))
       (let ((core (lua-state-core state)))
         (%lua-rawgeti l +lua-registryindex+ (state-core-gc-helper-ref core))
         (%lua-pushstring l (if (= what +lua-gccollect+) "collect" "step"))
         (%lua-pushinteger l data)
         (let ((status (%lua-pcall l 2 1 0)))
           (unless (= status +lua-ok+)
             (let ((msg (if (= (%lua-type l -1) +lua-tstring+)
                            (%report-text (%read-lua-bytes-raw l -1))
                            "Error during Lua GC")))
               (%lua-pop l 1)
               (error 'lua-gc-error :state state :status status :message msg)))
           (let ((res (if (= (%lua-type l -1) +lua-tboolean+)
                          (if (zerop (%lua-toboolean l -1)) 0 1)
                          0)))
             (%lua-pop l 1)
             res))))
      (t
       (%lua-gc l what data)))))

(defun lua-collect-garbage (state)
  (lua-gc state +lua-gccollect+ 0))

(defun %push-managed-ud (state object mt-name &optional finalizer)
  (declare (type lua-state state)
           (type string mt-name))
  (let* ((l (%state-ptr state))
         (core (lua-state-core state))
         (ud (%lua-newuserdata l +ud-size+)))
    (multiple-value-bind (handle-id generation)
        (%handle-alloc (state-core-handles core) object finalizer)
      (setf (cffi:mem-ref ud :uint32 +ud-off-magic+) +ud-magic+
            (cffi:mem-ref ud :uint32 +ud-off-state-id+) (state-core-id core)
            (cffi:mem-ref ud :int32 +ud-off-handle-id+) handle-id
            (cffi:mem-ref ud :uint32 +ud-off-generation+) generation)
      (%lual-setmetatable l mt-name)
      (values))))

(defun %read-managed-ud-ptr (state ud)
  (declare (type lua-state state))
  (when (cffi:null-pointer-p ud)
    (return-from %read-managed-ud-ptr (values nil nil)))
  (let ((magic (cffi:mem-ref ud :uint32 +ud-off-magic+)))
    (unless (= magic +ud-magic+)
      (return-from %read-managed-ud-ptr (values nil nil)))
    (let ((core (lua-state-core state))
          (state-id (cffi:mem-ref ud :uint32 +ud-off-state-id+))
          (handle-id (cffi:mem-ref ud :int32 +ud-off-handle-id+))
          (generation (cffi:mem-ref ud :uint32 +ud-off-generation+)))
      (unless (and (= state-id (state-core-id core))
                   (>= handle-id 0))
        (return-from %read-managed-ud-ptr (values nil nil)))
      (%handle-get (state-core-handles core) handle-id generation))))

