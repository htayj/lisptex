(in-package #:lisptex.lua)

(defun %split-colon-path (str)
  (when (and str (plusp (length str)))
    (loop with start = 0
          with len = (length str)
          for pos = (position #\: str :start start)
          collect (subseq str start (or pos len))
          while pos
          do (setf start (1+ pos)))))

(defun %discover-lua-library-directories ()
  (let ((dirs nil))
    (let ((env-lib (uiop:getenv "LISPTEX_LUA_LIB")))
      (when (and env-lib (plusp (length env-lib)))
        (cond
          ((uiop:directory-exists-p env-lib)
           (push (uiop:ensure-directory-pathname env-lib) dirs))
          ((uiop:file-exists-p env-lib)
           (push (uiop:pathname-directory-pathname (uiop:ensure-pathname env-lib)) dirs)))))
    (dolist (dir (%split-colon-path (uiop:getenv "LD_LIBRARY_PATH")))
      (when (plusp (length dir))
        (push (uiop:ensure-directory-pathname dir) dirs)))
    (dolist (bin (%split-colon-path (uiop:getenv "PATH")))
      (when (plusp (length bin))
        (let* ((bin-dir (uiop:ensure-directory-pathname bin))
               (lua-exe (merge-pathnames "lua" bin-dir)))
          (when (probe-file lua-exe)
            (let* ((parent (uiop:pathname-parent-directory-pathname bin-dir))
                   (lib-dir (uiop:subpathname* parent "lib/")))
              (when (and lib-dir (uiop:directory-exists-p lib-dir))
                (push lib-dir dirs)))))))
    (nreverse (remove-duplicates dirs :test #'equal))))

(eval-when (:load-toplevel :execute)
  (dolist (dir (%discover-lua-library-directories))
    (pushnew dir cffi:*foreign-library-directories* :test #'equal)))

(cffi:define-foreign-library liblua
  (:darwin (:or "liblua.5.3.dylib" "liblua5.3.dylib" "liblua.dylib"))
  (:unix (:or "liblua.so.5.3" "liblua5.3.so.0" "liblua5.3.so" "liblua.so"))
  (t (:default "liblua")))

(defun %ensure-liblua-loaded ()
  (unless (cffi:foreign-library-loaded-p 'liblua)
    (let ((env-lib (uiop:getenv "LISPTEX_LUA_LIB")))
      (if (and env-lib (plusp (length env-lib))
               (uiop:file-exists-p env-lib)
               (not (uiop:directory-exists-p env-lib)))
          (cffi:load-foreign-library env-lib)
          (progn
            (dolist (dir (%discover-lua-library-directories))
              (pushnew dir cffi:*foreign-library-directories* :test #'equal))
            (cffi:load-foreign-library 'liblua))))))

(eval-when (:load-toplevel :execute)
  (%ensure-liblua-loaded))

(defconstant +lua-version-num+ 503)
(defconstant +lua-multret+ -1)
(defconstant +lua-maxstack+ 1000000)
(defconstant +lua-registryindex+ (- (- +lua-maxstack+) 1000))
(defconstant +lua-ridx-mainthread+ 1)
(defconstant +lua-ridx-globals+ 2)

(defconstant +lua-ok+ 0)
(defconstant +lua-yield+ 1)
(defconstant +lua-errrun+ 2)
(defconstant +lua-errsyntax+ 3)
(defconstant +lua-errmem+ 4)
(defconstant +lua-errgcmm+ 5)
(defconstant +lua-errerr+ 6)
(defconstant +lua-errfile+ 7)

(defconstant +lua-tnone+ -1)
(defconstant +lua-tnil+ 0)
(defconstant +lua-tboolean+ 1)
(defconstant +lua-tlightuserdata+ 2)
(defconstant +lua-tnumber+ 3)
(defconstant +lua-tstring+ 4)
(defconstant +lua-ttable+ 5)
(defconstant +lua-tfunction+ 6)
(defconstant +lua-tuserdata+ 7)
(defconstant +lua-tthread+ 8)

(defconstant +lua-gcstop+ 0)
(defconstant +lua-gcrestart+ 1)
(defconstant +lua-gccollect+ 2)
(defconstant +lua-gccount+ 3)
(defconstant +lua-gccountb+ 4)
(defconstant +lua-gcstep+ 5)
(defconstant +lua-gcsetpause+ 6)
(defconstant +lua-gcsetstepmul+ 7)
(defconstant +lua-gcisrunning+ 9)

(defconstant +lua-noref+ -2)
(defconstant +lua-refnil+ -1)

(defconstant +lua-opeq+ 0)
(defconstant +lua-oplt+ 1)
(defconstant +lua-ople+ 2)

(declaim (inline %lua-upvalueindex))
(defun %lua-upvalueindex (i)
  (declare (type fixnum i))
  (- +lua-registryindex+ i))

(cffi:defctype lua-integer :int64)
(cffi:defctype lua-unsigned :uint64)
(cffi:defctype lua-number :double)
(cffi:defctype lua-kcontext :intptr)
(cffi:defctype lua-size-t :size)
(cffi:defctype lua-state-ptr :pointer)

;; State manipulation
(cffi:defcfun ("luaL_newstate" %lual-newstate) lua-state-ptr)
(cffi:defcfun ("lua_close" %lua-close) :void (l lua-state-ptr))
(cffi:defcfun ("lua_newthread" %lua-newthread) lua-state-ptr (l lua-state-ptr))
(cffi:defcfun ("lua_atpanic" %lua-atpanic) :pointer (l lua-state-ptr) (panicf :pointer))
(cffi:defcfun ("lua_version" %lua-version) :pointer (l lua-state-ptr))
(cffi:defcfun ("luaL_checkversion_" %lual-checkversion) :void
  (l lua-state-ptr) (ver lua-number) (sz lua-size-t))
(cffi:defcfun ("luaL_openlibs" %lual-openlibs) :void (l lua-state-ptr))
(cffi:defcfun ("lua_gc" %lua-gc) :int (l lua-state-ptr) (what :int) (data :int))

;; Basic stack manipulation
(cffi:defcfun ("lua_absindex" %lua-absindex) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_gettop" %lua-gettop) :int (l lua-state-ptr))
(cffi:defcfun ("lua_settop" %lua-settop) :void (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_pushvalue" %lua-pushvalue) :void (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_rotate" %lua-rotate) :void (l lua-state-ptr) (idx :int) (n :int))
(cffi:defcfun ("lua_copy" %lua-copy) :void (l lua-state-ptr) (fromidx :int) (toidx :int))
(cffi:defcfun ("lua_checkstack" %lua-checkstack) :int (l lua-state-ptr) (n :int))

;; Type inspection & access
(cffi:defcfun ("lua_type" %lua-type) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_typename" %lua-typename) :string (l lua-state-ptr) (tp :int))
(cffi:defcfun ("lua_isnumber" %lua-isnumber) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_isstring" %lua-isstring) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_iscfunction" %lua-iscfunction) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_isinteger" %lua-isinteger) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_isuserdata" %lua-isuserdata) :int (l lua-state-ptr) (idx :int))

(cffi:defcfun ("lua_tonumberx" %lua-tonumberx) lua-number
  (l lua-state-ptr) (idx :int) (isnum :pointer))
(cffi:defcfun ("lua_tointegerx" %lua-tointegerx) lua-integer
  (l lua-state-ptr) (idx :int) (isnum :pointer))
(cffi:defcfun ("lua_toboolean" %lua-toboolean) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_tolstring" %lua-tolstring) :pointer
  (l lua-state-ptr) (idx :int) (len :pointer))
(cffi:defcfun ("lua_rawlen" %lua-rawlen) lua-size-t (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_touserdata" %lua-touserdata) :pointer (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_tothread" %lua-tothread) lua-state-ptr (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_topointer" %lua-topointer) :pointer (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_rawequal" %lua-rawequal) :int (l lua-state-ptr) (idx1 :int) (idx2 :int))

;; Push functions
(cffi:defcfun ("lua_pushnil" %lua-pushnil) :void (l lua-state-ptr))
(cffi:defcfun ("lua_pushnumber" %lua-pushnumber) :void (l lua-state-ptr) (n lua-number))
(cffi:defcfun ("lua_pushinteger" %lua-pushinteger) :void (l lua-state-ptr) (n lua-integer))
(cffi:defcfun ("lua_pushlstring" %lua-pushlstring) :pointer
  (l lua-state-ptr) (s :pointer) (len lua-size-t))
(cffi:defcfun ("lua_pushstring" %lua-pushstring) :pointer
  (l lua-state-ptr) (s :string))
(cffi:defcfun ("lua_pushcclosure" %lua-pushcclosure) :void
  (l lua-state-ptr) (fn :pointer) (n :int))
(cffi:defcfun ("lua_pushboolean" %lua-pushboolean) :void (l lua-state-ptr) (b :int))
(cffi:defcfun ("lua_pushlightuserdata" %lua-pushlightuserdata) :void
  (l lua-state-ptr) (p :pointer))

;; Get / create / set functions
(cffi:defcfun ("lua_createtable" %lua-createtable) :void
  (l lua-state-ptr) (narr :int) (nrec :int))
(cffi:defcfun ("lua_newuserdata" %lua-newuserdata) :pointer
  (l lua-state-ptr) (sz lua-size-t))
(cffi:defcfun ("lua_getmetatable" %lua-getmetatable) :int (l lua-state-ptr) (objindex :int))
(cffi:defcfun ("lua_setmetatable" %lua-setmetatable) :int (l lua-state-ptr) (objindex :int))
(cffi:defcfun ("lua_getuservalue" %lua-getuservalue) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_setuservalue" %lua-setuservalue) :void (l lua-state-ptr) (idx :int))

(cffi:defcfun ("lua_rawget" %lua-rawget) :int (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_rawgeti" %lua-rawgeti) :int (l lua-state-ptr) (idx :int) (n lua-integer))
(cffi:defcfun ("lua_rawgetp" %lua-rawgetp) :int (l lua-state-ptr) (idx :int) (p :pointer))
(cffi:defcfun ("lua_rawset" %lua-rawset) :void (l lua-state-ptr) (idx :int))
(cffi:defcfun ("lua_rawseti" %lua-rawseti) :void (l lua-state-ptr) (idx :int) (n lua-integer))
(cffi:defcfun ("lua_rawsetp" %lua-rawsetp) :void (l lua-state-ptr) (idx :int) (p :pointer))
(cffi:defcfun ("lua_next" %lua-next) :int (l lua-state-ptr) (idx :int))

;; Loading & protected calling
(cffi:defcfun ("lua_pcallk" %lua-pcallk) :int
  (l lua-state-ptr) (nargs :int) (nresults :int) (errfunc :int)
  (ctx lua-kcontext) (k :pointer))
(cffi:defcfun ("luaL_loadbufferx" %lual-loadbufferx) :int
  (l lua-state-ptr) (buff :pointer) (sz lua-size-t) (name :pointer) (mode :pointer))
(cffi:defcfun ("luaL_loadfilex" %lual-loadfilex) :int
  (l lua-state-ptr) (filename :pointer) (mode :pointer))

;; Auxiliary library: registry refs, metatables, tracebacks
(cffi:defcfun ("luaL_ref" %lual-ref) :int (l lua-state-ptr) (tbl :int))
(cffi:defcfun ("luaL_unref" %lual-unref) :void (l lua-state-ptr) (tbl :int) (ref :int))
(cffi:defcfun ("luaL_newmetatable" %lual-newmetatable) :int (l lua-state-ptr) (tname :string))
(cffi:defcfun ("luaL_setmetatable" %lual-setmetatable) :void (l lua-state-ptr) (tname :string))
(cffi:defcfun ("luaL_testudata" %lual-testudata) :pointer
  (l lua-state-ptr) (ud :int) (tname :string))
(cffi:defcfun ("luaL_traceback" %lual-traceback) :void
  (l lua-state-ptr) (l1 lua-state-ptr) (msg :pointer) (level :int))
(cffi:defcfun ("luaL_getsubtable" %lual-getsubtable) :int
  (l lua-state-ptr) (idx :int) (fname :string))

;; Call frames, for the position luaL_error puts before a message
(cffi:defcfun ("lua_getstack" %lua-getstack) :int (l lua-state-ptr) (level :int) (record :pointer))
(cffi:defcfun ("lua_getinfo" %lua-getinfo) :int (l lua-state-ptr) (what :string) (record :pointer))
(defconstant +lua-debug-size+ 512)
(defconstant +lua-debug-source+ 32)
(defconstant +lua-debug-currentline+ 40)
(defconstant +lua-debug-short-src+ 56)

;; SBCL traps float exceptions that C code, and so Lua arithmetic such as 1/0, expects to be masked.
(defmacro %with-lua-float-modes (&body body)
  `(sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
     ,@body))

(defparameter *lisp-float-modes* (dpb 0 sb-vm:float-sticky-bits (sb-vm:floating-point-modes)))

(defmacro %with-lisp-float-modes (&body body)
  (let ((saved (gensym "SAVED")))
    `(let ((,saved (sb-vm:floating-point-modes)))
       (setf (sb-vm:floating-point-modes) *lisp-float-modes*)
       (unwind-protect (progn ,@body)
         (setf (sb-vm:floating-point-modes) ,saved)))))

(declaim (inline %lua-pop %lua-pcall))
(defun %lua-pop (l n)
  (declare (type fixnum n))
  (%lua-settop l (- (- n) 1)))

(defun %lua-pcall (l nargs nresults errfunc)
  (declare (type fixnum nargs nresults errfunc))
  (%with-lua-float-modes
    (%lua-pcallk l nargs nresults errfunc 0 (cffi:null-pointer))))
