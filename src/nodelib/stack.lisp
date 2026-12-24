(in-package :lisptex.nodelib)

(cffi:defcfun ("lua_newuserdata" %new-userdata) :pointer (state :pointer) (size :size))
(cffi:defcfun ("lua_touserdata" %to-userdata) :pointer (state :pointer) (index :int))
(cffi:defcfun ("lua_tolstring" %to-string) :pointer (state :pointer) (index :int) (length :pointer))
(cffi:defcfun ("lua_getstack" %get-stack) :int (state :pointer) (level :int) (record :pointer))
(cffi:defcfun ("lua_getinfo" %get-info) :int (state :pointer) (what :string) (record :pointer))

;;; Functions

(cffi:defcfun ("lua_getupvalue" %get-upvalue) :string (state :pointer) (index :int) (n :int))
(cffi:defcfun ("lua_iscfunction" %c-function-p) :int (state :pointer) (index :int))

(defparameter *function-wrapper*
  "local error = error
local function results(ok, ...)
  if ok then return ... end
  error((...), 3)
end
local function pass(...) return ... end
return function(raw)
  return function(...)
    return pass(results(raw(...)))
  end
end"
  "RAW returns whether it succeeded, and its results or the error. The binding's own wrapper raises
the error in a tail call and so is gone from tracebacks; this one stays on the stack.")

(defun make-function-wrapper (state)
  "A registry reference to the wrapper for PUSH-LIBRARY-FUNCTION. The name of the chunk is the
binding's: the engine leaves frames of that name out of tracebacks."
  (lua:lua-load-string state *function-wrapper* :chunk-name "=(lisptex-helpers)")
  (lua:lua-pcall state 0 1)
  (lua:lua-raw-ref state))

(defun push-library-function (state wrapper function)
  "Push FUNCTION like LUA-PUSH-FUNCTION, but so that tracebacks name it if it raises an error."
  (lua:lua-push-function state function)
  (let ((pointer (lua:lua-state-ptr state)))
    (loop for n from 1
          do (unless (%get-upvalue pointer -1 n)
               (error "the binding's wrapper holds no C function"))
          until (= 1 (%c-function-p pointer -1))
          do (lua:lua-pop state 1)))
  (lua:lua-remove state -2)
  (lua:lua-push-raw-ref state wrapper)
  (lua:lua-insert state -2)
  (lua:lua-pcall state 1 1))

;;; Errors

(defun c-text (octets)
  "What a C string function sees of OCTETS, one character per octet."
  (let ((end (or (position 0 octets) (length octets))))
    (map 'string #'code-char (subseq octets 0 end))))

(defun raise (control &rest arguments)
  "Raise a Lua error as luaL_error does: the position is that of the calling Lua code. Characters
stand for octets."
  (let ((message (apply #'format nil control arguments)))
    (lua:lua-raise (map '(simple-array (unsigned-byte 8) (*)) #'char-code message))))

(defun type-name (state index)
  "luaL_typename."
  (if (lua:lua-none-p state index) "no value" (lua:lua-type-name state index)))

(defun fatal-error (library tag control &rest arguments)
  "LuaTeX's formatted_error"
  (call-hook library :fatal-error tag (apply #'format nil control arguments))
  (raise "~a: ~?" tag control arguments))

(defun global-function-name (state)
  "luaL_argerror's name for the function on the stack top, found in package.loaded. Pops it."
  (lua:lua-get-field state lua:+lua-registryindex+ "_LOADED")
  (let ((name nil) (loaded (lua:lua-get-top state)))
    (lua:lua-push-nil state)
    (loop while (lua:lua-next state loaded)
          do (when (and (null name) (lua:lua-table-p state -1) (lua:lua-string-p state -2))
               (let ((library (lua:lua-to-bytes state -2)))
                 (lua:lua-push-nil state)
                 (loop while (lua:lua-next state -2)
                       do (when (and (null name) (lua:lua-string-p state -2)
                                     (lua:lua-raw-equal-p state -1 (1- loaded)))
                            (setf name (format nil "~a.~a" (c-text library)
                                               (c-text (lua:lua-to-bytes state -2)))))
                          (lua:lua-pop state 1))))
             (lua:lua-pop state 1))
    (lua:lua-pop state 2)
    (cond ((null name) nil)
          ((eql 0 (search "_G." name)) (subseq name 3))
          (t name))))

(defun caller-name (state)
  "How the running library function was called, and whether as a method. Level 1 is the binding's
wrapper around the function."
  (let ((pointer (lua:lua-state-ptr state)))
    (or (cffi:with-foreign-object (record :uint8 512)
          (unless (zerop (%get-stack pointer 1 record))
            (%get-info pointer "nf" record)
            (let ((name (cffi:mem-ref record :pointer 8)))
              (cond ((cffi:null-pointer-p name) (global-function-name state))
                    (t (lua:lua-pop state 1)
                       (return-from caller-name
                         (values (cffi:foreign-string-to-lisp name :encoding :latin-1)
                                 (equal "method" (cffi:foreign-string-to-lisp
                                                  (cffi:mem-ref record :pointer 16))))))))))
        "?")))

(defun argument-error (state index message)
  "luaL_argerror"
  (multiple-value-bind (name method-p) (caller-name state)
    (when method-p
      (decf index)
      (when (zerop index) (raise "calling '~a' on bad self (~a)" name message)))
    (raise "bad argument #~d to '~a' (~a)" index name message)))

(defun type-error-name (state index)
  (cond ((and (> (lua:lua-type-code state index) lua:+lua-tnil+)
              (lua:lua-get-metatable state index))
         (lua:lua-push-string state "__name")
         (lua:lua-raw-get state -2)
         (prog1 (if (lua:lua-string-p state -1)
                    (c-text (lua:lua-to-bytes state -1))
                    (type-name state index))
           (lua:lua-pop state 2)))
        (t (type-name state index))))

(defun expected-number (state index)
  (argument-error state index
                  (format nil "number expected, got ~a" (type-error-name state index))))

;;; Reading arguments

(declaim (inline wrap-halfword wrap-quarterword))
(defun wrap-halfword (integer)
  (declare (type (signed-byte 64) integer))
  (the halfword (- (logand (+ integer #x80000000) #xFFFFFFFF) #x80000000)))
(defun wrap-quarterword (integer)
  (declare (type (signed-byte 64) integer))
  (logand integer #xFFFF))

(declaim (ftype (function (t t) (values halfword &optional)) to-halfword to-rounded))
(defun to-halfword (state index)
  "(halfword) lua_tointeger"
  (wrap-halfword (values (lua:lua-to-integer state index))))

(defun to-quarterword (state index)
  (wrap-quarterword (values (lua:lua-to-integer state index))))

(defun truncate-to-int (number)
  "A C conversion of a double to int, as x86 does it."
  (declare (type double-float number))
  (if (or (sb-ext:float-nan-p number) (sb-ext:float-infinity-p number)
          (not (< -2147483649d0 number 2147483648d0)))
      (- (ash 1 31))
      (values (truncate number))))

(defun to-rounded (state index)
  "lua_roundnumber"
  (let ((number (values (lua:lua-to-number state index))))
    (declare (type double-float number))
    (if (or (sb-ext:float-nan-p number) (sb-ext:float-infinity-p number)
            (> (abs number) 1d18))
        (- (ash 1 31))
        (truncate-to-int (float (floor (+ number 0.5d0)) 1d0)))))

(defun to-single (state index)
  (let ((number (values (lua:lua-to-number state index))))
    (sb-int:with-float-traps-masked (:overflow :invalid :inexact :underflow)
      (coerce number 'single-float))))

(defun number-p (state index) (lua:lua-number-p state index))
(defun string-p (state index) (lua:lua-string-p state index))
(defun top (state) (lua:lua-get-top state))

(defun octets-argument (state index)
  "lua_tostring: the octets of a string or a number, else NIL. Converts a number in place."
  (when (or (string-p state index) (number-p state index))
    (cffi:with-foreign-object (length :size)
      (let* ((pointer (%to-string (lua:lua-state-ptr state) index length))
             (size (cffi:mem-ref length :size))
             (octets (make-array size :element-type '(unsigned-byte 8))))
        (dotimes (i size octets)
          (setf (aref octets i) (cffi:mem-aref pointer :uint8 i)))))))

(defun check-integer (state index)
  "luaL_checkinteger"
  (multiple-value-bind (integer valid) (lua:lua-to-integer state index)
    (cond (valid integer)
          ((or (number-p state index)
               (and (string-p state index) (nth-value 1 (lua:lua-to-number state index))))
           (argument-error state index "number has no integer representation"))
          (t (expected-number state index)))))

(defun check-number (state index)
  (multiple-value-bind (number valid) (lua:lua-to-number state index)
    (if valid number (expected-number state index))))

(defun optional-integer (state index default)
  (if (lua:lua-none-or-nil-p state index) default (check-integer state index)))

(defun optional-number (state index default)
  (if (lua:lua-none-or-nil-p state index) default (check-number state index)))

;;; Names LuaTeX compares as interned keys

(defstruct (key-entry (:constructor make-key-entry (octets key)))
  (octets nil :type (simple-array (unsigned-byte 8) (*)))
  (key nil :type symbol))

(defconstant +key-buckets+ 1024)
(declaim (type simple-vector *keys*))
(defvar *keys* (make-array +key-buckets+ :initial-element '()))

(declaim (inline mix-key))
(defun mix-key (hash octet)
  (declare (type (unsigned-byte 32) hash) (type (unsigned-byte 8) octet))
  (logand #xFFFFFFFF (* (logxor hash octet) 16777619)))

(defun define-key (name)
  "The keyword for NAME, which TO-KEY will recognize."
  (let* ((octets (map '(simple-array (unsigned-byte 8) (*)) #'char-code name))
         (hash 2166136261)
         (key (intern (string-upcase (substitute #\- #\_ name)) :keyword)))
    (loop for octet across octets do (setf hash (mix-key hash octet)))
    (pushnew (make-key-entry octets key) (svref *keys* (mod hash +key-buckets+))
             :test #'equalp :key #'key-entry-octets)
    key))

(mapc #'define-key '("id" "subtype" "next" "prev" "attr" "list" "head"))

(defun to-key (state index)
  "The keyword of the string at INDEX, :UNKNOWN for other strings, NIL for other types."
  (declare (optimize speed))
  (if (not (string-p state index))
      nil
      (cffi:with-foreign-object (length :size)
        (let* ((pointer (%to-string (lua:lua-state-ptr state) index length))
               (size (cffi:mem-ref length :size))
               (hash 2166136261))
          (declare (type (unsigned-byte 32) hash) (type (unsigned-byte 62) size))
          (if (> size 32)
              :unknown
              (progn
                (dotimes (i size)
                  (setf hash (mix-key hash (cffi:mem-aref pointer :uint8 i))))
                (dolist (entry (svref *keys* (mod hash +key-buckets+)) :unknown)
                  (let ((octets (key-entry-octets entry)))
                    (when (and (= (length octets) size)
                               (dotimes (i size t)
                                 (unless (= (aref octets i) (cffi:mem-aref pointer :uint8 i))
                                   (return nil))))
                      (return (key-entry-key entry)))))))))))

;;; Nodes on the stack

(defun push-integer (state integer) (lua:lua-push-integer state integer))
(defun push-boolean (state value) (lua:lua-push-boolean state (and value t)))
(defun push-nil (state) (lua:lua-push-nil state))

(defun push-userdata (library state number)
  "New userdata for the node NUMBER. LuaTeX makes a new object every time too."
  (declare (type halfword number))
  (setf (cffi:mem-ref (%new-userdata (lua:lua-state-ptr state) 4) :int32) number)
  (lua:lua-push-raw-ref state (library-metatable-ref library))
  (lua:lua-set-metatable state -2))

(defun push-node (library state node)
  "Push NODE as userdata, or nil."
  (if node (push-userdata library state (node-number library node)) (push-nil state)))

(defun push-direct (library state node)
  "Push the number of NODE, or nil."
  (if node (push-integer state (node-number library node)) (push-nil state)))

(defun push-link (library state node api)
  (if (eq api :direct) (push-direct library state node) (push-node library state node)))

(defun userdata-number (state index)
  "The number in the userdata at INDEX, or NIL if there is no userdata."
  (and (lua:lua-userdata-p state index)
       (let ((pointer (%to-userdata (lua:lua-state-ptr state) index)))
         (and (not (cffi:null-pointer-p pointer)) (cffi:mem-ref pointer :int32)))))

(defun userdata-node-p (library state index)
  (and (lua:lua-userdata-p state index)
       (lua:lua-get-metatable state index)
       (progn
         (lua:lua-push-raw-ref state (library-metatable-ref library))
         (prog1 (lua:lua-raw-equal-p state -1 -2) (lua:lua-pop state 2)))))

(defun userdata-node (library state index)
  "The node at INDEX, or NIL if the value there is not a node."
  (and (userdata-node-p library state index)
       (numbered-node library (userdata-number state index))))

(defun check-node (library state index)
  "check_isnode"
  (or (userdata-node library state index)
      (fatal-error library "node lib" "lua <node> expected, not an object with type ~a" (type-name state index))))

(defun direct-node (library state index)
  (numbered-node library (to-halfword state index)))

(defun node-argument (library state index)
  "The node a function got as userdata or as a number, or NIL."
  (if (number-p state index)
      (direct-node library state index)
      (userdata-node library state index)))

(defun link-argument (library state index api)
  "The node a field is set to: nodelib_getlist or nodelib_popdirect."
  (cond ((eq api :direct) (direct-node library state index))
        ((lua:lua-userdata-p state index) (check-node library state index))))

;;; Links. NIL is LuaTeX's null, which is also the number of a real glue_spec node: code that
;;; follows or sets links of null reaches that node.

(declaim (inline or-null-node))
(defun or-null-node (library node) (or node (library-null-node library)))

(defun (setf next-of) (value library node)
  (setf (node-next (or-null-node library node)) value))
(defun (setf prev-of) (value library node)
  (setf (node-prev (or-null-node library node)) value))
(defun next-of (library node) (node-next (or-null-node library node)))
(defun prev-of (library node) (node-prev (or-null-node library node)))

(defun try-couple (library a b)
  (if b (couple-nodes (or-null-node library a) b) (setf (next-of library a) nil)))
