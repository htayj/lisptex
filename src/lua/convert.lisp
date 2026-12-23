(in-package #:lisptex.lua)

(defun %lua-push-lisp-inner (state value visited refs)
  (declare (type lua-state state))
  (cond
    ((or (null value) (eq value :nil))
     (lua-push-nil state))
    ((or (eq value t) (eq value :true))
     (lua-push-boolean state t))
    ((eq value :false)
     (lua-push-boolean state nil))
    ((integerp value)
     (lua-push-integer state value))
    ((realp value)
     (lua-push-number state value))
    ((stringp value)
     (lua-push-string state value))
    ((%octet-vector-p value)
     (lua-push-bytes state value))
    ((lua-ref-p value)
     (lua-push-ref state value))
    ((functionp value)
     (lua-push-lisp-function state value))
    ((cffi:pointerp value)
     (lua-push-lightuserdata state value))
    ((hash-table-p value)
     (unless (lua-check-stack state 4)
       (error 'lua-memory-error :state state :message "Lua stack overflow pushing hash-table"))
     (let ((existing (and visited (gethash value visited))))
       (if existing
           (lua-push-ref state existing)
           (let ((vis (or visited (make-hash-table :test #'eq))))
             (lua-create-table state 0 (hash-table-count value))
             (lua-push-value state -1)
             (let ((ref (lua-ref state)))
               (setf (gethash value vis) ref)
               (push ref (car refs)))
             (maphash (lambda (k v)
                        (when (or (null k) (eq k :nil))
                          (error 'lua-argument-error
                                 :state state
                                 :message "Lua table keys cannot be nil"))
                        (%lua-push-lisp-inner state k vis refs)
                        (%lua-push-lisp-inner state v vis refs)
                        (lua-raw-set state -3))
                      value)))))
    ((vectorp value)
     (unless (lua-check-stack state 4)
       (error 'lua-memory-error :state state :message "Lua stack overflow pushing vector"))
     (let ((existing (and visited (gethash value visited))))
       (if existing
           (lua-push-ref state existing)
           (let ((vis (or visited (make-hash-table :test #'eq)))
                 (len (length value)))
             (declare (type fixnum len))
             (lua-create-table state len 0)
             (lua-push-value state -1)
             (let ((ref (lua-ref state)))
               (setf (gethash value vis) ref)
               (push ref (car refs)))
             (dotimes (i len)
               (%lua-push-lisp-inner state (aref value i) vis refs)
               (lua-raw-set-i state -2 (1+ i)))))))
    ((consp value)
     (unless (lua-check-stack state 4)
       (error 'lua-memory-error :state state :message "Lua stack overflow pushing list"))
     (let ((vis (or visited (make-hash-table :test #'eq)))
           (len (length value)))
       (declare (type fixnum len))
       (lua-create-table state len 0)
       (loop for elem in value
             for idx fixnum from 1
             do (%lua-push-lisp-inner state elem vis refs)
                (lua-raw-set-i state -2 idx))))
    (t
     (error 'lua-argument-error
            :state state
            :message (format nil "Cannot convert Lisp object of type ~S to Lua value"
                             (type-of value))))))

(defun lua-push-lisp (state value)
  (declare (type lua-state state))
  (let ((refs (list nil))
        (top (lua-get-top state))
        (ok nil))
    (unwind-protect
        (progn
          (%lua-push-lisp-inner state value nil refs)
          (setf ok t)
          (values))
      (dolist (r (car refs))
        (when (lua-state-open-p state)
          (lua-unref state r)))
      (unless ok
        (when (lua-state-open-p state)
          (lua-set-top state top))))))

(defun %lua-to-lisp-inner (state idx visited wrap-opaque strings)
  (declare (type lua-state state)
           (type fixnum idx))
  (let* ((l (%state-ptr state))
         (abs-idx (%lua-absindex l idx))
         (tp (%lua-type l abs-idx)))
    (declare (type fixnum abs-idx tp))
    (ecase tp
      ((#.+lua-tnone+ #.+lua-tnil+) nil)
      (#.+lua-tboolean+
       (if (zerop (%lua-toboolean l abs-idx)) :false t))
      (#.+lua-tnumber+
       (if (not (zerop (%lua-isinteger l abs-idx)))
           (%lua-tointegerx l abs-idx (cffi:null-pointer))
           (%lua-tonumberx l abs-idx (cffi:null-pointer))))
      (#.+lua-tstring+
       (%convert-octets (%read-lua-bytes-raw l abs-idx) strings))
      (#.+lua-ttable+
       (let* ((ptr-addr (cffi:pointer-address (%lua-topointer l abs-idx)))
              (existing (and visited (gethash ptr-addr visited))))
         (if existing
             existing
             (let ((ht (make-lua-table))
                   (vis (or visited (make-hash-table :test #'eql))))
               (setf (gethash ptr-addr vis) ht)
               (unless (lua-check-stack state 4)
                 (error 'lua-memory-error :state state :message "Lua stack overflow reading table"))
               (%lua-pushnil l)
               (let ((top-before-next (1- (%lua-gettop l))))
                 (unwind-protect
                     (loop while (lua-next state abs-idx)
                           do (let* ((k (%lua-to-lisp-inner state -2 vis wrap-opaque strings))
                                     (v (%lua-to-lisp-inner state -1 vis wrap-opaque strings)))
                                (setf (gethash k ht) v)
                                (%lua-pop l 1)))
                   (%lua-settop l top-before-next)))
               ht))))
      (#.+lua-tuserdata+
       (let ((ud (%lua-touserdata l abs-idx)))
         (multiple-value-bind (obj valid-p)
             (%read-managed-ud-ptr state ud)
           (cond
             (valid-p obj)
             (wrap-opaque
              (%lua-pushvalue l abs-idx)
              (lua-ref state))
             (t ud)))))
      (#.+lua-tlightuserdata+
       (%lua-touserdata l abs-idx))
      ((#.+lua-tfunction+ #.+lua-tthread+)
       (if wrap-opaque
           (progn
             (%lua-pushvalue l abs-idx)
             (lua-ref state))
           (%lua-topointer l abs-idx))))))

(defun lua-to-lisp (state idx &key wrap-opaque (strings :octets))
  "Convert the value at IDX. Lua strings become octet vectors; STRINGS :UTF-8 or :LATIN-1 decodes
them instead, signalling LUA-ARGUMENT-ERROR on invalid UTF-8."
  (declare (type lua-state state)
           (type fixnum idx))
  (%lua-to-lisp-inner state idx nil wrap-opaque strings))

(defun lua-wrap-lisp-function (fn &key pass-state (strings :octets))
  (declare (type function fn))
  (lambda (state)
    (declare (type lua-state state))
    (let* ((nargs (lua-get-top state))
           (args (loop for i fixnum from 1 to nargs
                       collect (lua-to-lisp state i :strings strings)))
           (results (multiple-value-list
                     (if pass-state
                         (apply fn state args)
                         (apply fn args))))
           (nres (length results)))
      (declare (type fixnum nargs nres))
      (when (plusp nres)
        (unless (lua-check-stack state nres)
          (error 'lua-memory-error :state state :message "Lua stack overflow pushing return values"))
        (dolist (r results)
          (lua-push-lisp state r)))
      nres)))

(defun lua-push-lisp-function (state fn &key pass-state (strings :octets))
  (declare (type lua-state state)
           (type function fn))
  (lua-push-function state (lua-wrap-lisp-function fn :pass-state pass-state :strings strings)))

(setf *push-error-object-fn* #'lua-push-lisp)
