(in-package :lisptex.fontlib)

;;; Access to Lua tables in C style. Loading a font calls these a few hundred times per character,
;;; so they go to the C library directly. None of the C functions used here can raise an error.

(cffi:defcfun ("lua_rawget" %raw-get) :int (state :pointer) (index :int))
(cffi:defcfun ("lua_rawset" %raw-set) :void (state :pointer) (index :int))
(cffi:defcfun ("lua_rawgeti" %raw-get-i) :int (state :pointer) (index :int) (n :int64))
(cffi:defcfun ("lua_rawseti" %raw-set-i) :void (state :pointer) (index :int) (n :int64))
(cffi:defcfun ("lua_rawlen" %raw-length) :size (state :pointer) (index :int))
(cffi:defcfun ("lua_next" %next) :int (state :pointer) (index :int))
(cffi:defcfun ("lua_type" %type) :int (state :pointer) (index :int))
(cffi:defcfun ("lua_settop" %set-top) :void (state :pointer) (index :int))
(cffi:defcfun ("lua_gettop" %get-top) :int (state :pointer))
(cffi:defcfun ("lua_pushnil" %push-nil) :void (state :pointer))
(cffi:defcfun ("lua_pushvalue" %push-value) :void (state :pointer) (index :int))
(cffi:defcfun ("lua_pushinteger" %push-integer) :void (state :pointer) (value :int64))
(cffi:defcfun ("lua_pushboolean" %push-boolean) :void (state :pointer) (value :int))
(cffi:defcfun ("lua_createtable" %create-table) :void (state :pointer) (array :int) (hash :int))
(cffi:defcfun ("lua_tointegerx" %to-integer) :int64 (state :pointer) (index :int) (valid :pointer))
(cffi:defcfun ("lua_tonumberx" %to-number) :double (state :pointer) (index :int) (valid :pointer))
(cffi:defcfun ("lua_toboolean" %to-boolean) :int (state :pointer) (index :int))
(cffi:defcfun ("lua_isnumber" %number-like) :int (state :pointer) (index :int))
(cffi:defcfun ("lua_checkstack" %check-stack) :int (state :pointer) (size :int))

(declaim (inline drop))
(defun drop (p count) (%set-top p (- (1+ count))))

;;; Text. Names are decoded from UTF-8 for the other modules; octets that are not UTF-8 become
;;; surrogates U+DC80 to U+DCFF, so that the octets can be restored.

(defun decode-text (octets)
  "The text a C string function sees of OCTETS."
  (let ((octets (subseq octets 0 (or (position 0 octets) (length octets)))))
    (or (handler-case (lua:lua-text octets) (error () nil))
        (map 'string (lambda (octet) (code-char (if (< octet 128) octet (+ #xDC00 octet))))
             octets))))

(defun encode-text (text)
  (if (find-if (lambda (char) (<= #xDC80 (char-code char) #xDCFF)) text)
      (map 'lua:octets (lambda (char) (logand #xFF (char-code char))) text)
      (lua:lua-octets text)))

(defun push-text (state text)
  "lua_pushstring: TEXT, or nil for NIL."
  (if text (lua:lua-push-bytes state (encode-text text)) (lua:lua-push-nil state)))

;;; Keys. As in LuaTeX they are kept in the registry, and fetched by number.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *keys*
    #("MathConstants" "advance" "area" "attributes" "bot" "bot_accent" "bottom_left" "bottom_right"
      "cache" "char" "characters" "checksum" "cidinfo" "commands" "depth" "designsize" "direction"
      "down" "embedding" "encodingbytes" "encodingname" "end" "expansion_factor" "extend" "extender"
      "extensible" "extra_space" "filename" "font" "fonts" "format" "fullname" "glyph" "height"
      "horiz_variants" "hyphenchar" "id" "identity" "image" "index" "italic" "kern" "kerns"
      "left_boundary" "left_protruding" "ligatures" "lua" "mathkern" "mid" "mode" "name" "next"
      "node" "nomath" "nop" "oldmath" "ordering" "parameters" "pdf" "pop" "psname" "push" "quad"
      "registry" "rep" "right" "right_boundary" "right_protruding" "rule" "shrink" "size"
      "skewchar" "slant" "space" "space_shrink" "space_stretch" "special" "squeeze" "start" "step"
      "streamprovider" "stretch" "subfont" "supplement" "top" "top_accent" "top_left" "top_right"
      "tounicode" "type" "units_per_em" "used" "version" "vert_italic" "vert_variants" "width"
      "writingmode" "x_height"))

  (defun key-number (name)
    (or (position name *keys* :test #'string=) (error "~s is not a key of font tables." name))))

(deftype key-table () '(simple-array fixnum (*)))

(defun make-key-references (state)
  (map 'key-table
       (lambda (name) (lua:lua-push-string state name) (lua:lua-raw-ref state))
       *keys*))

(defvar *references*)
(declaim (type key-table *references*))
(defvar *p*)
(declaim (type cffi:foreign-pointer *p*))

(defmacro with-access ((table state) &body body)
  "Run BODY with the stack of STATE as *P*."
  `(let ((*references* (key-refs ,table)) (*p* (lua:lua-state-ptr ,state)))
     (%check-stack *p* 40)
     ,@body))

(defmacro push-key (name)
  `(%raw-get-i *p* lua:+lua-registryindex+ (aref *references* ,(key-number name))))

(defmacro push-field (name)
  "Push field NAME of the table on the stack top and return the type of the value."
  `(progn (push-key ,name) (%raw-get *p* -2)))

;;; Reading. The functions take the number of the key; FIELD fills it in.

(defun number-at (index)
  "lua_roundnumber"
  (let ((number (%to-number *p* index (cffi:null-pointer))))
    (declare (type double-float number))
    (if (and (not (sb-ext:float-nan-p number)) (not (sb-ext:float-infinity-p number))
             (< (abs number) 1d15))
        (truncate-to-int (float (floor (+ number 0.5d0)) 1d0))
        (- (ash 1 31)))))

(defun integer-at (index)
  "(int) lua_tointeger"
  (wrap-halfword (%to-integer *p* index (cffi:null-pointer))))

(defmacro with-field ((type name) &body body)
  "Run BODY with field NAME of the table on the stack top pushed, and TYPE its type; then pop it."
  `(let ((,type (push-field ,name)))
     (declare (ignorable ,type))
     (multiple-value-prog1 (progn ,@body) (drop *p* 1))))

(defmacro number-field (name default)
  `(with-field (type ,name)
     (if (= type lua:+lua-tnumber+) (number-at -1) ,default)))

(defmacro boolean-field (name)
  `(with-field (type ,name)
     (and (= type lua:+lua-tboolean+) (/= 0 (%to-boolean *p* -1)))))

(defun text-at (state index)
  "The string or number at INDEX as text, or NIL."
  (let ((octets (nodelib::octets-argument state index)))
    (and octets (decode-text octets))))

(defmacro text-field (state name &optional default)
  "n_string_field_copy: a string, not a number."
  `(with-field (type ,name)
     (if (= type lua:+lua-tstring+) (text-at ,state -1) ,default)))

(defmacro loose-text-field (state name)
  "n_string_field: a string or a number."
  `(with-field (type ,name) (text-at ,state -1)))

(defun enum-at (state type names default)
  (cond ((= type lua:+lua-tnumber+) (integer-at -1))
        ((= type lua:+lua-tstring+)
         (or (position (text-at state -1) names :test #'equal) default))
        (t default)))

(defmacro enum-field (state name names &optional (default 0))
  "n_enum_field: the number of the word in field NAME. NAMES may contain NIL."
  `(with-field (type ,name) (enum-at ,state type ,names ,default)))

(defmacro do-table ((key-type value-type) &body body)
  "Run BODY for each entry of the table on the stack top, with the key at -2 and the value at -1."
  `(progn
     (%push-nil *p*)
     (loop until (zerop (%next *p* -2))
           do (let ((,key-type (%type *p* -2)) (,value-type (%type *p* -1)))
                (declare (ignorable ,key-type ,value-type))
                ,@body)
              (drop *p* 1))))

(defun table-type-p (type) (= type lua:+lua-ttable+))

(defun entry-count ()
  "The number of entries of the table on the stack top."
  (let ((count 0))
    (declare (type fixnum count))
    (do-table (key value) (incf count))
    count))

;;; Writing

(defmacro set-field (name push)
  "Set field NAME of the table on the stack top to the value the form PUSH pushes."
  `(progn (push-key ,name) ,push (%raw-set *p* -3)))

(defmacro set-integer (name value) `(set-field ,name (%push-integer *p* ,value)))
(defmacro set-boolean (name value) `(set-field ,name (%push-boolean *p* (if ,value 1 0))))
(defmacro set-text (state name value) `(set-field ,name (push-text ,state ,value)))

(defmacro new-table (&optional (array 0) (hash 0)) `(%create-table *p* ,array ,hash))
