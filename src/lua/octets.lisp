;;;; Lua strings are octet sequences. Text only exists where a caller asks for an encoding.
(in-package #:lisptex.lua)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(deftype lua-string-designator () '(or string (array (unsigned-byte 8) (*))))

(deftype string-mode () '(member :octets :utf-8 :latin-1))

(defun lua-octets (designator &key (encoding :utf-8))
  "DESIGNATOR as a simple octet vector. A Lisp string is encoded with ENCODING."
  (etypecase designator
    (octets designator)
    ((array (unsigned-byte 8) (*)) (coerce designator 'octets))
    (string
     (handler-case (coerce (sb-ext:string-to-octets designator :external-format encoding) 'octets)
       (sb-int:character-encoding-error ()
         (error 'lua-argument-error
                :message (format nil "~S cannot be encoded as ~(~A~)" designator encoding)))))))

(defun lua-text (octets &key (encoding :utf-8) replacement)
  "Decode OCTETS. Invalid input signals LUA-ARGUMENT-ERROR unless REPLACEMENT is a character."
  (declare (type octets octets))
  (if replacement
      (sb-ext:octets-to-string octets :external-format (list encoding :replacement replacement))
      (handler-case (sb-ext:octets-to-string octets :external-format encoding)
        (sb-int:character-decoding-error ()
          (error 'lua-argument-error
                 :message (format nil "Lua string is not valid ~(~A~)" encoding))))))

(defun %report-text (octets)
  (lua-text octets :replacement (code-char #xFFFD)))

(defun %convert-octets (octets mode)
  (declare (type string-mode mode))
  (if (eq mode :octets) octets (lua-text octets :encoding mode)))

(defun %octet-vector-p (object)
  (typep object '(array (unsigned-byte 8) (*))))

(defun lua-key-equal (a b)
  "Equality of converted Lua table keys. A Lisp string equals its UTF-8 octets."
  (cond ((and (stringp a) (stringp b)) (string= a b))
        ((and (typep a 'lua-string-designator) (typep b 'lua-string-designator))
         (let ((x (lua-octets a)) (y (lua-octets b)))
           (declare (type octets x y))
           (and (= (length x) (length y))
                (not (mismatch x y)))))
        (t (eql a b))))

(defun lua-key-hash (key)
  (if (typep key 'lua-string-designator)
      (let ((hash 2166136261))
        (declare (type (unsigned-byte 32) hash))
        (loop for octet across (the octets (lua-octets key))
              do (setf hash (logand #xFFFFFFFF (* (logxor hash octet) 16777619))))
        hash)
      (sxhash key)))

(sb-ext:define-hash-table-test lua-key-equal lua-key-hash)

(defun make-lua-table ()
  "A hash table that finds Lua string keys by octets or by the equivalent Lisp string."
  (make-hash-table :test 'lua-key-equal))

(defun %call-with-c-string (designator function)
  (if (null designator)
      (funcall function (cffi:null-pointer))
      (let* ((source (lua-octets designator))
             (size (length source))
             (terminated (make-array (1+ size) :element-type '(unsigned-byte 8)
                                               :initial-element 0)))
        (when (find 0 source)
          (error 'lua-argument-error :message "Embedded NUL in a name passed to Lua as a C string"))
        (replace terminated source)
        (cffi:with-pointer-to-vector-data (pointer terminated)
          (funcall function pointer)))))

(defmacro %with-c-string ((var designator) &body body)
  `(%call-with-c-string ,designator (lambda (,var) ,@body)))
