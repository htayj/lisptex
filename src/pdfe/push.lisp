(in-package :lisptex.pdfe)

(defun push-object (state object kind)
  (lua:lua-push-userdata state object (metatable-name kind)))

(defun push-dictionary (state dict)
  (push-object state dict :dictionary)
  1)

(defun push-dictionary-or-nothing (state dict)
  (if dict (push-dictionary state dict) 0))

(defun push-sized-dictionary (state dict)
  (push-dictionary state dict)
  (lua:lua-push-integer state (pdf:pp-dict-size dict))
  2)

(defun push-array (state array)
  (push-object state array :array)
  1)

(defun push-stream (state stream)
  "The stream and its dictionary"
  (push-object state (make-stream-reader stream) :stream)
  (push-dictionary state (pdf:pp-stream-dict stream))
  2)

(defun push-sized-stream (state stream)
  (push-stream state stream)
  (lua:lua-push-integer state (pdf:pp-dict-size (pdf:pp-stream-dict stream)))
  3)

(defun push-reference (state ref)
  (let ((number (pdf:pp-ref-number ref)))
    (cond ((zerop number) 0)
          (t (push-object state (make-reference (pdf:pp-ref-document ref) number) :reference)
             (lua:lua-push-integer state number)
             2))))

(defun push-simple (state object)
  "Push OBJECT if it is no container, string or reference."
  (etypecase object
    ((member nil :null) (lua:lua-push-nil state))
    ((member :true :false) (lua:lua-push-boolean state (eq object :true)))
    (integer (lua:lua-push-integer state object))
    (double-float (lua:lua-push-number state object))
    (pdf:pp-name (push-latin-1 state (pdf:pp-name-decoded object))))
  1)

(defun hexadecimal-p (string) (eq (pdf:pp-string-kind string) :base16))

(defun push-details (state object)
  "pushvalue: OBJECT with the detail that goes with it. The number of values is returned."
  (typecase object
    (pdf:pp-string (lua:lua-push-bytes state (pdf:pp-string-data object))
     (lua:lua-push-boolean state (hexadecimal-p object))
     2)
    (pdf:pp-array (push-array state object)
     (lua:lua-push-integer state (pdf:pp-array-size object))
     2)
    (pdf:pp-dict (push-sized-dictionary state object))
    (pdf:pp-stream (push-sized-stream state object))
    (pdf:pp-ref (push-reference state object))
    (t (push-simple state object))))

(defun push-typed (state object)
  "The number of the type of OBJECT, and what PUSH-DETAILS pushes."
  (lua:lua-push-integer state (pdf:pp-kind object))
  (1+ (push-details state object)))

(defun push-value (state object)
  "pdfelib_pushvalue, for the __index metamethods. What a reference gives is its number."
  (typecase object
    (pdf:pp-string (lua:lua-push-bytes state (pdf:pp-string-data object)) 1)
    (pdf:pp-array (push-array state object))
    (pdf:pp-dict (push-sized-dictionary state object))
    (pdf:pp-stream (push-sized-stream state object))
    (pdf:pp-ref (push-reference state object) 1)
    (t (push-simple state object))))

;;; Identity

(defun address (library object)
  "What stands for the address of OBJECT in LuaTeX: a number that no other object has."
  (with-accessors ((addresses library-addresses)) library
    (or (gethash object addresses)
        (setf (gethash object addresses)
              (+ #x100000 (* 16 (1+ (hash-table-count addresses))))))))

(defmacro define-tostring (kind what (object) source)
  `(defmetamethod ,kind "__tostring"
     (let ((,object (check-object library state 1 ,kind)))
       (cond ((null ,object) 0)
             (t (let ((source ,source))
                  (lua:lua-push-string state
                                       (if source
                                           (format nil "<~a 0x~(~x~)>" ,what
                                                   (address library source))
                                           (format nil "<~a (nil)>" ,what))))
                1)))))

(define-tostring :document "pdfe" (object) (document-source object))
(define-tostring :dictionary "pdfe.dictionary" (object) object)
(define-tostring :array "pdfe.array" (object) object)
(define-tostring :stream "pdfe.stream" (object) (stream-reader-source object))

(defmetamethod :reference "__tostring"
  (let ((reference (check-object library state 1 :reference)))
    (cond (reference (lua:lua-push-string
                      state (format nil "<pdfe.reference ~d>"
                                    (wrap-int (reference-number reference))))
                     1)
          (t 0))))

(defpdfe "type"
  (let ((kind (loop for (kind) in *kinds* when (object-of-kind state 1 kind) return kind)))
    (cond (kind (lua:lua-push-string state (subseq (metatable-name kind) (length "luatex."))) 1)
          (t 0))))
