(in-package #:lisptex.pdfobj)

;;; A port of pplib 2, the library LuaTeX reads PDF files with, for \useimageresource, pdfe and
;;; pdfscanner. It differs from PARSE-PDF in what it makes of damaged files, where it gives up
;;; rather than search for objects, and in keeping names and strings as they are written.
;;;
;;; Objects are Lisp values: NIL (no object), :NULL, :TRUE, :FALSE, integers, double floats and the
;;; structures below. Names are strings of octets, and the rest of the text is octets.

(defstruct (pp-name (:constructor make-pp-name (data &optional (decoded data) exec-p)))
  "DATA is the name as written; DECODED has the # sequences replaced."
  (data "" :type simple-string)
  (decoded "" :type simple-string)
  (exec-p nil :type boolean))

(defstruct (pp-string (:constructor make-pp-string (data decoded kind)))
  "DATA is what stands between the delimiters, DECODED what it means."
  (data nil :type octet-vector)
  (decoded nil :type octet-vector)
  (kind :plain :type (member :plain :base16 :base85)))

(defstruct (pp-array (:constructor make-pp-array (items)))
  (items #() :type simple-vector))

(defstruct (pp-dict (:constructor make-pp-dict (keys values)))
  (keys #() :type simple-vector)
  (values #() :type simple-vector))

(defstruct (pp-stream (:constructor make-pp-stream (document dict offset)))
  (document nil)
  (dict nil :type pp-dict)
  (offset 0 :type (integer 0 *))
  (length 0 :type (integer 0 *))
  (filters '() :type list)
  (parameters '() :type list)
  (external-p nil :type boolean)
  (own-crypt-p nil :type boolean)
  (cipher nil :type (member nil :rc4 :aes))
  (key nil :type (or null octet-vector))
  (reading nil))

(defstruct (pp-ref (:constructor make-pp-ref (number version &optional (offset 0) xref)))
  (number 0 :type (unsigned-byte 64))
  (version 0 :type (unsigned-byte 64))
  (offset 0 :type (unsigned-byte 64))
  (length 0 :type (integer 0 *))
  (xref nil)
  (object nil))

(defmethod print-object ((object pp-ref) stream)
  (print-unreadable-object (object stream)
    (format stream "PP-REF ~d ~d" (pp-ref-number object) (pp-ref-version object))))

(defstruct (pp-section (:constructor make-pp-section (first)))
  "References with consecutive numbers."
  (first 0 :type (unsigned-byte 64))
  (refs (make-array 16 :adjustable t :fill-pointer 0) :type vector))

(defstruct (pp-xref (:constructor make-pp-xref (document offset)))
  (document nil)
  (offset 0 :type (integer 0 *))
  (sections (vector) :type vector)
  (count 0 :type (integer 0 *))
  (trailer nil :type (or null pp-dict pp-stream))
  (previous nil :type (or null pp-xref)))

(defstruct (pp-crypt (:constructor make-pp-crypt ()))
  (variant 0 :type integer)
  (revision 0 :type integer)
  (permissions 0 :type integer)
  (map nil :type (or null pp-dict))
  (user-password (make-array 127 :element-type 'octet :initial-element 0) :type octet-vector)
  (user-length 0 :type (integer 0 127))
  (owner-password (make-array 127 :element-type 'octet :initial-element 0) :type octet-vector)
  (owner-length 0 :type (integer 0 127))
  (user-p nil :type boolean)
  (owner-p nil :type boolean)
  (file-key (make-array 0 :element-type 'octet) :type octet-vector)
  (key-length 0 :type (integer 0 *))
  (stream-cipher nil :type (member nil :rc4 :aes))
  (string-cipher nil :type (member nil :rc4 :aes))
  (plain-metadata-p nil :type boolean)
  (ref nil :type (or null pp-ref)))

(defstruct (pp-document (:constructor make-pp-document (bytes &optional memory-p)))
  "MEMORY-P says that the document was not read from a file, for which pplib is stricter."
  (bytes nil :type octet-vector)
  (memory-p nil :type boolean)
  (version "" :type simple-string)
  (xref nil :type (or null pp-xref))
  (crypt nil :type (or null pp-crypt))
  (status :pass :type (member :none :done :pass :fail))
  (page-stack '() :type list))

(defun pp-kind (object)
  "The number of ppobjtp."
  (etypecase object
    (null 0)
    ((eql :null) 1)
    ((member :true :false) 2)
    (integer 3)
    (double-float 4)
    (pp-name 5)
    (pp-string 6)
    (pp-array 7)
    (pp-dict 8)
    (pp-stream 9)
    (pp-ref 10)))

(defun pp-resolve (object)
  (if (pp-ref-p object) (pp-ref-object object) object))

(defun pp-name-starts-p (name prefix)
  "ppname_is, which compares only as many characters as PREFIX has."
  (let ((data (pp-name-data name)))
    (and (>= (length data) (length prefix)) (string= data prefix :end1 (length prefix)))))

(defun pp-dict-size (dict) (length (pp-dict-keys dict)))
(defun pp-array-size (array) (length (pp-array-items array)))

(defun pp-dict-position (dict key)
  (position key (pp-dict-keys dict) :key #'pp-name-data :test #'string=))

(defun pp-dict-get (dict key)
  "The value of KEY as it is, and whether there is one."
  (let ((at (pp-dict-position dict key)))
    (if at (values (svref (pp-dict-values dict) at) t) (values nil nil))))

(defun pp-dict-resolve (dict key)
  (multiple-value-bind (value found) (pp-dict-get dict key)
    (values (pp-resolve value) found)))

(defun pp-array-get (array index)
  "Item INDEX, counted from 0."
  (if (< -1 index (pp-array-size array))
      (values (svref (pp-array-items array) index) t)
      (values nil nil)))

(defmacro of-type (type object)
  "OBJECT if it is of TYPE."
  (let ((value (gensym)))
    `(let ((,value ,object)) (and (typep ,value ',type) ,value))))

(defun pp-number (object)
  "ppobj_get_num"
  (typecase object
    (double-float object)
    (integer (coerce object 'double-float))))

(defvar *pp-log* nil
  "A function that gets the messages pplib logs, or NIL.")

(defun pp-log (control &rest arguments)
  (when *pp-log* (funcall *pp-log* (apply #'format nil control arguments)))
  nil)
