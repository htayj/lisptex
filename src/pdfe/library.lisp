(in-package :lisptex.pdfe)

(defstruct (pdfe-library (:conc-name library-)
                         (:constructor make-pdfe-library (state warning memory-document)))
  "The libraries of one Lua state. WARNING gets the tag and text of each warning. MEMORY-DOCUMENT
gets the octets and the name of a document that pdfe.new makes for \\useimageresource, and returns
the file name to use there."
  (state nil :type lua:lua-state)
  (warning nil :type function)
  (memory-document nil :type (or null function))
  (addresses (make-hash-table :test 'eq :weakness :key) :type hash-table))

(defvar *functions* '() "Names and functions of the table pdfe.")
(defvar *metamethods* '() "Lists (kind name . function).")

(defmacro body-function (&body body)
  `(lambda (library state) (declare (ignorable library state)) ,@body))

(defmacro defpdfe (name &body body)
  "A function of the table pdfe. The body gets the Lua stack as in C, pushes its results and
returns their number."
  `(setf *functions* (acons ,name (body-function ,@body)
                            (remove ,name *functions* :key #'car :test #'string=))))

(defmacro defmetamethod (kind name &body body)
  `(setf *metamethods*
         (cons (list* ,kind ,name (body-function ,@body))
               (remove-if (lambda (entry)
                            (and (eq (first entry) ,kind) (string= (second entry) ,name)))
                          *metamethods*))))

(defparameter *kinds*
  '((:document . "luatex.pdfe") (:dictionary . "luatex.pdfe.dictionary")
    (:array . "luatex.pdfe.array") (:stream . "luatex.pdfe.stream")
    (:reference . "luatex.pdfe.reference"))
  "The metatables")

(defun metatable-name (kind) (cdr (assoc kind *kinds*)))

;;; The objects in userdata. Dictionaries and arrays are those of lisptex-pdfobj.

(defstruct (document (:constructor make-document (source)))
  "SOURCE is NIL after pdfe.close."
  (source nil :type (or null pdf:pp-document)))

(defstruct (stream-reader (:constructor make-stream-reader (source)))
  "STATE is that of openstream and readfromstream."
  (source nil :type pdf:pp-stream)
  (state :closed :type (member :closed :opened :reading))
  (decode-p nil :type boolean))

(defstruct (reference (:constructor make-reference (document number)))
  (document nil :type (or null pdf:pp-document))
  (number 0 :type unsigned-byte))

(defun give-warning (library tag control &rest arguments)
  (funcall (library-warning library) tag (apply #'format nil control arguments)))

(defun warn-lib (library control &rest arguments)
  (apply #'give-warning library "pdfe lib" control arguments))

(defmacro with-pplib-log ((library) &body body)
  "Pass the messages of the PDF reader on as LuaTeX does."
  `(let ((pdf:*pp-log* (lambda (text) (give-warning ,library "pdfe" "~a" text)))) ,@body))

(defun object-of-kind (state index kind)
  (values (lua:lua-test-userdata state index (metatable-name kind))))

(defun check-object (library state index kind)
  "The object at INDEX, or NIL and a warning."
  (or (object-of-kind state index kind)
      (progn (warn-lib library "lua <pdfe ~(~a~)> expected" kind) nil)))

(defun checked-source (library state)
  "The document that is the first argument, or NIL."
  (let ((document (check-object library state 1 :document)))
    (and document (document-source document))))

(defun wrap-int (n) (- (logand (+ n #x80000000) #xFFFFFFFF) #x80000000))
(defun check-int (state index) (wrap-int (check-integer state index)))

(defun c-string (state index)
  "The argument at INDEX as a C string, a character for each octet."
  (let ((octets (lua:lua-to-bytes state index)))
    (map 'simple-string #'code-char (subseq octets 0 (position 0 octets)))))

(defun exact-string-p (state index) (= (lua:lua-type-code state index) lua:+lua-tstring+))
(defun exact-number-p (state index) (= (lua:lua-type-code state index) lua:+lua-tnumber+))

(defun push-latin-1 (state string)
  (lua:lua-push-bytes state (map 'lua:octets #'char-code string)))
(defun push-int (state n) (lua:lua-push-integer state (wrap-int n)))
