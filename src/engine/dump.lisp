(in-package #:lisptex.engine)

;;; Format files. The file is lisptex's own: a header, then the object graph of the state that
;;; LuaTeX keeps in a format (equivalents with the hash, category codes, fonts, languages, the
;;; Lua bytecode registers) written by a serializer that follows structures by their slots, so
;;; that it needs no knowledge of what the other modules keep in them. Shared and circular
;;; structure is kept. Objects that belong to the running process (the host, shared constants)
;;; are written as numbered externals and replaced by those of the loading process.

(defconstant +format-magic+ #x4C54584D)
(defconstant +format-version+ 1)

(define-condition format-error (error)
  ((text :initarg :text :reader format-error-text))
  (:report (lambda (condition stream) (write-string (format-error-text condition) stream))))

(defun format-failure (control &rest arguments)
  (error 'format-error :text (apply #'format nil control arguments)))

(defconstant +tag-nil+ 0)
(defconstant +tag-t+ 1)
(defconstant +tag-integer+ 2)
(defconstant +tag-reference+ 3)
(defconstant +tag-external+ 4)
(defconstant +tag-list+ 5)
(defconstant +tag-string+ 6)
(defconstant +tag-symbol+ 7)
(defconstant +tag-vector+ 8)
(defconstant +tag-array+ 9)
(defconstant +tag-octets+ 10)
(defconstant +tag-adjustable+ 11)
(defconstant +tag-hash-table+ 12)
(defconstant +tag-instance+ 13)
(defconstant +tag-class+ 14)
(defconstant +tag-character+ 15)
(defconstant +tag-double+ 16)
(defconstant +tag-single+ 17)
(defconstant +tag-shared+ 18)
(defconstant +tag-small+ 32)

(deftype dump-index () '(integer 0 #.(ash most-positive-fixnum -4)))

(defstruct (dump-writer (:conc-name dw-))
  (octets (make-array 65536 :element-type 'octet) :type octets)
  (fill 0 :type dump-index)
  (counts (make-hash-table :test 'eq) :type hash-table)
  (ids (make-hash-table :test 'eq) :type hash-table)
  (next-id 0 :type dump-index)
  (classes (make-hash-table :test 'eq) :type hash-table)
  (externals (make-hash-table :test 'eq) :type hash-table)
  (path '() :type list))

(declaim (inline write-octet))
(defun write-octet (writer octet)
  (declare (type dump-writer writer) (type octet octet))
  (let ((fill (dw-fill writer)))
    (when (= fill (length (dw-octets writer)))
      (setf (dw-octets writer)
            (replace (make-array (* 2 fill) :element-type 'octet) (dw-octets writer))))
    (setf (aref (dw-octets writer) fill) octet
          (dw-fill writer) (1+ fill))))

(defun write-unsigned (writer value)
  (declare (type dump-writer writer) (type unsigned-byte value))
  (loop while (>= value 128)
        do (write-octet writer (logior 128 (logand value 127)))
           (setf value (ash value -7)))
  (write-octet writer value))

(defun write-signed (writer value)
  (declare (type dump-writer writer) (type integer value))
  (write-unsigned writer (if (minusp value)
                             (1- (* -2 value))
                             (* 2 value))))

(defun write-text (writer string)
  (declare (type dump-writer writer) (type string string))
  (write-unsigned writer (length string))
  (loop for char across string do (write-unsigned writer (char-code char))))

(defun immediate-p (object)
  (or (null object) (eq object t) (typep object '(or fixnum character symbol single-float))))

(defun slot-plans (class)
  "For each slot of the structure or standard class CLASS its name and, for a structure slot
that is an ordinary boxed one, its index in the instance."
  (if (typep class 'structure-class)
      (loop for slot in (sb-kernel:dd-slots (sb-kernel:find-defstruct-description
                                             (class-name class)))
            collect (cons (sb-kernel:dsd-name slot)
                          (and (eq t (sb-kernel:dsd-raw-type slot)) (sb-kernel:dsd-index slot))))
      (loop for slot in (progn (unless (sb-mop:class-finalized-p class)
                                 (sb-mop:finalize-inheritance class))
                               (sb-mop:class-slots class))
            when (eq :instance (sb-mop:slot-definition-allocation slot))
              collect (cons (sb-mop:slot-definition-name slot) nil))))

(defvar *slot-plans* (make-hash-table :test 'eq))

(defun class-slot-plans (class)
  (or (gethash class *slot-plans*)
      (setf (gethash class *slot-plans*) (slot-plans class))))

(defmacro do-instance-slots ((value object) &body body)
  (let ((instance (gensym)) (plan (gensym)))
    `(let ((,instance ,object))
       (dolist (,plan (class-slot-plans (class-of ,instance)))
         (let ((,value (cond ((cdr ,plan) (sb-kernel:%instance-ref ,instance (cdr ,plan)))
                             ((slot-boundp ,instance (car ,plan))
                              (slot-value ,instance (car ,plan)))
                             (t 'unbound-slot-marker))))
           ,@body)))))

(defun count-references (writer root)
  "Count for every object below ROOT how many places refer to it, without recursion."
  (let ((counts (dw-counts writer))
        (externals (dw-externals writer))
        (stack (list root)))
    (flet ((visit (object)
             (unless (or (immediate-p object) (gethash object externals))
               (when (= 1 (incf (the fixnum (gethash object counts 0))))
                 (push object stack)))))
      (setf (gethash root counts) 0)
      (visit (pop stack))
      (loop while stack
            do (let ((object (pop stack)))
                 (typecase object
                   (cons (visit (car object)) (visit (cdr object)))
                   (string)
                   (simple-vector (loop for element across object do (visit element)))
                   (vector (when (eq t (array-element-type object))
                             (loop for element across object do (visit element))))
                   (hash-table (maphash (lambda (key value) (visit key) (visit value)) object))
                   ((or structure-object standard-object)
                    (do-instance-slots (value object) (visit value)))))))))

(defun shared-p (writer object)
  (> (the fixnum (gethash object (dw-counts writer) 0)) 1))

(defun write-runs (writer vector write-element)
  "The elements of VECTOR as runs: a count and one element for a repeated one."
  (declare (type vector vector) (type function write-element))
  (let ((length (length vector))
        (start 0))
    (write-unsigned writer length)
    (loop while (< start length)
          do (let* ((element (aref vector start))
                    (end (or (position element vector :start start :test-not #'eql) length)))
               (write-unsigned writer (- end start))
               (funcall write-element element)
               (setf start end)))))

(defun write-class (writer class)
  (let ((id (gethash class (dw-classes writer))))
    (cond (id (write-unsigned writer id))
          (t (let ((id (hash-table-count (dw-classes writer))))
               (setf (gethash class (dw-classes writer)) id)
               (write-unsigned writer id)
               (write-octet writer +tag-class+)
               (write-object writer (class-name class))
               (write-object writer (mapcar #'car (class-slot-plans class))))))))

(defun write-list (writer list)
  (let ((count 1)
        (tail (cdr list)))
    (loop while (and (consp tail) (not (shared-p writer tail))
                     (not (gethash tail (dw-externals writer))))
          do (incf count)
             (setf tail (cdr tail)))
    (write-octet writer +tag-list+)
    (write-unsigned writer count)
    (let ((cell list))
      (dotimes (k count)
        (write-object writer (car cell))
        (setf cell (cdr cell))))
    (write-object writer tail)))

(defun write-object (writer object)
  (declare (type dump-writer writer))
  (cond
    ((null object) (write-octet writer +tag-nil+))
    ((eq object t) (write-octet writer +tag-t+))
    ((typep object '(integer 0 200)) (write-octet writer (+ +tag-small+ object)))
    ((integerp object)
     (write-octet writer +tag-integer+)
     (write-signed writer object))
    ((characterp object)
     (write-octet writer +tag-character+)
     (write-unsigned writer (char-code object)))
    ((gethash object (dw-externals writer))
     (write-octet writer +tag-external+)
     (write-unsigned writer (gethash object (dw-externals writer))))
    ((gethash object (dw-ids writer))
     (write-octet writer +tag-reference+)
     (write-unsigned writer (gethash object (dw-ids writer))))
    (t
     (when (or (symbolp object) (shared-p writer object))
       (setf (gethash object (dw-ids writer)) (dw-next-id writer))
       (incf (dw-next-id writer))
       (write-octet writer +tag-shared+))
     (push object (dw-path writer))
     (typecase object
       (symbol
        (write-octet writer +tag-symbol+)
        (let ((package (symbol-package object)))
          (write-text writer (if package (package-name package) ""))
          (write-text writer (symbol-name object))))
       (cons (write-list writer object))
       (string
        (write-octet writer +tag-string+)
        (write-text writer object))
       (simple-vector
        (write-octet writer +tag-vector+)
        (write-runs writer object (lambda (element) (write-object writer element))))
       (octets
        (write-octet writer +tag-octets+)
        (write-unsigned writer (length object))
        (loop for octet across object do (write-octet writer octet)))
       ((and vector (not simple-array))
        (write-octet writer +tag-adjustable+)
        (write-object writer (array-element-type object))
        (write-unsigned writer (array-dimension object 0))
        (write-object writer (and (array-has-fill-pointer-p object) (fill-pointer object)))
        (write-runs writer object (lambda (element) (write-object writer element))))
       ((simple-array * (*))
        (write-octet writer +tag-array+)
        (write-object writer (array-element-type object))
        (write-runs writer object
                    (if (subtypep (array-element-type object) 'integer)
                        (lambda (element) (write-signed writer element))
                        (lambda (element) (write-object writer element)))))
       (hash-table
        (write-octet writer +tag-hash-table+)
        (write-object writer (hash-table-test object))
        (write-unsigned writer (hash-table-count object))
        (maphash (lambda (key value)
                   (write-object writer key)
                   (write-object writer value))
                 object))
       (double-float
        (write-octet writer +tag-double+)
        (write-signed writer (sb-kernel:double-float-bits object)))
       (single-float
        (write-octet writer +tag-single+)
        (write-signed writer (sb-kernel:single-float-bits object)))
       ((or structure-object standard-object)
        (write-octet writer +tag-instance+)
        (write-class writer (class-of object))
        (do-instance-slots (value object) (write-object writer value)))
       (t (format-failure "a ~S cannot be written to a format file; it was reached through ~{~A~^ < ~}"
                          (type-of object)
                          (loop for item in (dw-path writer)
                                repeat 8
                                collect (type-of item)))))
     (pop (dw-path writer)))))

(defun serialize (root externals)
  "The octets for the object graph below ROOT. EXTERNALS are objects written by position."
  (let ((writer (make-dump-writer)))
    (loop for external in externals
          for index from 0
          do (setf (gethash external (dw-externals writer)) index))
    (count-references writer root)
    (write-object writer root)
    (subseq (dw-octets writer) 0 (dw-fill writer))))

(defstruct (dump-reader (:conc-name dr-))
  (octets (make-array 0 :element-type 'octet) :type octets)
  (position 0 :type dump-index)
  (objects (make-array 1024) :type simple-vector)
  (count 0 :type dump-index)
  (classes (make-array 64 :initial-element nil) :type simple-vector)
  (externals #() :type simple-vector))

(declaim (inline read-octet))
(defun read-octet (reader)
  (declare (type dump-reader reader))
  (let ((position (dr-position reader)))
    (setf (dr-position reader) (1+ position))
    (aref (dr-octets reader) position)))

(declaim (ftype (function (dump-reader) (values unsigned-byte &optional)) read-unsigned))
(defun read-unsigned (reader)
  (declare (type dump-reader reader) (optimize speed))
  (let ((octet (read-octet reader)))
    (if (< octet 128)
        octet
        (let ((value (logand octet 127))
              (shift 7))
          (declare (type unsigned-byte value) (type (integer 0 1024) shift))
          (loop
            (setf octet (read-octet reader))
            (setf value (logior value (ash (logand octet 127) shift)))
            (when (< octet 128) (return value))
            (incf shift 7))))))

(defun read-signed (reader)
  (declare (type dump-reader reader))
  (let ((value (read-unsigned reader)))
    (if (oddp value)
        (- (ash (1+ value) -1))
        (ash value -1))))

(defun read-text (reader)
  (let* ((length (read-unsigned reader))
         (string (make-string length)))
    (dotimes (k length string)
      (setf (schar string k) (code-char (read-unsigned reader))))))

(defun register-object (reader id object)
  (declare (type dump-reader reader))
  (when id
    (setf (svref (dr-objects reader) id) object))
  object)

(defun reserve-id (reader)
  (declare (type dump-reader reader))
  (let ((id (dr-count reader)))
    (when (= id (length (dr-objects reader)))
      (setf (dr-objects reader)
            (replace (make-array (* 2 id)) (dr-objects reader))))
    (setf (dr-count reader) (1+ id))
    id))

(defun read-runs (reader vector read-element)
  (declare (type vector vector) (type function read-element))
  (let ((length (length vector))
        (start 0))
    (loop while (< start length)
          do (let ((count (read-unsigned reader))
                   (element (funcall read-element)))
               (if (= count 1)
                   (setf (aref vector start) element)
                   (fill vector element :start start :end (+ start count)))
               (incf start count)))
    vector))

(defun read-class (reader)
  "The class of the instance being read and the writers of its slots."
  (let* ((id (read-unsigned reader))
         (known (and (< id (length (dr-classes reader))) (svref (dr-classes reader) id))))
    (or known
        (let* ((tag (read-octet reader))
               (name (read-object reader))
               (slots (read-object reader))
               (class (or (find-class name nil)
                          (format-failure "the format file needs the class ~S" name)))
               (plans (class-slot-plans class))
               (entry (cons class
                            (loop for slot in slots
                                  collect (or (assoc slot plans)
                                              (format-failure "the class ~S has no slot ~S"
                                                              name slot))))))
          (unless (= tag +tag-class+)
            (format-failure "a class description is missing"))
          (when (>= id (length (dr-classes reader)))
            (setf (dr-classes reader)
                  (replace (make-array (* 2 (1+ id)) :initial-element nil) (dr-classes reader))))
          (setf (svref (dr-classes reader) id) entry)))))

(defun read-instance (reader id)
  (destructuring-bind (class . plans) (read-class reader)
    (let ((instance (register-object reader id (allocate-instance class))))
      (dolist (plan plans instance)
        (let ((value (read-object reader)))
          (cond ((cdr plan) (setf (sb-kernel:%instance-ref instance (cdr plan)) value))
                ((eq value 'unbound-slot-marker))
                (t (setf (slot-value instance (car plan)) value))))))))

(defun read-list (reader id)
  (let* ((count (read-unsigned reader))
         (head (register-object reader id (cons nil nil)))
         (cell head))
    (setf (car cell) (read-object reader))
    (loop repeat (1- count)
          do (let ((next (cons (read-object reader) nil)))
               (setf (cdr cell) next
                     cell next)))
    (setf (cdr cell) (read-object reader))
    head))

(defun read-object (reader &optional id)
  (declare (type dump-reader reader))
  (let ((tag (read-octet reader)))
    (cond
      ((>= tag +tag-small+) (- tag +tag-small+))
      (t
       (ecase tag
         (#.+tag-nil+ nil)
         (#.+tag-t+ t)
         (#.+tag-integer+ (read-signed reader))
         (#.+tag-character+ (code-char (read-unsigned reader)))
         (#.+tag-reference+ (svref (dr-objects reader) (read-unsigned reader)))
         (#.+tag-external+ (svref (dr-externals reader) (read-unsigned reader)))
         (#.+tag-shared+ (read-object reader (reserve-id reader)))
         (#.+tag-symbol+
          (let* ((package (read-text reader))
                 (name (read-text reader)))
            (register-object reader id
                             (if (string= package "")
                                 (make-symbol name)
                                 (intern name (or (find-package package)
                                                  (format-failure "the format file needs the package ~A"
                                                                  package)))))))
         (#.+tag-list+ (read-list reader id))
         (#.+tag-string+ (register-object reader id (read-text reader)))
         (#.+tag-vector+
          (let ((vector (register-object reader id (make-array (read-unsigned reader)))))
            (read-runs reader vector (lambda () (read-object reader)))))
         (#.+tag-octets+
          (let* ((length (read-unsigned reader))
                 (start (dr-position reader))
                 (octets (make-array length :element-type 'octet)))
            (replace octets (dr-octets reader) :start2 start)
            (setf (dr-position reader) (+ start length))
            (register-object reader id octets)))
         (#.+tag-adjustable+
          (let* ((element-type (read-object reader))
                 (dimension (read-unsigned reader))
                 (fill-pointer (read-object reader))
                 (vector (register-object
                          reader id
                          (make-array dimension :element-type element-type :adjustable t
                                                :fill-pointer fill-pointer)))
                 (length (read-unsigned reader)))
            (declare (ignore length))
            (read-runs reader vector (lambda () (read-object reader)))))
         (#.+tag-array+
          (let* ((element-type (read-object reader))
                 (vector (register-object reader id
                                          (make-array (read-unsigned reader)
                                                      :element-type element-type))))
            (read-runs reader vector
                       (if (subtypep element-type 'integer)
                           (lambda () (read-signed reader))
                           (lambda () (read-object reader))))))
         (#.+tag-hash-table+
          (let* ((test (read-object reader))
                 (count (read-unsigned reader))
                 (table (register-object reader id
                                         (make-hash-table :test test :size (max 16 count)))))
            (dotimes (k count table)
              (let ((key (read-object reader)))
                (setf (gethash key table) (read-object reader))))))
         (#.+tag-double+
          (let ((bits (read-signed reader)))
            (register-object reader id (sb-kernel:make-double-float (ash bits -32)
                                                                    (ldb (byte 32 0) bits)))))
         (#.+tag-single+ (sb-kernel:make-single-float (read-signed reader)))
         (#.+tag-instance+ (read-instance reader id)))))))

(defun deserialize (octets externals &key (start 0))
  (let ((reader (make-dump-reader :octets octets :position start
                                  :externals (coerce externals 'simple-vector))))
    (read-object reader)))

;;; What goes into a format. The roots stay the objects they are in the loading process: their
;;; contents are written, and read back into the objects the engine has already made, so that
;;; whatever else holds on to them (the packer, the shaper, the tokenizer) sees the loaded state.

(defun format-roots ()
  (list eqtb catcodes languages touched-lc-codes
        (ll:libraries-bytecodes lua-libraries) (ll:libraries-names lua-libraries)))

(defun format-externals ()
  (list* env *zero-glue* *empty-tokens* (format-roots)))

(defun object-contents (object)
  (etypecase object
    (hash-table (let ((pairs '()))
                  (maphash (lambda (key value) (push (cons key value) pairs)) object)
                  pairs))
    ((or structure-object standard-object)
     (let ((values '()))
       (do-instance-slots (value object) (push value values))
       (cons (mapcar #'car (class-slot-plans (class-of object))) (nreverse values))))))

(defun restore-contents (object contents)
  (etypecase object
    (hash-table
     (clrhash object)
     (loop for (key . value) in contents do (setf (gethash key object) value)))
    ((or structure-object standard-object)
     (let ((plans (class-slot-plans (class-of object))))
       (unless (equal (car contents) (mapcar #'car plans))
         (format-failure "the format file was written with another ~S" (type-of object)))
       (loop for plan in plans
             for value in (cdr contents)
             do (cond ((cdr plan) (setf (sb-kernel:%instance-ref object (cdr plan)) value))
                      ((eq value 'unbound-slot-marker))
                      (t (setf (slot-value object (car plan)) value))))))))

(defun format-octets (ident name)
  (serialize (list :banner banner
                   :ident ident
                   :name name
                   :interaction interaction
                   :max-used-attr max-used-attr
                   :biggest-used-mark biggest-used-mark
                   :fonts (loop for id from 0 to (fl:max-font-id font-table)
                                collect (fl:find-texfont font-table id))
                   :contents (mapcar #'object-contents (format-roots)))
             (format-externals)))

(defun write-format-header (stream)
  (dolist (word (list +format-magic+ +format-version+))
    (dotimes (k 4)
      (write-byte (ldb (byte 8 (* 8 (- 3 k))) word) stream))))

(defun name-statistics ()
  "How many control sequence names the table holds and the octets of their UTF-8 forms."
  (let ((count 0)
        (octets 0))
    (maphash (lambda (name location)
               (declare (ignore location))
               (incf count)
               (incf octets (length (string-octets name))))
             (tb::%ids eqtb))
    (values count octets)))

(defun store-format-file ()
  "store_fmt_file. The two lines of memory statistics carry lisptex's own numbers: the names in
the hash table with their octets, and the octets of the format."
  (when (/= (tb:save-ptr eqtb) 0)
    (print-err "You can't dump inside a group")
    (help "`{...\\dump}' is a no-no.")
    (pr:succumb printer))
  (run-callback "pre_dump" '() "")
  (let* ((ident (format nil " (format=~A ~D.~D.~D)" job-name (int-par +year-code+)
                        (int-par +month-code+) (int-par +day-code+)))
         (name (concatenate 'string job-name ".fmt"))
         (stream nil))
    (setf selector (if (= interaction +batch-mode+) +log-only+ +term-and-log+))
    (loop until (setf stream (open-output-stream name))
          do (setf name (pr:prompt-file-name printer "format file name" ".fmt"
                                             :name job-name :extension ".fmt")))
    (record-output name)
    (tprint-nl "Beginning to dump on file ")
    (tprint name)
    (tprint-nl "")
    (tprint ident)
    (let ((octets (unwind-protect
                       (let ((octets (format-octets ident job-name)))
                         (write-format-header stream)
                         (write-sequence octets stream)
                         octets)
                    (close stream))))
      (setf (pr:printer-format-ident printer) ident
            format-name job-name)
      (multiple-value-bind (names name-octets) (name-statistics)
        (print-ln)
        (print-int names)
        (tprint " strings using ")
        (print-int name-octets)
        (tprint " bytes"))
      (print-ln)
      (print-int (length octets))
      (tprint " memory locations dumped; current usage is 0&0"))
    (print-ln)
    (print-int (tb:cs-count eqtb))
    (tprint " multiletter control sequences")
    (let ((last (fl:max-font-id font-table)))
      (loop for f from 0 to last
            when (valid-font-p f)
            do (tprint-nl "\\font")
               (print-esc (or (font-id-text f) ""))
               (print-char 61)
               (print-file-name (font-name-of f))
               (when (/= (font-size-of f) (font-design-size-of f))
                 (tprint " at ")
                 (print-scaled (font-size-of f))
                 (tprint "pt")))
      (print-ln)
      (print-int last)
      (tprint " preloaded font")
      (unless (= last 1) (print-char 115)))
    (setf (int-par +tracing-stats-code+) 0)))

;;; Loading

(defun format-search-directories ()
  (append (list (or work-directory *default-pathname-defaults*))
          (loop for directory in (uiop:split-string (or (uiop:getenv "LISPTEX_FORMATS") "")
                                                    :separator ":")
                unless (string= directory "")
                  collect (uiop:ensure-directory-pathname
                           (sb-ext:parse-native-namestring directory)))))

(defun format-file-name (name)
  (if (uiop:string-suffix-p name ".fmt")
      name
      (concatenate 'string name ".fmt")))

(defun find-format-file (file)
  (loop for directory in (format-search-directories)
        for path = (merge-pathnames (sb-ext:parse-native-namestring file) directory)
        when (probe-file path)
          return path))

(defun read-format-octets (path)
  (with-open-file (stream path :element-type 'octet)
    (let ((octets (make-array (file-length stream) :element-type 'octet)))
      (read-sequence octets stream)
      octets)))

(defun format-word (octets start)
  (loop for k from 0 below 4
        sum (ash (aref octets (+ start k)) (* 8 (- 3 k)))))

(defun restore-format (octets)
  (unless (and (>= (length octets) 8)
               (= (format-word octets 0) +format-magic+)
               (= (format-word octets 4) +format-version+))
    (format-failure "not a lisptex format file"))
  (let ((data (deserialize octets (format-externals) :start 8)))
    (unless (equal (getf data :banner) banner)
      (format-failure "the format file was written by ~A" (getf data :banner)))
    (loop for root in (format-roots)
          for contents in (getf data :contents)
          do (restore-contents root contents))
    (loop for id from 0 to (fl:max-font-id font-table)
          do (fl:delete-font font-table id))
    (setf (fl:max-font-id font-table) 0)
    (loop for font in (getf data :fonts)
          for id from 0
          when font do (fl:install-font font-table font id))
    (setf max-used-attr (getf data :max-used-attr)
          biggest-used-mark (getf data :biggest-used-mark)
          format-name (getf data :name)
          (pr:printer-format-ident printer) (getf data :ident))
    (unless (job-interaction job)
      (setf interaction (getf data :interaction)))
    (note-format-exceptions)
    (set-date-and-time)))

(defun load-format-file (path)
  "load_fmt_file. True if the format was loaded; otherwise the complaint is on the terminal."
  (handler-case (progn (restore-format (read-format-octets path))
                       (record-input path)
                       t)
    (error (condition)
      (when (uiop:getenv "LISPTEX_FORMAT_DEBUG")
        (format *error-output* "lisptex: ~A~%" condition))
      (pr:tprint printer (format nil "~%(Fatal format file error; I'm stymied)"))
      nil)))

(defun requested-format ()
  "The format named by a first line that begins with &, and the length of that prefix."
  (let* ((line terminal-line)
         (start (or (position #\Space line :test-not #'char=) (length line))))
    (when (and (< start (length line)) (char= (char line start) #\&))
      (let ((end (or (position #\Space line :start start) (length line))))
        (values (subseq line (1+ start) end) end)))))

(defun open-format ()
  "open_fmt_file and load_fmt_file, when the run needs a format. Returns how much of the first
line named the format; the run ends here if no format can be loaded."
  (multiple-value-bind (named prefix) (requested-format)
    (cond
      ((and ini (not named)) 0)
      (t
       (let* ((default (format-file-name (or (job-format job) "lisptex")))
              (path (and named (find-format-file (format-file-name named)))))
         (when (and named (not path))
           (pr:tprint printer
                      (format nil "Sorry, I can't find the format `~A'; will try `~A'.~%"
                              (format-file-name named) default)))
         (unless path
           (setf path (find-format-file default))
           (unless path
             (pr:tprint printer (format nil "I can't find the format file `~A'!~%" default))
             (update-terminal)
             (error 'pr:engine-exit :code 1)))
         (unless (load-format-file path)
           (update-terminal)
           (error 'pr:engine-exit :code 1))
         (or prefix 0))))))
