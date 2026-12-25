(in-package :lisptex.pdfbackend)

;;; The object table and the output buffers of pdfgen.c and pdftables.c. Every string here holds
;;; octets as characters below 256.

(deftype octet () '(unsigned-byte 8))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun octets-string (octets) (map 'string #'code-char octets))
(defun string-octets (string) (map 'octets #'char-code string))
(defun as-octets (data)
  (etypecase data (octets data) (string (string-octets data)) (vector (coerce data 'octets))))

(defstruct (sink (:constructor make-sink (&optional (size 4096)
                                          &aux (data (make-array size :element-type 'octet)))))
  (data nil :type octets)
  (fill 0 :type (and fixnum unsigned-byte)))

(defun sink-room (sink n)
  (declare (type sink sink) (type (and fixnum unsigned-byte) n))
  (let* ((data (sink-data sink)) (needed (+ (sink-fill sink) n)))
    (when (> needed (length data))
      (setf (sink-data sink)
            (replace (make-array (max needed (* 2 (length data))) :element-type 'octet) data
                     :end2 (sink-fill sink))))))

(defun sink-octets (sink &optional (start 0)) (subseq (sink-data sink) start (sink-fill sink)))

(defun put-octets (sink octets)
  (declare (type sink sink) (type octets octets))
  (sink-room sink (length octets))
  (replace (sink-data sink) octets :start1 (sink-fill sink))
  (incf (sink-fill sink) (length octets)))

(defun put-string (sink string)
  (declare (type sink sink) (type string string))
  (sink-room sink (length string))
  (let ((data (sink-data sink)) (at (sink-fill sink)))
    (loop for char across string for i of-type fixnum from at
          do (setf (aref data i) (char-code char)))
    (setf (sink-fill sink) (+ at (length string)))))

(defstruct (entry (:constructor make-entry (type key link)))
  "An indirect object. OFFSET is its place in the file or, if INDEX is set, the number of the
object stream holding it."
  (type :other :type keyword)
  (key nil)
  (link 0 :type fixnum)
  (state :fresh :type (member :fresh :scheduled :written))
  (offset 0 :type (and fixnum unsigned-byte))
  (index nil :type (or null (integer 0 255)))
  (data nil))

(defconstant +objects-per-stream+ 100)
(defconstant +never-in-stream+ 4)

(defparameter *linked-types*
  '(:font :outline :destination :structure-destination :object :form :image :thread))

(defstruct (document (:constructor %make-document))
  (major-version nil :type (or null fixnum))
  (minor-version nil :type (or null fixnum))
  (compress-level 0 :type (integer 0 9))
  (zlib-level nil :type (or null (integer 1 9)))
  (object-compress-level 0 :type (integer 0 3))
  (streams-enabled-p nil :type boolean)
  (entries (make-array 64 :adjustable t :fill-pointer 0) :type (and vector (not simple-array)))
  (heads (make-hash-table) :type hash-table)
  (keys (make-hash-table :test #'equal) :type hash-table)
  (file (make-sink 65536) :type sink)
  (staged (make-sink) :type sink)
  (target nil :type (or null sink))
  (space-p nil :type boolean)
  (stream-begun-p nil :type boolean)
  (stream-number 0 :type fixnum)
  (stream-entries '() :type list)
  (stream-count 0 :type (integer 0 100))
  (streams-written 0 :type fixnum)
  (compressed-count 0 :type fixnum)
  (destination-names '() :type list))

(defun make-document ()
  (let ((document (%make-document)))
    (setf (document-target document) (document-file document))
    (vector-push-extend (make-entry :other nil 0) (document-entries document))
    (setf (entry-state (aref (document-entries document) 0)) :written)
    document))

(defun document-octets (document) (sink-octets (document-file document)))
(defun object-count (document) (1- (fill-pointer (document-entries document))))

(defun entry (document number)
  (declare (type document document) (type fixnum number))
  (unless (<= 0 number (object-count document))
    (fail "pdf backend" "cannot find referenced object"))
  (aref (document-entries document) number))

(defun entry-of-type (document type number)
  (let ((entry (entry document number)))
    (unless (eq (entry-type entry) type)
      (fail "pdf backend" "referenced object has wrong type ~(~a~); should be ~(~a~)"
            (entry-type entry) type))
    entry))

(defun written-p (document number) (eq (entry-state (entry document number)) :written))
(defun scheduled-p (document number) (not (eq (entry-state (entry document number)) :fresh)))
(defun schedule (document number)
  (let ((entry (entry document number)))
    (when (eq (entry-state entry) :fresh) (setf (entry-state entry) :scheduled))))

(defun head (document type) (gethash type (document-heads document) 0))

(defmacro do-objects ((number entry document type) &body body)
  "Go through the objects of TYPE, latest first."
  (let ((doc (gensym)))
    `(let ((,doc ,document))
       (loop with ,entry
             for ,number = (head ,doc ,type) then (entry-link ,entry)
             until (zerop ,number)
             do (setf ,entry (entry ,doc ,number))
                ,@body))))

(defun create-object (document type &optional key)
  "Allocate an object. KEY, a positive number or a string, is what FIND-OBJECT finds it by."
  (let* ((number (1+ (object-count document)))
         (linked (member type *linked-types*)))
    (vector-push-extend (make-entry type key (if linked (head document type) 0))
                        (document-entries document))
    (when key (setf (gethash (cons type key) (document-keys document)) number))
    (when linked (setf (gethash type (document-heads document)) number))
    (when (and (eq type :destination) (stringp key))
      (push (cons key number) (document-destination-names document)))
    number))

(defun find-object (document type key) (values (gethash (cons type key) (document-keys document))))
(defun get-object (document type key)
  (or (find-object document type key) (create-object document type key)))

;;; Tokens

(defun out (document data)
  "Write a string or octets as they are."
  (let ((target (document-target document)))
    (etypecase data
      (string (put-string target data))
      (octets (put-octets target data)))))

(defun out-line-end (document) (out document (string #\Newline)))
(defun out-integer (document n) (out document (format nil "~d" n)))

(defun check-space (document) (when (document-space-p document) (out document " ")))
(defun set-space (document) (setf (document-space-p document) t))

(defmacro with-space ((document) &body body)
  `(progn (check-space ,document) ,@body (set-space ,document)))

(defun add-raw (document data) (with-space (document) (out document data)))
(defun add-data (document data)
  "Raw entries, if there are any."
  (when (plusp (length data)) (add-raw document data)))

(defun add-integer (document n) (with-space (document) (out-integer document n)))
(defun add-points (document sp digits) (add-raw document (page:format-bp sp digits)))
(defun add-name (document name) (with-space (document) (out document "/") (out document name)))
(defun add-reference (document number)
  (with-space (document) (out-integer document number) (out document " 0 R")))

(defun string-token (string)
  "pdf_print_str: STRING is taken as it is if it has parentheses around it or is hexadecimal."
  (let ((last (1- (length string))))
    (cond ((minusp last) "()")
          ((and (char= (char string 0) #\() (char= (char string last) #\))) string)
          ((and (char= (char string 0) #\<) (char= (char string last) #\>) (oddp last)
                (loop for i from 1 below last always (digit-char-p (char string i) 16)))
           string)
          (t (concatenate 'string "(" string ")")))))

(defun add-string (document string) (add-raw document (string-token string)))

(defun add-entry (document key kind value)
  (add-name document key)
  (ecase kind
    (:name (add-name document value))
    (:integer (add-integer document value))
    (:reference (add-reference document value))
    (:string (add-string document value))
    (:boolean (add-raw document (if value "true" "false")))))

(defun add-entries (document &rest entries)
  "ENTRIES are repetitions of a key, a kind of ADD-ENTRY and a value."
  (loop for (key kind value) on entries by #'cdddr do (add-entry document key kind value)))

(defmacro with-dictionary ((document) &body body)
  `(progn (add-raw ,document "<<") ,@body (add-raw ,document ">>")))
(defmacro with-array ((document) &body body)
  `(progn (add-raw ,document "[") ,@body (add-raw ,document "]")))

(defun decimal-token (mantissa digits)
  "print_pdffloat of MANTISSA/10^DIGITS"
  (multiple-value-bind (whole part) (truncate (abs mantissa) (expt 10 digits))
    (format nil "~:[~;-~]~d~@[.~a~]" (minusp mantissa) whole
            (unless (zerop part) (string-right-trim "0" (format nil "~v,'0d" digits part))))))

;;; Objects

(defun begin-object (document number &optional (threshold 1))
  "The object goes into an object stream if the compression level for objects is THRESHOLD or
more."
  (let ((entry (entry document number)))
    (setf (document-space-p document) nil
          (entry-state entry) :written)
    (cond ((and (document-streams-enabled-p document)
                (>= (document-object-compress-level document) threshold))
           (setf (document-target document) (document-staged document))
           (let ((staged (document-staged document)))
             (when (zerop (document-stream-number document))
               (setf (document-stream-number document) (create-object document :object-stream)
                     (document-stream-count document) 0
                     (document-stream-entries document) '()
                     (sink-fill staged) 0)
               (incf (document-streams-written document)))
             (setf (entry-index entry) (document-stream-count document)
                   (entry-offset entry) (document-stream-number document))
             (push (cons number (sink-fill staged)) (document-stream-entries document)))
           (when (zerop (document-compress-level document))
             (out document (format nil "% ~d 0 obj~%" number))))
          (t
           (let ((file (document-file document)))
             (setf (document-target document) file
                   (entry-index entry) nil
                   (entry-offset entry) (sink-fill file)))
           (out document (format nil "~d 0 obj~%" number))))))

(defun end-object (document)
  (cond ((eq (document-target document) (document-file document))
         (out document (format nil "~%endobj~%")))
        (t
         (incf (document-compressed-count document))
         (if (= (incf (document-stream-count document)) +objects-per-stream+)
             (flush-object-stream document)
             (out-line-end document)))))

(defmacro with-object ((document number &optional (threshold 1)) &body body)
  `(progn (begin-object ,document ,number ,threshold) ,@body (end-object ,document)))

(defmacro with-new-object ((document &optional (threshold 1)) &body body)
  "Write a new object and return its number."
  (let ((number (gensym)))
    `(let ((,number (create-object ,document :other)))
       (with-object (,document ,number ,threshold) ,@body)
       ,number)))

(defun zlib-level (document level)
  "The level of the first compressed stream, which LuaTeX's one zlib state keeps for all others."
  (or (document-zlib-level document) (setf (document-zlib-level document) level)))

(defun finish-stream (document data)
  "End the dictionary being written with the filter and length entries and write DATA."
  (declare (type octets data))
  (let* ((level (document-compress-level document))
         (data (if (plusp level) (pdf:zlib-compress data :level (zlib-level document level))
                   data)))
    (when (plusp level) (add-entry document "Filter" :name "FlateDecode"))
    (setf (document-stream-begun-p document) t)
    (add-name document "Length")
    (out document (format nil " ~14a~%stream~%" (format nil "~d >>" (length data))))
    (out document data)
    (out document (format nil "~%endstream"))))

(defmacro with-stream-object ((document number data) &body entries)
  "Write DATA as the stream NUMBER; ENTRIES write into its dictionary."
  `(with-object (,document ,number +never-in-stream+)
     (add-raw ,document "<<")
     ,@entries
     (finish-stream ,document ,data)))

(defun flush-object-stream (document)
  (let ((number (document-stream-number document)))
    (unless (zerop number)
      (let* ((contents (sink-octets (document-staged document)))
             (entries (reverse (document-stream-entries document)))
             (list (with-output-to-string (s)
                     (loop for ((object . offset) . more) on entries
                           for column = 1 then (if (= column 10) 1 (1+ column))
                           do (format s "~d ~d" object offset)
                              (write-char (if (or (null more) (= column 10)) #\Newline #\Space)
                                          s)))))
        (with-stream-object (document number
                                      (concatenate 'octets (string-octets list) contents))
          (add-entries document "Type" :name "ObjStm" "N" :integer (length entries)
                                "First" :integer (length list))))
      (setf (document-stream-number document) 0))))

(defun write-value (document value)
  "Write an object of lisptex-pdfobj."
  (out document (pdf:write-pdf-object-to-octets value)))

;;; Cross references

(defun link-free-objects (document)
  "The free objects as a list of their numbers, from 0 on."
  (cons 0 (loop for number from 1 to (object-count document)
                unless (written-p document number) collect number)))

(defun next-free-objects (document)
  "A table from the number of a free object to the next one, 0 after the last."
  (let ((table (make-hash-table)))
    (loop for (number next) on (link-free-objects document)
          do (setf (gethash number table) (or next 0)))
    table))

(defun write-cross-reference-table (document)
  (let ((next (next-free-objects document)) (start (sink-fill (document-file document))))
    (setf (document-target document) (document-file document))
    (out document (format nil "xref~%0 ~d~%" (1+ (object-count document))))
    (loop for number from 0 to (object-count document)
          for free = (gethash number next)
          do (out document
                  (cond ((zerop number) (format nil "~10,'0d 65535 f ~%" free))
                        (free (format nil "~10,'0d 00000 f ~%" free))
                        (t (format nil "~10,'0d 00000 n ~%"
                                   (entry-offset (entry document number)))))))
    start))

(defun offset-octets (offset)
  (cond ((> (floor offset 256) 16777215) 5)
        ((> offset 16777215) 4)
        ((> offset 65535) 3)
        (t 2)))

(defun cross-reference-data (document width)
  (let ((next (next-free-objects document)) (sink (make-sink)))
    (flet ((record (kind value index)
             (let ((record (make-array (+ width 2) :element-type 'octet)))
               (setf (aref record 0) kind (aref record (1+ width)) index)
               (loop for i from width downto 1 for shift from 0 by 8
                     do (setf (aref record i) (ldb (byte 8 shift) value)))
               (put-octets sink record))))
      (loop for number from 0 to (object-count document)
            for entry = (entry document number)
            for free = (gethash number next)
            do (cond (free (record 0 free 255))
                     ((entry-index entry) (record 2 (entry-offset entry) (entry-index entry)))
                     (t (record 1 (entry-offset entry) 0)))))
    (sink-octets sink)))

(defun write-cross-reference-stream (document write-entries)
  "WRITE-ENTRIES writes the trailer entries."
  (let ((number (create-object document :other)))
    (begin-object document number +never-in-stream+)
    (let* ((start (entry-offset (entry document number)))
           (width (offset-octets start))
           (size (1+ (object-count document))))
      (add-raw document "<<")
      (add-entry document "Type" :name "XRef")
      (add-name document "Index")
      (with-array (document) (add-integer document 0) (add-integer document size))
      (add-entry document "Size" :integer size)
      (add-name document "W")
      (with-array (document)
        (add-integer document 1) (add-integer document width) (add-integer document 1))
      (funcall write-entries)
      (finish-stream document (cross-reference-data document width))
      (end-object document)
      start)))

(defun write-file-end (document start)
  (out document (format nil "startxref~%~d~%%%EOF~%" start)))
