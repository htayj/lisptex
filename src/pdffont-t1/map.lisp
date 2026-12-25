(in-package :lisptex.pdffont-t1)

(defconstant +map-line-limit+ 1024)

(defstruct map-entry
  (tfm-name nil :type (or null string))
  (ps-name nil :type (or null string))
  (flags nil :type (or null integer))
  (slant 0 :type integer)
  (extend 1000 :type integer)
  (encoding nil :type (or null string))
  (file nil :type (or null string))
  (format :type1 :type (member :type1 :truetype :opentype))
  (included-p nil :type boolean)
  (subsetted-p nil :type boolean)
  (standard-p nil :type boolean)
  (slant-set-p nil :type boolean)
  (extend-set-p nil :type boolean)
  (cid-keyed-p nil :type boolean)
  (in-use-p nil :type boolean))

(defun map-entry-builtin-p (entry)
  (null (map-entry-file entry)))

(defun map-entry-reencoded-p (entry)
  (and (map-entry-encoding entry) t))

(defstruct (map-table (:constructor make-map-table
                          (&key reader (on-end (constantly nil)) (default-file "pdftex.map")
                           &aux (pending default-file))))
  "ENTRIES is NIL until a map item or a lookup first needs the table. READER is called with
a map file name and returns its octets or NIL; ON-END is called without arguments once the lines
of a file are done."
  (reader (constantly nil) :type function)
  (on-end (constantly nil) :type function)
  (default-file nil :type (or null string))
  (pending nil :type (or null string))
  (entries nil :type (or null hash-table)))

(defparameter +standard-fonts+
  #("Courier" "Courier-Bold" "Courier-Oblique" "Courier-BoldOblique"
      "Helvetica" "Helvetica-Bold" "Helvetica-Oblique" "Helvetica-BoldOblique"
      "Symbol" "Times-Roman" "Times-Bold" "Times-Italic" "Times-BoldItalic" "ZapfDingbats"))

(defun standard-font-index (name)
  (position name +standard-fonts+ :test #'string=))

(defun map-complain (entry control &rest arguments)
  (complain "map file" "~? for '~a': ~?" "invalid entry" '()
            (map-entry-tfm-name entry) control arguments))

(defun thousandths-text (value)
  (multiple-value-bind (whole fraction) (floor (abs value) 1000)
    (format nil "~:[~;-~]~d~@[.~a~]" (minusp value) whole
            (and (plusp fraction) (string-right-trim "0" (format nil "~3,'0d" fraction))))))

(defun scale-thousand (value)
  (let ((scaled (coerce (* value 1000f0) 'double-float)))
    (values (truncate (if (plusp scaled) (+ scaled 0.5d0) (- scaled 0.5d0))))))

(defun read-field (text i)
  (let ((end (or (position-if (lambda (c) (find c " <\"")) text :start (min i (length text)))
                 (length text))))
    (values (subseq text i end) (skip-one-space text end))))

(defun scan-specials (entry text i)
  "Scan a quoted PostScript snippet whose opening quote precedes I. Returns the index after
the closing quote, or NIL if there is none."
  (flet ((word-end (i)
           (or (position-if (lambda (c) (find c " \"")) text :start (min i (length text)))
               (length text))))
    (loop
      (setf i (skip-one-space text i))
      (multiple-value-bind (value end) (scan-float text i)
        (if (null value)
            (setf i (word-end i))
            (let ((s (skip-blanks text end)))
              (cond ((prefix-at-p "SlantFont" text s)
                     (setf (map-entry-slant entry) (scale-thousand value)
                           (map-entry-slant-set-p entry) t
                           i (+ s (length "SlantFont"))))
                    ((prefix-at-p "ExtendFont" text s)
                     (setf (map-entry-extend entry) (scale-thousand value)
                           (map-entry-extend-set-p entry) t
                           i (+ s (length "ExtendFont"))))
                    (t
                     (setf i (word-end s))
                     (map-complain entry "unknown name '~a' ignored" (subseq text s i)))))))
      (case (ch text i)
        (#\Space)
        (#\" (return (1+ i)))
        (t (map-complain entry "closing quote missing")
           (return nil))))))

(defun scan-map-files (entry text i)
  "Scan encoding, font file and specials from I on. Returns false for a line to drop."
  (let ((pending-open nil) (pending-second nil))
    (loop
      (setf i (skip-one-space text i))
      (case (ch text i)
        (#\Nul (return t))
        (#\"
         (setf pending-open nil pending-second nil
               i (or (scan-specials entry text (1+ i)) (return nil))))
        (#\P
         (map-complain entry "subfonts are not supported")
         (return nil))
        (t
         (let ((open nil) (second nil) (field ""))
           (when (char= (ch text i) #\<)
             (setf open t)
             (incf i)
             (when (find (ch text i) "<[")
               (setf second t)
               (incf i)))
           (setf (values field i) (read-field text i))
           (cond ((and (> (length field) 4) (suffix-ci-p ".enc" field))
                  (setf (map-entry-encoding entry) field
                        pending-open nil pending-second nil))
                 ((plusp (length field))
                  (when (or open pending-open)
                    (setf (map-entry-included-p entry) t)
                    (when (if open (not second) (not pending-second))
                      (setf (map-entry-subsetted-p entry) t)))
                  (setf (map-entry-file entry) field
                        pending-open nil pending-second nil))
                 (t (setf pending-open open pending-second second)))))))))

(defun file-format-of (file)
  (cond ((or (null file) (<= (length file) 3)) :type1)
        ((or (suffix-ci-p ".ttf" file) (suffix-ci-p ".ttc" file)) :truetype)
        ((suffix-ci-p ".otf" file) :opentype)
        (t :type1)))

(defun valid-map-entry-p (entry)
  (let ((valid t))
    (flet ((reject (control &rest arguments)
             (setf valid nil)
             (apply #'map-complain entry control arguments)))
      (when (and (map-entry-file entry) (not (map-entry-included-p entry)))
        (complain "map file"
                  "ambiguous entry for '~a': font file present but not included, will be treated as font file not present"
                  (map-entry-tfm-name entry))
        (setf (map-entry-file entry) nil))
      (unless (or (map-entry-ps-name entry) (map-entry-file entry))
        (reject "both ps_name and font file missing"))
      (when (and (eq (map-entry-format entry) :truetype)
                 (map-entry-encoding entry)
                 (not (map-entry-subsetted-p entry)))
        (reject "only subsetted TrueType font can be reencoded"))
      (unless (<= -2000 (map-entry-slant entry) 2000)
        (reject "value '~a' is to large for SlantFont" (thousandths-text (map-entry-slant entry))))
      (unless (<= -5000 (map-entry-extend entry) 5000)
        (reject "value '~a' is too large for ExtendFont"
                (thousandths-text (map-entry-extend entry)))))
    valid))

(defun scan-map-fields (entry text)
  "Fill ENTRY from TEXT. Returns false for a line to drop."
  (let ((i 0) (field ""))
    (flet ((next-field () (setf (values field i) (read-field text i)))
           (end-p () (char= (ch text i) #\Nul)))
      (next-field)
      (when (plusp (length field)) (setf (map-entry-tfm-name entry) field))
      (when (end-p) (return-from scan-map-fields t))
      (unless (digit-p (ch text i))
        (next-field)
        (when (plusp (length field)) (setf (map-entry-ps-name entry) field))
        (when (end-p) (return-from scan-map-fields t)))
      (when (digit-p (ch text i))
        (let ((end (or (position-if-not #'digit-p text :start i) (length text))))
          (when (find (ch text end) '(#\Space #\" #\< #\Nul))
            (setf (map-entry-flags entry) (parse-integer text :start i :end end)
                  i end))))
      (scan-map-files entry text i))))

(defun parse-map-line (line)
  "The map entry described by LINE, or NIL for a comment or an invalid line."
  (let ((text (c-string line)))
    (unless (or (string= text "") (find (char text 0) '(#\Newline #\* #\# #\; #\%)))
      (let ((entry (make-map-entry)))
        (when (scan-map-fields entry text)
          (let ((ps-name (map-entry-ps-name entry)))
            (setf (map-entry-standard-p entry)
                  (and ps-name (standard-font-index ps-name) t)
                  (map-entry-format entry) (file-format-of (map-entry-file entry))))
          (and (valid-map-entry-p entry) entry))))))

(defun update-map-table (entries entry mode)
  (let* ((name (or (map-entry-tfm-name entry) ""))
         (old (gethash name entries)))
    (cond ((null old)
           (unless (eq mode :delete) (setf (gethash name entries) entry)))
          ((eq mode :add)
           (complain "map file" "entry for '~a' already exists, duplicates ignored" name))
          ((map-entry-in-use-p old)
           (complain "map file" "entry for '~a' has been used, replace/delete not allowed" name))
          ((eq mode :replace) (setf (gethash name entries) entry))
          (t (remhash name entries)))))

(defun map-file-lines (octets)
  (declare (type octets octets))
  (let ((lines '()) (buffer (make-text-buffer)))
    (flet ((add (code)
             (when (char= (append-text-char code buffer) #\Newline)
               (push (subseq buffer 0 (1- (length buffer))) lines)
               (setf (fill-pointer buffer) 0))
             (when (> (length buffer) +map-line-limit+)
               (fail "map file" "buffer overflow: a line is longer than ~d characters"
                     +map-line-limit+))))
      (loop for code across octets do (add code))
      (add 10))
    (nreverse lines)))

(defun ensure-map-entries (table)
  (or (map-table-entries table)
      (setf (map-table-entries table) (make-hash-table :test #'equal))))

(defun load-map-lines (table lines mode)
  (let ((entries (ensure-map-entries table)))
    (dolist (line lines)
      (let ((entry (parse-map-line line)))
        (when entry (update-map-table entries entry mode))))))

(defun load-map-file (table name mode)
  (let ((octets (funcall (map-table-reader table) name)))
    (when octets
      (load-map-lines table (map-file-lines octets) mode)
      (funcall (map-table-on-end table)))))

(defun flush-default-map (table)
  (ensure-map-entries table)
  (let ((name (shiftf (map-table-pending table) nil)))
    (when name (load-map-file table name :add))))

(defun process-map-item (table item type)
  "Apply ITEM as \\pdfextension mapfile (TYPE :FILE) or mapline (TYPE :LINE) does: a leading
+ adds, = replaces, - deletes, and anything else adds while discarding an unread default map."
  (declare (type (member :file :line) type))
  (let* ((text (c-string item))
         (i (skip-one-space text 0))
         (mode (case (ch text i) (#\+ :add) (#\= :replace) (#\- :delete))))
    (if mode
        (incf i)
        (setf (map-table-pending table) nil))
    (setf i (skip-one-space text i))
    (when (map-table-pending table) (flush-default-map table))
    (let ((body (subseq text i (and (eq type :file) (position #\Space text :start i)))))
      (unless (string= body "")
        (if (eq type :file)
            (load-map-file table body (or mode :add))
            (load-map-lines table (list body) (or mode :add)))))
    table))

(defun find-map-entry (table tfm-name)
  "The entry for TFM-NAME, marked as used so that later map items cannot change it."
  (when tfm-name
    (unless (map-table-entries table) (flush-default-map table))
    (let ((entry (gethash tfm-name (map-table-entries table))))
      (when entry (setf (map-entry-in-use-p entry) t))
      entry)))
