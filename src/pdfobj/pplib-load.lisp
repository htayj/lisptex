(in-package #:lisptex.pdfobj)

;;; Loading documents, as in ppload.c: the cross reference sections from the newest to the oldest,
;;; then all objects in the order of the file.

(defconstant +most-references+ 20000000
  "More entries than this in one section are taken for damage.")

(defun pp-sections-find (xref number)
  (let* ((sections (pp-xref-sections xref)) (low 0) (high (1- (length sections))))
    (loop while (<= low high)
          do (let* ((middle (floor (+ low high) 2)) (section (aref sections middle))
                    (at (- number (pp-section-first section))))
               (cond ((minusp at) (setf high (1- middle)))
                     ((>= at (length (pp-section-refs section))) (setf low (1+ middle)))
                     (t (return (aref (pp-section-refs section) at))))))))

(defun pp-find-ref (document number)
  "The reference to the newest object NUMBER, or NIL."
  (loop for xref = (pp-document-xref document) then (pp-xref-previous xref)
        while xref
          thereis (pp-sections-find xref number)))

(defun pp-ref-document (ref)
  "The document REF belongs to, or NIL if there was no object with its number."
  (let ((xref (pp-ref-xref ref))) (and xref (pp-xref-document xref))))

(defun xref-dict (xref)
  (let ((trailer (pp-xref-trailer xref)))
    (if (pp-stream-p trailer) (pp-stream-dict trailer) trailer)))

(defun pp-trailer (document) (xref-dict (pp-document-xref document)))

(defun cursor-at (document offset &optional length)
  "A cursor for the LENGTH octets from OFFSET, or NIL. The end only counts for documents that are
not files."
  (let* ((bytes (pp-document-bytes document)) (size (length bytes)))
    (cond ((<= offset size)
           (make-cursor bytes offset (if (and length (pp-document-memory-p document))
                                         (min size (+ offset length))
                                         size)))
          ((or (pp-document-memory-p document) (logbitp 63 offset)) nil)
          (t (make-cursor bytes size size)))))

(defun scan-number-after-blanks (cursor)
  (skip-blanks cursor)
  (scan-unsigned cursor))

(defun scan-entry-start (cursor &optional ref)
  "Go past the start of an object, which has to be REF if that is given."
  (let ((number (scan-number-after-blanks cursor)))
    (when (and number (or (null ref) (= number (pp-ref-number ref))))
      (let ((version (scan-number-after-blanks cursor)))
        (when (and version (or (null ref) (= version (pp-ref-version ref))))
          (skip-blanks cursor)
          (when (scan-keyword cursor "obj")
            (skip-blanks cursor)
            t))))))

(defun scan-stream-start (cursor)
  "The offset of the data if a stream starts at the cursor."
  (skip-blanks cursor)
  (when (scan-keyword cursor "stream")
    (case (here cursor)
      (13 (when (= 10 (next cursor)) (next cursor)))
      (10 (next cursor)))
    (cursor-position cursor)))

;;; Cross references

(defun add-ref (xref section ref)
  "Add REF after the others in SECTION, or to a new one if that is NIL."
  (let ((section (or section
                     (let ((new (make-pp-section (pp-ref-number ref))))
                       (setf (pp-xref-sections xref)
                             (concatenate 'vector (pp-xref-sections xref) (list new)))
                       new))))
    (vector-push-extend ref (pp-section-refs section))
    (incf (pp-xref-count xref))
    section))

(defun sort-sections (xref)
  (setf (pp-xref-sections xref)
        (stable-sort (pp-xref-sections xref) #'< :key #'pp-section-first)))

(defun start-xref (document offset)
  (let ((xref (make-pp-xref document offset)))
    (unless (pp-document-xref document) (setf (pp-document-xref document) xref))
    xref))

(defun parse-digits (octets start)
  "The number at START and where it ends."
  (let ((end (or (position-if-not #'digit-octet-p octets :start start) (length octets))))
    (values (loop with value = 0
                  for i from start below end
                  do (setf value (wrap-unsigned (+ (* 10 value) (- (aref octets i) 48))))
                  finally (return value))
            end)))

(defun table-entry (item number xref)
  "The reference that the 18 octets ITEM stand for."
  (multiple-value-bind (offset end) (parse-digits item 0)
    (let ((version (or (position-if-not (lambda (c) (or (= c 32) (= c 48))) item :start end) 0)))
      (make-pp-ref number (values (parse-digits item version)) offset xref))))

(defun load-table-sections (cursor xref)
  (let ((item (make-array 18 :element-type 'octet :initial-element 0)))
    (loop for first = (scan-number-after-blanks cursor)
          while first
          do (let ((count (scan-number-after-blanks cursor)) (section nil))
               (unless (and count (< count +most-references+)) (return nil))
               (loop for number from first
                     repeat count
                     do (skip-blanks cursor)
                        (let* ((start (cursor-position cursor))
                               (end (min (cursor-end cursor) (+ start 18))))
                          (replace item (cursor-bytes cursor) :start2 start :end2 end)
                          (setf (cursor-position cursor) end
                                section (and (= (aref item 17) (char-code #\n))
                                             (add-ref xref section
                                                      (table-entry item number xref)))))))
          finally (return t))))

(defun load-xref-table (document cursor offset)
  (let ((xref (start-xref document offset)))
    (when (load-table-sections cursor xref)
      (sort-sections xref)
      (when (scan-keyword cursor "trailer")
        (skip-blanks cursor)
        (let ((trailer (scan-object cursor (make-object-stack))))
          (when (pp-dict-p trailer)
            (setf (pp-xref-trailer xref) trailer)
            (load-xref-chain document xref)))))))

(defun load-stream-sections (xref data widths sections)
  "Whether DATA has entries of WIDTHS octets for all SECTIONS."
  (let ((at 0) (size (reduce #'+ widths)))
    (flet ((field (width)
             (loop with value = 0
                   repeat width
                   do (setf value (+ (* 256 value) (aref data at)))
                      (incf at)
                   finally (return value))))
      (loop for (first count) in sections
            do (let ((section nil))
                 (unless (and (typep first 'unsigned-byte) (typep count 'unsigned-byte)
                              (< count +most-references+))
                   (return nil))
                 (loop for number from first
                       repeat count
                       do (when (> (+ at size) (length data))
                            (return-from load-stream-sections nil))
                          (let* ((kind (if (zerop (first widths)) 1 (field (first widths))))
                                 (offset (field (second widths))) (version (field (third widths))))
                            (setf section
                                  (case kind
                                    (0 nil)
                                    (1 (add-ref xref section
                                                (make-pp-ref number version offset xref)))
                                    (2 (add-ref xref section (make-pp-ref number 0 0 xref)))
                                    (t (return-from load-stream-sections nil)))))))
            finally (return t)))))

(defun load-xref-stream (document cursor offset)
  (let* ((dict (and (scan-entry-start cursor) (scan-object cursor (make-object-stack))))
         (start (and (pp-dict-p dict) (scan-stream-start cursor))))
    (when start
      (let* ((stream (make-pp-stream document dict start))
             (widths (of-type pp-array (pp-dict-get dict "W")))
             (widths (loop for i below 3
                           collect (or (of-type unsigned-byte
                                                (and widths (pp-array-get widths i)))
                                       0)))
             (index (of-type pp-array (pp-dict-get dict "Index")))
             (sections (if index
                           (loop for i below (floor (pp-array-size index) 2)
                                 collect (list (pp-array-get index (* 2 i))
                                               (pp-array-get index (1+ (* 2 i)))))
                           (list (list 0 (or (of-type integer (pp-dict-get dict "Size")) 0))))))
        (read-stream-info document stream)
        (when (and (every (lambda (width) (<= width 4)) widths) (not (pp-stream-external-p stream)))
          (let ((xref (start-xref document offset)))
            (setf (pp-xref-trailer xref) stream)
            (multiple-value-bind (data failed) (pp-stream-octets stream t)
              (when (load-stream-sections xref (if failed (full-buffers data) data)
                                          widths sections)
                (sort-sections xref)
                (load-xref-chain document xref)))))))))

(defun load-xref-chain (document xref)
  "Load what /Prev of XREF points to, and return XREF, or the older one if XREF is empty."
  (let ((offset (of-type unsigned-byte (pp-dict-get (xref-dict xref) "Prev"))))
    (cond ((null offset) xref)
          ((loop for other = (pp-document-xref document) then (pp-xref-previous other)
                 while other
                   thereis (= offset (pp-xref-offset other)))
           nil)
          (t (let ((previous (load-xref document offset)))
               (cond ((null previous) nil)
                     ((plusp (length (pp-xref-sections xref)))
                      (setf (pp-xref-previous xref) previous)
                      xref)
                     (t (when (eq xref (pp-document-xref document))
                          (setf (pp-document-xref document) previous))
                        previous)))))))

(defun load-xref (document offset)
  (let ((cursor (cursor-at document offset)))
    (when cursor
      (skip-blanks cursor)
      (if (scan-keyword cursor "xref")
          (load-xref-table document cursor offset)
          (load-xref-stream document cursor offset)))))

(defun map-xrefs (function document)
  (loop for xref = (pp-document-xref document) then (pp-xref-previous xref)
        while xref do (funcall function xref)))

(defun resolve-trailers (document)
  "The references in trailers were read before the objects were known."
  (map-xrefs (lambda (xref)
               (let ((values (pp-dict-values (xref-dict xref))))
                 (dotimes (i (length values))
                   (let ((value (svref values i)))
                     (when (and (pp-ref-p value) (zerop (pp-ref-offset value)))
                       (setf (svref values i)
                             (or (pp-find-ref document (pp-ref-number value)) value)))))))
             document))

;;; Objects

(defun ref-text (number version) (format nil "~d ~d R" number version))

(defun load-entry (document ref)
  "ppdoc_load_entry: read the object of REF, which is also returned."
  (let* ((offset (pp-ref-offset ref)) (length (pp-ref-length ref))
         (cursor (cursor-at document offset (and (plusp length) length)))
         (crypt (pp-document-crypt document))
         (name (ref-text (pp-ref-number ref) (pp-ref-version ref))))
    (unless (and cursor (scan-entry-start cursor ref))
      (return-from load-entry (pp-log "invalid ~a offset ~d" name offset)))
    (let ((object (scan-object cursor (make-object-stack)
                               :find-ref (lambda (number) (pp-find-ref document number))
                               :crypt (and crypt (pp-crypt-ref crypt) crypt))))
      (unless object
        (return-from load-entry (pp-log "invalid ~a object at offset ~d" name offset)))
      (setf (pp-ref-length ref) (- (cursor-position cursor) offset))
      (setf (pp-ref-object ref)
            (typecase object
              (pp-dict (let ((start (scan-stream-start cursor)))
                         (if start (make-pp-stream document object start) object)))
              (integer (skip-blanks cursor)
               (if (and (scan-unsigned cursor) (char-octet-p #\R (skip-blanks cursor)))
                   (pp-find-ref document (wrap-unsigned object))
                   object))
              (t object))))))

(defun filter-items (object)
  (typecase object
    (pp-name (list object))
    (pp-array (coerce (pp-array-items object) 'list))))

(defun filter-parameters (object index)
  (of-type pp-dict (typecase object
                     (pp-dict (and (zerop index) object))
                     (pp-array (pp-resolve (pp-array-get object index))))))

(defun read-stream-info (document stream)
  "ppstream_info: the length, filters and key of STREAM."
  (let* ((dict (pp-stream-dict stream)) (length (pp-dict-resolve dict "Length"))
         (external-p (nth-value 1 (pp-dict-get dict "F"))) (own-filter nil)
         (parameters (pp-dict-resolve dict (if external-p "FDecodeParms" "DecodeParms")))
         (known (loop for item in (filter-items
                                   (pp-dict-resolve dict (if external-p "FFilter" "Filter")))
                      for index from 0
                      for kind = (filter-kind item)
                      when kind collect (cons kind (filter-parameters parameters index)))))
    (when (typep length 'unsigned-byte) (setf (pp-stream-length stream) length))
    (loop for (kind . entries) in known
          when (eq kind :crypt)
            do (setf (pp-stream-own-crypt-p stream) t
                     own-filter (of-type pp-name (and entries (pp-dict-get entries "Name")))))
    (setf (pp-stream-external-p stream) external-p
          (pp-stream-filters stream) (mapcar #'car known)
          (pp-stream-parameters stream) (mapcar #'cdr known))
    (let* ((crypt (pp-document-crypt document)) (ref (and crypt (pp-crypt-ref crypt))))
      (when (and ref (not external-p))
        (let ((cipher (if (pp-stream-own-crypt-p stream)
                          (and own-filter
                               (not (pp-name-starts-p own-filter "Identity"))
                               (values (filter-cipher crypt own-filter)))
                          (let ((type (of-type pp-name (pp-dict-get dict "Type"))))
                            (unless (and (pp-crypt-plain-metadata-p crypt)
                                         type
                                         (pp-name-starts-p type "Metadata"))
                              (pp-crypt-stream-cipher crypt))))))
          (when cipher
            (setf (pp-stream-cipher stream) cipher
                  (pp-stream-key stream) (object-key crypt ref cipher))))))))

(defun object-stream-p (ref stream)
  (let ((type (of-type pp-name (pp-dict-get (pp-stream-dict stream) "Type"))))
    (and (pp-stream-p (pp-xref-trailer (pp-ref-xref ref)))
         type
         (pp-name-starts-p type "ObjStm"))))

(defun load-object-stream (document stream xref)
  "Whether all objects in STREAM are fine."
  (let ((count (of-type unsigned-byte (pp-dict-resolve (pp-stream-dict stream) "N")))
        (first (of-type unsigned-byte (pp-dict-resolve (pp-stream-dict stream) "First")))
        (fine t))
    (when (or (null count) (null first) (pp-stream-external-p stream))
      (return-from load-object-stream nil))
    (multiple-value-bind (data failed) (pp-stream-octets stream t)
      (let* ((cursor (make-cursor (if failed (full-buffers data) data)))
             (end (cursor-end cursor)))
        (when (>= first end) (return-from load-object-stream nil))
        (dotimes (i count fine)
          (let* ((number (or (scan-number-after-blanks cursor) (return nil)))
                 (offset (or (scan-number-after-blanks cursor) (return nil)))
                 (ref (pp-sections-find xref number)))
            (flet ((bad (control &rest arguments)
                     (setf fine nil)
                     (apply #'pp-log control arguments)))
              (cond ((or (null ref) (pp-ref-object ref))
                     (bad "invalid compressed object number ~d at position ~d" number i))
                    ((>= (+ first offset) end)
                     (bad "invalid compressed object offset ~d at position ~d" offset i))
                    (t
                     (let ((inner (make-cursor (cursor-bytes cursor) (+ first offset) end)))
                       (skip-blanks inner)
                       (unless (setf (pp-ref-object ref)
                                     (scan-object inner (make-object-stack)
                                                  :find-ref (lambda (n)
                                                              (pp-find-ref document n))))
                         (bad "invalid compressed object ~a at stream offset ~d"
                              (ref-text number 0) offset))))))))))))

(defun offset-refs (document)
  (let ((refs '()))
    (map-xrefs (lambda (xref)
                 (loop for section across (pp-xref-sections xref)
                       do (loop for ref across (pp-section-refs section)
                                when (plusp (pp-ref-offset ref)) do (push ref refs))))
               document)
    (stable-sort (nreverse refs) #'< :key #'pp-ref-offset)))

(defun call-for-first (count refs test function)
  "Call FUNCTION with the first COUNT of REFS for which TEST holds."
  (loop for ref in refs
        while (plusp count)
        when (funcall test ref) do (decf count) (funcall function ref)))

(defun load-entries (document)
  (let ((refs (offset-refs document)) (crypt (pp-document-crypt document))
        (streams 0) (object-streams 0) (indirections 0))
    (labels ((call-with-ref (ref function)
               (when crypt (setf (pp-crypt-ref crypt) ref))
               (prog1 (funcall function)
                 (when crypt (setf (pp-crypt-ref crypt) nil))))
             (stream-p (ref) (pp-stream-p (pp-ref-object ref)))
             (container-p (ref) (and (stream-p ref) (object-stream-p ref (pp-ref-object ref))))
             (info (ref)
               (call-with-ref ref (lambda ()
                                    (read-stream-info document (pp-ref-object ref))))))
      (loop for (ref following) on refs
            unless (pp-ref-object ref)
              do (setf (pp-ref-length ref)
                       (max 0 (- (if following
                                     (pp-ref-offset following)
                                     (length (pp-document-bytes document)))
                                 (pp-ref-offset ref))))
                 (call-with-ref ref (lambda () (load-entry document ref)))
                 (cond ((stream-p ref)
                        (incf streams)
                        (when (container-p ref) (incf object-streams)))
                       ((pp-ref-p (pp-ref-object ref)) (incf indirections))))
      (call-for-first indirections refs
                      (lambda (ref) (pp-ref-p (pp-ref-object ref)))
                      (lambda (ref)
                        (setf (pp-ref-object ref) (pp-ref-object (pp-ref-object ref)))))
      (call-for-first object-streams refs #'container-p
                      (lambda (ref)
                        (info ref)
                        (unless (load-object-stream document (pp-ref-object ref)
                                                    (pp-ref-xref ref))
                          (pp-log "invalid objects stream ~a at offset ~d"
                                  (ref-text (pp-ref-number ref) (pp-ref-version ref))
                                  (pp-ref-offset ref)))))
      (call-for-first streams refs #'stream-p #'info))))

;;; Documents

(defun pp-unlock (document user owner)
  "Try the passwords USER and OWNER if DOCUMENT needs one, and return its status."
  (when (eq :pass (pp-document-status document))
    (setf (pp-document-status document) (open-crypt document user owner))
    (when (member (pp-document-status document) '(:none :done)) (load-entries document)))
  (pp-document-status document))

(defun read-version (bytes)
  "The version in the first ten octets, or NIL."
  (when (and (>= (length bytes) 10)
             (not (mismatch bytes (string-to-octets "%PDF-") :end1 5)))
    (octets-to-latin1 bytes 5 (or (position-if #'blank-octet-p bytes :start 5 :end 9) 9))))

(defun find-xref-offset (bytes)
  "The number after startxref. pplib goes back in steps from the end until it hits a letter."
  (loop for at = (- (length bytes) 10) then (- at 9)
        for step from 1
        while (>= at 0)
        do (let ((c (aref bytes at)))
             (cond ((or (blank-octet-p c) (digit-octet-p c)
                        (find c #.(map 'vector #'char-code "%EOF")))
                    (when (> step 4) (return nil)))
                   ((find c #.(map 'vector #'char-code "startxef"))
                    (let ((end (position 0 bytes :start (1+ at)))
                          (digit (position-if #'digit-octet-p bytes :start (1+ at))))
                      (return (and digit
                                   (or (null end) (< digit end))
                                   (values (parse-digits bytes digit))))))
                   (t (return nil))))))

(defun pp-load-octets (bytes &key (memory-p t))
  "The document in BYTES, or NIL if pplib would not open it. The status of an encrypted document
is :PASS if it needs a password and :FAIL if it cannot be decrypted."
  (let ((document (make-pp-document bytes memory-p))
        (version (read-version bytes)) (offset (find-xref-offset bytes)))
    (when (and version offset)
      (setf (pp-document-version document) version)
      (when (and (load-xref document offset) (pp-document-xref document))
        (resolve-trailers document)
        (pp-unlock document (make-array 0 :element-type 'octet) nil)
        document))))

(defun pp-load-file (path)
  "The document in the file PATH, or NIL."
  (let ((bytes (with-open-file (in path :element-type 'octet :if-does-not-exist nil)
                 (when in
                   (let ((bytes (make-array (file-length in) :element-type 'octet)))
                     (subseq bytes 0 (read-sequence bytes in)))))))
    (and bytes (pp-load-octets bytes :memory-p nil))))

(defun pp-permissions (document)
  (let ((crypt (pp-document-crypt document))) (if crypt (pp-crypt-permissions crypt) -1)))

(defun pp-object-count (document)
  (let ((count 0))
    (map-xrefs (lambda (xref) (incf count (pp-xref-count xref))) document)
    count))

(defun pp-catalog (document) (of-type pp-dict (pp-dict-resolve (pp-trailer document) "Root")))
(defun pp-info (document) (of-type pp-dict (pp-dict-resolve (pp-trailer document) "Info")))

(defun pp-pages (document)
  "The reference to the root of the page tree."
  (let* ((catalog (pp-catalog document))
         (ref (of-type pp-ref (and catalog (pp-dict-get catalog "Pages")))))
    (and ref (pp-dict-p (pp-ref-object ref)) ref)))

(defun page-node (ref)
  "The Kids and Count of a node of the page tree, and whether it is a page. Here the last of the
entries with the same key counts."
  (let ((dict (pp-ref-object ref)) (kids nil) (count 0) (type nil))
    (loop for key across (pp-dict-keys dict) for value across (pp-dict-values dict)
          do (cond ((pp-name-starts-p key "Type") (setf type (of-type pp-name value)))
                   ((pp-name-starts-p key "Count")
                    (setf count (or (of-type unsigned-byte (pp-resolve value)) count)))
                   ((pp-name-starts-p key "Kids")
                    (setf kids (of-type pp-array (pp-resolve value))))))
    (values kids count (and type (pp-name-starts-p type "Page")))))

(defun pp-page-count (document)
  (let ((root (pp-pages document)))
    (if (null root)
        0
        (multiple-value-bind (kids count page-p) (page-node root)
          (cond (kids count) (page-p 1) (t 0))))))

(defun node-ref-p (object)
  (and (pp-ref-p object) (pp-dict-p (pp-ref-object object))))

(defun pp-page (document index)
  "The reference to page INDEX, counted from 1, searched for from the nearer end of the tree."
  (let ((root (pp-pages document)))
    (when root
      (multiple-value-bind (kids count page-p) (page-node root)
        (cond ((null kids) (and page-p (= index 1) root))
              ((<= 1 index count) (find-page kids count index)))))))

(defun find-page (kids count index)
  (let* ((forward-p (<= index (floor count 2)))
         (left (if forward-p index (1+ (- count index))))
         (items (pp-array-items kids)))
    (loop for item across (if forward-p items (reverse items))
          do (unless (node-ref-p item) (return nil))
             (multiple-value-bind (inner inner-count page-p) (page-node item)
               (cond ((null inner)
                      (when (and (= left 1) page-p) (return item))
                      (setf left (wrap-unsigned (1- left))))
                     ((<= left inner-count)
                      (return (find-page inner inner-count
                                         (if forward-p left (1+ (- inner-count left))))))
                     (t (decf left inner-count)))))))

(defun descend-to-page (document ref)
  (loop
    (multiple-value-bind (kids count page-p) (page-node ref)
      (declare (ignore count))
      (cond ((null kids) (return (and page-p ref)))
            ((zerop (pp-array-size kids)) (return (pp-next-page document)))
            (t (let ((items (coerce (pp-array-items kids) 'list)))
                 (unless (node-ref-p (first items)) (return nil))
                 (push items (pp-document-page-stack document))
                 (setf ref (first items))))))))

(defun pp-first-page (document)
  (let ((root (pp-pages document)))
    (when root
      (setf (pp-document-page-stack document) '())
      (descend-to-page document root))))

(defun pp-next-page (document)
  "The page after the one that the last call of this or of PP-FIRST-PAGE returned."
  (with-accessors ((stack pp-document-page-stack)) document
    (loop while stack
          do (pop (first stack))
             (if (first stack)
                 (let ((item (first (first stack))))
                   (return (and (node-ref-p item) (descend-to-page document item))))
                 (pop stack)))))

(defun contents-stream (item)
  (of-type pp-stream (and (pp-ref-p item) (pp-ref-object item))))

(defun pp-first-contents (page)
  (let ((contents (pp-dict-resolve page "Contents")))
    (typecase contents
      (pp-stream contents)
      (pp-array (some #'contents-stream (pp-array-items contents))))))

(defun pp-next-contents (page stream)
  (let ((contents (pp-dict-resolve page "Contents")))
    (when (pp-array-p contents)
      (loop for (item following) on (coerce (pp-array-items contents) 'list)
              thereis (and (eq stream (contents-stream item)) (contents-stream following))))))

(defun pp-rectangle (object)
  "The four numbers of an array of four, as double floats, or NIL."
  (when (and (pp-array-p object) (= 4 (pp-array-size object)))
    (let ((numbers (map 'list #'pp-number (pp-array-items object))))
      (and (every #'identity numbers) numbers))))

(defun pp-box (dict key)
  "The rectangle KEY of the page DICT or of a node above it."
  (loop for steps from 0 below 100000
        while dict
          thereis (pp-rectangle (pp-dict-resolve dict key))
        do (setf dict (of-type pp-dict (pp-dict-resolve dict "Parent")))))
