(in-package #:lisptex.pdfimage)

;;; Pages of other PDF files, as in pdftoepdf.c: everything a page refers to is copied token by
;;; token, with names and strings as they are written in the file.

(defstruct epdf-writer-state
  "What has been copied from a document into the file of one writer. The queue has the references
whose objects are still to be written, with their new numbers."
  (obj-map (make-hash-table :test #'eql) :type hash-table)
  (queue-head nil :type list)
  (queue-tail nil :type list))

(defstruct epdf-document
  (filepath "" :type string)
  (parsed nil :type (or null pp-document))
  (is-mem nil :type boolean)
  (occurrences 0 :type fixnum)
  (writer-states (make-hash-table :test #'eq) :type hash-table))

(defun get-epdf-writer-state (epdf-doc writer)
  (declare (type epdf-document epdf-doc)
           (type pdf-writer writer))
  (or (gethash writer (epdf-document-writer-states epdf-doc))
      (setf (gethash writer (epdf-document-writer-states epdf-doc))
            (make-epdf-writer-state))))

(defun enqueue-epdf-obj (state src-num dst-num)
  (declare (type epdf-writer-state state))
  (let ((cell (list (cons src-num dst-num))))
    (if (null (epdf-writer-state-queue-head state))
        (setf (epdf-writer-state-queue-head state) cell)
        (setf (cdr (epdf-writer-state-queue-tail state)) cell))
    (setf (epdf-writer-state-queue-tail state) cell)))

(defun dequeue-epdf-obj (state)
  (declare (type epdf-writer-state state))
  (pop (epdf-writer-state-queue-head state)))

;;; Opening documents

(defun djb2-hex (bytes)
  (declare (type octet-vector bytes))
  (let ((h 5381))
    (dotimes (i (length bytes))
      (setf h (logand #xFFFFFFFFFFFFFFFF (+ (+ (ash h 5) h) (aref bytes i)))))
    (format nil "~(~X~)" h)))

(defun register-pdf-memstream (context bytes &optional (file-id "mem"))
  (declare (type image-context context)
           (type octet-vector bytes)
           (type string file-id))
  (let* ((uri (format nil "~A~A~A" *pdf-memstream-prefix* file-id (djb2-hex bytes)))
         (table (image-context-epdf-docs context)))
    (unless (gethash uri table)
      (setf (gethash uri table)
            (make-epdf-document :filepath uri
                                :parsed (or (pp-load-octets bytes)
                                            (error 'image-read-error
                                                   :message "pdf inclusion: reading pdf Stream failed"))
                                :is-mem t
                                :occurrences 1)))
    uri))

(defun unlock-document (document path user owner)
  "Try the passwords, strings or NIL, if DOCUMENT is encrypted."
  (flet ((locked-p () (member (pp-document-status document) '(:pass :fail)))
         (octets (password) (and password (ascii-octets password)))
         (fail (reason)
           (error 'image-read-error
                  :message (format nil "pdf inclusion: the pdf file '~A' is encrypted, ~A"
                                   path reason))))
    (when (and (locked-p) (null user)) (fail "passwords wrong"))
    (when (locked-p) (pp-unlock document (octets user) nil))
    (when (and (locked-p) owner) (pp-unlock document nil (octets owner)))
    (when (locked-p) (fail "provide proper passwords"))
    document))

(defun open-pdf-file (path user owner)
  (unlock-document (or (pp-load-file path)
                       (error 'image-read-error
                              :message (format nil "pdf inclusion: reading '~A' failed" path)))
                   path user owner))

(defun ref-epdf-document (context idict)
  "The document of IDICT, opened if it is not open. UNREF-EPDF-DOCUMENT closes it again."
  (let* ((filepath (image-dict-filepath idict))
         (memory-p (eq (image-dict-image-type idict) :pdfmemstream))
         (table (image-context-epdf-docs context))
         (doc (or (gethash filepath table)
                  (if memory-p
                      (error 'image-read-error
                             :message (format nil "pdf inclusion: memstream '~A' not initialized"
                                              filepath))
                      (make-epdf-document :filepath filepath)))))
    (unless (epdf-document-parsed doc)
      (when memory-p
        (error 'image-read-error :message "pdf inclusion: memstream document is empty"))
      (setf (epdf-document-parsed doc)
            (open-pdf-file filepath (image-dict-user-password idict)
                           (image-dict-owner-password idict))))
    (setf (gethash filepath table) doc)
    (incf (epdf-document-occurrences doc))
    doc))

(defun unref-epdf-document (context filepath)
  (let ((doc (gethash filepath (image-context-epdf-docs context))))
    (when (and doc (plusp (epdf-document-occurrences doc)))
      (decf (epdf-document-occurrences doc))
      (when (and (zerop (epdf-document-occurrences doc))
                 (not (epdf-document-is-mem doc)))
        (setf (epdf-document-parsed doc) nil)))))

(defun epdf-free (context)
  (declare (type image-context context))
  (clrhash (image-context-epdf-docs context)))

(defun flush-pdf-info (context idict)
  (when (and (image-dict-keepopen idict) (image-dict-filepath idict))
    (unref-epdf-document context (image-dict-filepath idict))))

;;; Reading the size of a page

(defun find-page-dict (document number)
  "The dictionary of page NUMBER, counted from 1."
  (loop for ref = (pp-first-page document) then (pp-next-page document)
        for i from 1
        while ref
        when (= i number) return (pp-ref-object ref)))

(defun get-pdf-pagebox (page pagebox-spec)
  (let ((box (or (pp-box page "MediaBox") (list 0.0d0 0.0d0 0.0d0 0.0d0))))
    (unless (eq pagebox-spec :media)
      (setf box (or (pp-box page "CropBox") box))
      (let ((key (ecase pagebox-spec
                   ((:crop :none) nil)
                   (:bleed "BleedBox") (:trim "TrimBox") (:art "ArtBox"))))
        (when key (setf box (or (pp-box page key) box)))))
    box))

(defun version-digit (version index)
  (if (< index (length version)) (- (char-code (char version index)) 48) -48))

(defun check-pdf-version (context idict document)
  (let* ((version (pp-document-version document))
         (major (version-digit version 0))
         (minor (version-digit version 2))
         (allowed-major (image-dict-pdf-major-version idict))
         (allowed-minor (image-dict-pdf-minor-version idict)))
    (when (> (+ (* 100 major) minor) (+ (* 100 allowed-major) allowed-minor))
      (let ((text (format nil "PDF inclusion: found PDF version '~D.~D', but at most version '~D.~D' allowed"
                          major minor allowed-major allowed-minor)))
        (if (plusp (image-dict-errorlevel idict))
            (error 'image-format-error :message text)
            (warn-about-image context "pdf inclusion" "~A" text))))))

(defun read-page-rotation (context idict page)
  (let ((angle (of-type integer (pp-dict-get page "Rotate"))))
    (when angle
      (let ((turns (position (mod angle 360) '(0 270 180 90))))
        (if turns
            (setf (image-dict-rotation idict) turns)
            (warn-about-image context "pdf inclusion"
                              "/Rotate parameter in PDF file not multiple of 90 degrees"))))))

(defun read-pdf-info (idict context)
  (declare (type image-dict idict)
           (type image-context context))
  (let* ((document (epdf-document-parsed (ref-epdf-document context idict)))
         (total (pp-page-count document))
         (number (image-dict-page-num idict)))
    (check-pdf-version context idict document)
    (setf (image-dict-total-pages idict) total)
    (when (plusp (length (image-dict-page-name idict)))
      (error 'image-read-error :message "pdf inclusion: named pages are not supported"))
    (unless (<= 1 number total)
      (error 'image-read-error
             :message (format nil "pdf inclusion: required page '~D' does not exist" number)))
    (let ((page (find-page-dict document number)))
      (unless page
        (error 'image-read-error
               :message (format nil "pdf inclusion: unable to retrive dictionary for page '~D'"
                                number)))
      (destructuring-bind (lx ly rx ry) (get-pdf-pagebox page (image-dict-pagebox idict))
        (setf (image-dict-xsize idict) (bp-to-sp (abs (- rx lx)))
              (image-dict-ysize idict) (bp-to-sp (abs (- ry ly)))
              (image-dict-xorig idict) (bp-to-sp (min lx rx))
              (image-dict-yorig idict) (bp-to-sp (min ly ry))))
      (read-page-rotation context idict page)
      (when (of-type pp-dict (pp-dict-get page "Group"))
        (setf (image-dict-group-p idict) t)))
    (setf (image-dict-format-data idict)
          (gethash (image-dict-filepath idict) (image-context-epdf-docs context)))
    (unless (image-dict-keepopen idict)
      (unref-epdf-document context (image-dict-filepath idict)))
    idict))

;;; Copying objects

(defun map-epdf-ref (writer state ref)
  "The number the object of REF has in the file of WRITER."
  (let* ((number (pp-ref-number ref)) (obj-map (epdf-writer-state-obj-map state)))
    (when (zerop number)
      (error 'image-write-error :message "pdf inclusion: reference to invalid object (broken pdf)"))
    (or (gethash number obj-map)
        (let ((new (pdf-new-objnum writer)))
          (setf (gethash number obj-map) new)
          (enqueue-epdf-obj state number new)
          new))))

(defun string-token (string)
  (destructuring-bind (open close)
      (ecase (pp-string-kind string)
        (:plain '((40) (41)))
        (:base16 '((60) (62)))
        (:base85 '((60 126) (126 62))))
    (concatenate 'octet-vector open (pp-string-data string) close)))

(defun wrap-int (n) (- (ldb (byte 32 0) (+ n #x80000000)) #x80000000))

(defun copy-object (tokens writer state object)
  (flet ((copy (item) (copy-object tokens writer state item)))
    (etypecase object
      (null)
      ((eql :null) (add-raw-token tokens "null"))
      ((eql :true) (add-raw-token tokens "true"))
      ((eql :false) (add-raw-token tokens "false"))
      (integer (add-integer-token tokens (wrap-int object)))
      (double-float (add-real-token tokens object))
      (pp-name (add-name-token tokens (pp-name-data object)))
      (pp-string (add-raw-token tokens (string-token object)))
      (pp-array (open-array tokens)
       (map nil #'copy (pp-array-items object))
       (close-array tokens))
      (pp-dict (open-dictionary tokens)
       (copy-entries tokens writer state object)
       (close-dictionary tokens))
      (pp-ref (add-reference-token tokens (map-epdf-ref writer state object))))))

(defun copy-entries (tokens writer state dict &optional omitted)
  (loop for key across (pp-dict-keys dict) for value across (pp-dict-values dict)
        unless (member (pp-name-data key) omitted :test #'string=)
          do (add-name-token tokens (pp-name-data key))
             (copy-object tokens writer state value)))

(defun stream-text (stream decode-p)
  "The data of STREAM. LuaTeX gets nothing if a filter fails."
  (multiple-value-bind (data failed) (pp-stream-octets stream decode-p)
    (if failed (make-array 0 :element-type 'octet) data)))

(defun recompress-p (context writer)
  (or (zerop (pdf-writer-compress-level writer))
      (plusp (image-context-recompress context))))

(defun copy-stream (context tokens writer state stream)
  (let* ((dict (pp-stream-dict stream))
         (filter (of-type pp-name (pp-dict-get dict "Filter"))))
    (open-dictionary tokens)
    (cond ((and (recompress-p context writer)
                filter
                (member (pp-name-data filter)
                        '("ASCIIHexDecode" "ASCII85Decode" "RunLengthDecode" "FlateDecode"
                          "LZWDecode")
                        :test #'string=))
           (copy-entries tokens writer state dict '("Filter" "DecodeParms" "Length" "DL"))
           (finish-tokens-stream tokens (stream-text stream t) :deflate t))
          (t (copy-entries tokens writer state dict)
             (finish-tokens-stream tokens (stream-text stream nil))))))

(defun write-copied-object (context writer state number object)
  (if (typep object 'pp-stream)
      (write-tokens-object writer number nil
                           (lambda (tokens) (copy-stream context tokens writer state object)))
      (write-tokens-object writer number 2
                           (lambda (tokens) (copy-object tokens writer state object)))))

(defun drain-epdf-refs (context document writer state)
  (loop for item = (dequeue-epdf-obj state)
        while item
        do (destructuring-bind (source . number) item
             (let ((ref (pp-find-ref document source)))
               (if ref
                   (write-copied-object context writer state number (pp-ref-object ref))
                   (warn-about-image context "pdf inclusion"
                                     "ignoring missing object ~D, case 1~%" source))))))

;;; Writing a page

(defun find-resources (page)
  "The resources of PAGE and whether it has any. LuaTeX follows /Parent only once if it is a
reference, as it should be."
  (multiple-value-bind (resources found) (pp-dict-resolve page "Resources")
    (loop with node = (pp-dict-resolve page "Parent")
          until (or found (not (typep node 'pp-dict)))
          do (multiple-value-setq (resources found) (pp-dict-resolve node "Resources"))
             (setf node (pp-dict-get node "Parent")))
    (values resources found)))

(defun bbox-points (idict)
  (map 'list #'sp-to-bp (image-dict-bbox idict)))

(defun add-bbox (tokens numbers)
  (add-name-token tokens "BBox")
  (open-array tokens)
  (dolist (number numbers) (add-real-token tokens number))
  (close-array tokens))

(defun add-page-origin (tokens context writer state document idict)
  (let ((suppress (image-context-suppress-optional-info context)))
    (add-file-name tokens context idict)
    (when (zerop (logand suppress +suppress-ptex-pagenumber+))
      (add-entry-tokens tokens (pdf-prefix-name context "PTEX_PageNumber" "PTEX.PageNumber")
                        :integer (image-dict-page-num idict)))
    (let ((info (pp-info document)))
      (when (and info (zerop (logand suppress +suppress-ptex-infodict+)))
        (add-name-token tokens (pdf-prefix-name context "PTEX_InfoDict" "PTEX.InfoDict"))
        (copy-object tokens writer state info)))))

(defun add-page-entries (tokens context writer state page)
  (let ((metadata (pp-dict-get page "Metadata")))
    (when (and metadata (not (typep metadata 'pp-ref)))
      (warn-about-image context "pdf inclusion" "/Metadata must be indirect object")))
  (dolist (key '("Group" "LastModified" "Metadata" "PieceInfo" "SeparationInfo"))
    (multiple-value-bind (value found) (pp-dict-get page key)
      (when found
        (add-name-token tokens key)
        (copy-object tokens writer state value))))
  (multiple-value-bind (resources found) (find-resources page)
    (cond (found (add-name-token tokens "Resources")
                 (copy-object tokens writer state resources))
          (t (warn-about-image context "pdf inclusion" "Page /Resources missing")))))

(defun joined-contents (array)
  "The data of the streams in ARRAY with spaces between them."
  (let ((parts (loop for item across (pp-array-items array)
                     for stream = (loop for object = item then (pp-ref-object object)
                                        while (typep object 'pp-ref)
                                        finally (return object))
                     when (typep stream 'pp-stream) collect (stream-text stream t))))
    (apply #'concatenate 'octet-vector
           (loop for (part . more) on parts
                 collect part when more collect '(32)))))

(defun processed-contents (context stream)
  "copyStreamStream for the contents of a page: as many octets as STREAM has, whatever the hook
returns. LuaTeX reads on in its memory if that is shorter; here it is filled up with zeros."
  (multiple-value-bind (data failed) (pp-stream-octets stream t)
    (let ((hook (image-context-content-hook context)))
      (cond (failed (stream-text stream t))
            ((null hook) data)
            (t (replace (make-array (length data) :element-type 'octet :initial-element 0)
                        (funcall hook data)))))))

(defun finish-with-contents (tokens context writer state page)
  (let ((contents (pp-dict-resolve page "Contents")))
    (typecase contents
      (pp-stream
       (let ((dict (pp-stream-dict contents)))
         (multiple-value-bind (length length-p) (pp-dict-resolve dict "Length")
           (cond ((recompress-p context writer)
                  (finish-tokens-stream tokens (processed-contents context contents) :deflate t))
                 ((not length-p)
                  (finish-tokens-stream tokens (stream-text contents t) :deflate t))
                 (t
                  (add-name-token tokens "Length")
                  (copy-object tokens writer state length)
                  (multiple-value-bind (filter filter-p) (pp-dict-resolve dict "Filter")
                    (when filter-p
                      (add-name-token tokens "Filter")
                      (copy-object tokens writer state filter)))
                  (finish-tokens-stream tokens (stream-text contents nil)))))))
      (pp-array (finish-tokens-stream tokens (joined-contents contents) :deflate t))
      (t (finish-tokens-stream tokens (make-array 0 :element-type 'octet) :deflate t)))))

(defun call-with-epdf (context idict writer function)
  "Call FUNCTION with the document of IDICT and what has been copied from it."
  (let ((doc (ref-epdf-document context idict)))
    (unwind-protect
         (funcall function (epdf-document-parsed doc) (get-epdf-writer-state doc writer))
      (unless (image-dict-keepopen idict)
        (unref-epdf-document context (image-dict-filepath idict))))))

(defun write-epdf (context writer idict)
  (declare (type image-context context)
           (type pdf-writer writer)
           (type image-dict idict))
  (call-with-epdf
   context idict writer
   (lambda (document state)
     (let ((page (or (find-page-dict document (image-dict-page-num idict))
                     (error 'image-write-error
                            :message (format nil "pdf inclusion: unable to retrive dictionary for page '~D'"
                                             (image-dict-page-num idict))))))
       (with-image-tokens (tokens writer idict "Form")
         (add-entry-tokens tokens "FormType" :integer 1)
         (add-page-origin tokens context writer state document idict)
         (add-bbox tokens (if (image-dict-bbox-set-p idict)
                              (bbox-points idict)
                              (get-pdf-pagebox page (image-dict-pagebox idict))))
         (add-page-entries tokens context writer state page)
         (add-attributes tokens (image-dict-attr idict))
         (finish-with-contents tokens context writer state page))
       (drain-epdf-refs context document writer state)
       (image-dict-objnum idict)))))

(defun write-epdf-object (context writer idict src-objnum)
  "Copy object SRC-OBJNUM of the document of IDICT and return its new number, 0 if there is no
such object."
  (declare (type image-context context)
           (type pdf-writer writer)
           (type image-dict idict)
           (type (integer 1 *) src-objnum))
  (unless (member (image-dict-image-type idict) '(:pdf :pdfmemstream))
    (error 'image-write-error :message "write-epdf-object: image is not a PDF document"))
  (call-with-epdf
   context idict writer
   (lambda (document state)
     (let ((ref (pp-find-ref document src-objnum)))
       (cond (ref (let ((number (pdf-new-objnum writer)))
                    (write-copied-object context writer state number (pp-ref-object ref))
                    (drain-epdf-refs context document writer state)
                    number))
             (t (warn-about-image context "pdf inclusion"
                                  "ignoring missing image ~D, case 1~%" src-objnum)
                0))))))

(defun write-pdfstream (context writer idict)
  (declare (ignore context)
           (type pdf-writer writer)
           (type image-dict idict))
  (with-image-tokens (tokens writer idict (if (image-dict-notype idict) nil "Form"))
    (unless (image-dict-notype idict) (add-entry-tokens tokens "FormType" :integer 1))
    (unless (image-dict-nobbox idict) (add-bbox tokens (bbox-points idict)))
    (add-attributes tokens (image-dict-attr idict))
    (finish-tokens-stream tokens
                          (or (image-dict-stream-data idict) (make-array 0 :element-type 'octet))
                          :deflate (not (image-dict-nolength idict)))))
