(in-package #:lisptex.pdfimage)

(defstruct epdf-writer-state
  (obj-map (make-hash-table :test #'eql) :type hash-table)
  (queue-head nil :type list)
  (queue-tail nil :type list))

(defstruct epdf-document
  (filepath "" :type string)
  (parsed nil :type (or null parsed-pdf))
  (pages #() :type simple-vector)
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
  (declare (type epdf-writer-state state)
           (type fixnum src-num dst-num))
  (let ((cell (list (cons src-num dst-num))))
    (if (null (epdf-writer-state-queue-head state))
        (setf (epdf-writer-state-queue-head state) cell
              (epdf-writer-state-queue-tail state) cell)
        (setf (cdr (epdf-writer-state-queue-tail state)) cell
              (epdf-writer-state-queue-tail state) cell))))

(defun dequeue-epdf-obj (state)
  (declare (type epdf-writer-state state))
  (let ((head (epdf-writer-state-queue-head state)))
    (when head
      (let ((item (car head))
            (next (cdr head)))
        (setf (epdf-writer-state-queue-head state) next)
        (when (null next)
          (setf (epdf-writer-state-queue-tail state) nil))
        item))))

(defun collect-pdf-pages (parsed)
  (declare (type parsed-pdf parsed))
  (let* ((trailer (parsed-pdf-trailer parsed))
         (root (parsed-pdf-resolve parsed (pdf-dict-get trailer "Root")))
         (pages-root (when (pdf-dict-p root)
                       (parsed-pdf-resolve parsed (pdf-dict-get root "Pages"))))
         (result nil)
         (visited (make-hash-table :test #'eql)))
    (labels ((walk (node ref-num)
               (when (and ref-num (gethash ref-num visited))
                 (return-from walk))
               (when ref-num
                 (setf (gethash ref-num visited) t))
               (when (pdf-dict-p node)
                 (let ((tp (pdf-dict-get node "Type")))
                   (cond
                     ((and (pdf-name-p tp) (string= (pdf-name-value tp) "Pages"))
                      (let ((kids (parsed-pdf-resolve parsed (pdf-dict-get node "Kids"))))
                        (when (pdf-array-p kids)
                          (loop for kid across (pdf-array-elements kids)
                                for knum = (if (pdf-ref-p kid) (pdf-ref-num kid) nil)
                                for kobj = (parsed-pdf-resolve parsed kid)
                                do (walk kobj knum)))))
                     ((and (pdf-name-p tp) (string= (pdf-name-value tp) "Page"))
                      (push node result)))))))
      (walk pages-root nil))
    (coerce (nreverse result) 'simple-vector)))

(defun lookup-inherited-page-entry (parsed page-dict key &key (resolve t))
  (declare (type parsed-pdf parsed)
           (type pdf-dict page-dict)
           (type string key))
  (let ((cur page-dict)
        (visited (make-hash-table :test #'eq)))
    (loop while (and (pdf-dict-p cur) (not (gethash cur visited)))
          do (setf (gethash cur visited) t)
             (let ((raw (pdf-dict-get cur key)))
               (when raw
                 (return-from lookup-inherited-page-entry
                   (if resolve (parsed-pdf-resolve parsed raw) raw))))
             (let ((parent-ref (pdf-dict-get cur "Parent")))
               (if parent-ref
                   (setf cur (parsed-pdf-resolve parsed parent-ref))
                   (return nil))))))

(defun pdf-number-value (obj)
  (cond
    ((pdf-int-p obj) (coerce (pdf-int-value obj) 'double-float))
    ((pdf-real-p obj) (coerce (pdf-real-value obj) 'double-float))
    (t nil)))

(defun extract-pdf-box (parsed page-dict key)
  (let ((box (lookup-inherited-page-entry parsed page-dict key :resolve t)))
    (when (and (pdf-array-p box) (>= (length (pdf-array-elements box)) 4))
      (let* ((el (pdf-array-elements box))
             (x0 (pdf-number-value (parsed-pdf-resolve parsed (aref el 0))))
             (y0 (pdf-number-value (parsed-pdf-resolve parsed (aref el 1))))
             (x1 (pdf-number-value (parsed-pdf-resolve parsed (aref el 2))))
             (y1 (pdf-number-value (parsed-pdf-resolve parsed (aref el 3)))))
        (when (and x0 y0 x1 y1)
          (list x0 y0 x1 y1))))))

(defun get-pdf-pagebox (parsed page-dict pagebox-spec)
  (let ((box (or (extract-pdf-box parsed page-dict "MediaBox")
                 (list 0.0d0 0.0d0 0.0d0 0.0d0))))
    (when (eq pagebox-spec :media)
      (return-from get-pdf-pagebox box))
    (let ((crop (extract-pdf-box parsed page-dict "CropBox")))
      (when crop (setf box crop)))
    (when (member pagebox-spec '(:crop :none))
      (return-from get-pdf-pagebox box))
    (let ((spec-key (ecase pagebox-spec
                      (:bleed "BleedBox")
                      (:trim "TrimBox")
                      (:art "ArtBox"))))
      (or (extract-pdf-box parsed page-dict spec-key) box))))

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
      (let* ((parsed (parse-pdf bytes))
             (pages (collect-pdf-pages parsed))
             (doc (make-epdf-document :filepath uri
                                      :parsed parsed
                                      :pages pages
                                      :is-mem t
                                      :occurrences 1)))
        (setf (gethash uri table) doc)))
    uri))

(defun ref-epdf-document (context filepath &key (is-mem nil))
  (declare (type image-context context)
           (type string filepath))
  (let* ((table (image-context-epdf-docs context))
         (doc (gethash filepath table)))
    (cond
      (doc
       (unless (epdf-document-parsed doc)
         (when is-mem
           (error 'image-read-error :message "pdf inclusion: memstream document is empty"))
         (let ((parsed (parse-pdf-file filepath)))
           (setf (epdf-document-parsed doc) parsed
                 (epdf-document-pages doc) (collect-pdf-pages parsed))))
       (incf (epdf-document-occurrences doc))
       doc)
      (is-mem
       (error 'image-read-error
              :message (format nil "pdf inclusion: memstream '~A' not initialized" filepath)))
      (t
       (let* ((parsed (handler-case (parse-pdf-file filepath)
                        (error (e)
                          (error 'image-read-error
                                 :message (format nil "pdf inclusion: reading '~A' failed: ~A"
                                                  filepath e)))))
              (pages (collect-pdf-pages parsed))
              (new-doc (make-epdf-document :filepath filepath
                                           :parsed parsed
                                           :pages pages
                                           :is-mem nil
                                           :occurrences 1)))
         (setf (gethash filepath table) new-doc)
         new-doc)))))

(defun unref-epdf-document (context filepath)
  (let ((doc (gethash filepath (image-context-epdf-docs context))))
    (when (and doc (> (epdf-document-occurrences doc) 0))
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

(defun read-pdf-info (idict context)
  (declare (type image-dict idict)
           (type image-context context))
  (let* ((is-mem (eq (image-dict-image-type idict) :pdfmemstream))
         (epdf-doc (ref-epdf-document context (image-dict-filepath idict) :is-mem is-mem))
         (parsed (epdf-document-parsed epdf-doc))
         (found-maj (parsed-pdf-major-version parsed))
         (found-min (parsed-pdf-minor-version parsed))
         (allow-maj (image-dict-pdf-major-version idict))
         (allow-min (image-dict-pdf-minor-version idict)))
    (when (> (+ (* 100 found-maj) found-min) (+ (* 100 allow-maj) allow-min))
      (when (> (image-dict-errorlevel idict) 0)
        (error 'image-format-error
               :message (format nil "PDF inclusion: found PDF version '~D.~D', but at most '~D.~D' allowed"
                                found-maj found-min allow-maj allow-min))))
    (when (and (image-dict-page-name idict) (> (length (image-dict-page-name idict)) 0))
      (error 'image-read-error :message "pdf inclusion: named pages are not supported"))
    (let* ((pages (epdf-document-pages epdf-doc))
           (total (length pages))
           (pnum (image-dict-page-num idict)))
      (setf (image-dict-total-pages idict) total)
      (when (or (<= pnum 0) (> pnum total))
        (error 'image-read-error
               :message (format nil "pdf inclusion: required page '~D' does not exist (total ~D)"
                                pnum total)))
      (let* ((page-dict (aref pages (1- pnum)))
             (box (get-pdf-pagebox parsed page-dict (image-dict-pagebox idict))))
        (destructuring-bind (lx ly rx ry) box
          (let ((xorig (min lx rx))
                (xsize (abs (- rx lx)))
                (yorig (min ly ry))
                (ysize (abs (- ry ly))))
            (setf (image-dict-xsize idict) (bp-to-sp xsize)
                  (image-dict-ysize idict) (bp-to-sp ysize)
                  (image-dict-xorig idict) (bp-to-sp xorig)
                  (image-dict-yorig idict) (bp-to-sp yorig))))
        (let ((rot-obj (lookup-inherited-page-entry parsed page-dict "Rotate" :resolve t)))
          (when (pdf-int-p rot-obj)
            (let ((angle (mod (pdf-int-value rot-obj) 360)))
              (case angle
                (0 (setf (image-dict-rotation idict) 0))
                (90 (setf (image-dict-rotation idict) 3))
                (180 (setf (image-dict-rotation idict) 2))
                (270 (setf (image-dict-rotation idict) 1))))))
        (let ((grp (parsed-pdf-resolve parsed (pdf-dict-get page-dict "Group"))))
          (when (pdf-dict-p grp)
            (setf (image-dict-group-p idict) t)))
        (setf (image-dict-format-data idict) epdf-doc)
        (unless (image-dict-keepopen idict)
          (unref-epdf-document context (image-dict-filepath idict)))
        idict))))

(defun map-epdf-ref (writer state ref)
  (declare (type pdf-writer writer)
           (type epdf-writer-state state)
           (type pdf-ref ref))
  (let* ((src-num (pdf-ref-num ref))
         (obj-map (epdf-writer-state-obj-map state))
         (existing (gethash src-num obj-map)))
    (if existing
        (pdf-ref existing 0)
        (let ((dst-num (pdf-new-objnum writer)))
          (setf (gethash src-num obj-map) dst-num)
          (enqueue-epdf-obj state src-num dst-num)
          (pdf-ref dst-num 0)))))

(defun copy-pdf-object (writer state obj)
  (cond
    ((pdf-ref-p obj)
     (map-epdf-ref writer state obj))
    ((pdf-array-p obj)
     (let* ((els (pdf-array-elements obj))
            (n (length els))
            (out (make-array n)))
       (dotimes (i n)
         (setf (aref out i) (copy-pdf-object writer state (aref els i))))
       (make-pdf-array out)))
    ((pdf-dict-p obj)
     (let ((pairs nil))
       (dolist (pair (pdf-dict-entries obj))
         (push (cons (car pair) (copy-pdf-object writer state (cdr pair))) pairs))
       (make-pdf-dict (nreverse pairs))))
    (t obj)))

(defun copy-pdf-dict-filtering (writer state dict excluded-keys)
  (let ((pairs nil))
    (dolist (pair (pdf-dict-entries dict))
      (unless (member (car pair) excluded-keys :test #'string=)
        (push (cons (car pair) (copy-pdf-object writer state (cdr pair))) pairs)))
    (make-pdf-dict (nreverse pairs))))

(defun stream-recompressible-flate-p (parsed stream)
  (let ((flt (parsed-pdf-resolve parsed (pdf-dict-get (pdf-stream-dict stream) "Filter"))))
    (and (pdf-name-p flt)
         (string= (pdf-name-value flt) "FlateDecode"))))

(defun write-copied-stream (context parsed writer state stream dst-objnum)
  (let* ((sdict (pdf-stream-dict stream))
         (recomp (or (zerop (pdf-writer-compress-level writer))
                     (not (zerop (image-context-recompress context))))))
    (if (and recomp (stream-recompressible-flate-p parsed stream))
        (let* ((decoded (decode-pdf-stream stream))
               (new-dict (copy-pdf-dict-filtering writer state sdict
                                                  '("Filter" "DecodeParms" "Length" "DL"))))
          (pdf-write-stream-object writer
                                   (pdf-stream new-dict decoded :compress :auto)
                                   :objnum dst-objnum))
        (let ((new-dict (copy-pdf-dict-filtering writer state sdict '("Length"))))
          (pdf-write-stream-object writer
                                   (pdf-stream new-dict (pdf-stream-data stream) :compress :never)
                                   :objnum dst-objnum)))))

(defun drain-epdf-refs (context parsed writer state)
  (loop for item = (dequeue-epdf-obj state)
        while item
        do (destructuring-bind (src-num . dst-num) item
             (let ((obj (parsed-pdf-get-object parsed src-num :decode-stream nil)))
               (cond
                 ((pdf-stream-p obj)
                  (write-copied-stream context parsed writer state obj dst-num))
                 ((pdf-ref-p obj)
                  (let ((resolved (parsed-pdf-resolve parsed obj :decode-stream nil)))
                    (if (pdf-stream-p resolved)
                        (write-copied-stream context parsed writer state resolved dst-num)
                        (pdf-write-indirect-object writer
                                                   (copy-pdf-object writer state resolved)
                                                   :objnum dst-num
                                                   :compress-obj t))))
                 (t
                  (pdf-write-indirect-object writer
                                             (copy-pdf-object writer state obj)
                                             :objnum dst-num
                                             :compress-obj t)))))))

(defun concat-stream-list-with-spaces (octet-list)
  (if (null octet-list)
      (make-array 0 :element-type 'octet)
      (let* ((count (length octet-list))
             (total (+ (reduce #'+ octet-list :key #'length) (max 0 (1- count))))
             (out (make-array total :element-type 'octet))
             (pos 0))
        (loop for chunk in octet-list
              for idx from 0
              do (when (> idx 0)
                   (setf (aref out pos) 32)
                   (incf pos))
                 (replace out chunk :start1 pos)
                 (incf pos (length chunk)))
        out)))

(defun write-epdf (context writer idict)
  (declare (type image-context context)
           (type pdf-writer writer)
           (type image-dict idict))
  (let* ((is-mem (eq (image-dict-image-type idict) :pdfmemstream))
         (epdf-doc (ref-epdf-document context (image-dict-filepath idict) :is-mem is-mem))
         (parsed (epdf-document-parsed epdf-doc))
         (state (get-epdf-writer-state epdf-doc writer))
         (pages (epdf-document-pages epdf-doc))
         (pnum (image-dict-page-num idict))
         (suppress (image-context-suppress-optional-info context)))
    (unwind-protect
         (progn
           (when (or (<= pnum 0) (> pnum (length pages)))
             (error 'image-write-error
                    :message (format nil "pdf inclusion: unable to retrieve page '~D'" pnum)))
           (let* ((page-dict (aref pages (1- pnum)))
                  (dict (make-pdf-dict (list (cons "Type" (pdf-name "XObject"))
                                             (cons "Subtype" (pdf-name "Form"))
                                             (cons "FormType" (pdf-int 1))))))
             (maybe-add-img-filename dict context idict)
             (when (zerop (logand suppress +suppress-ptex-pagenumber+))
               (pdf-dict-set dict
                             (pdf-prefix-name context "PTEX_PageNumber" "PTEX.PageNumber")
                             (pdf-int pnum)))
             (when (zerop (logand suppress +suppress-ptex-infodict+))
               (let ((info-obj (parsed-pdf-resolve parsed (pdf-dict-get (parsed-pdf-trailer parsed) "Info"))))
                 (when (pdf-dict-p info-obj)
                   (pdf-dict-set dict
                                 (pdf-prefix-name context "PTEX_InfoDict" "PTEX.InfoDict")
                                 (copy-pdf-object writer state info-obj)))))
             (let ((bbox (if (image-dict-bbox-set-p idict)
                             (let ((bb (image-dict-bbox idict)))
                               (list (sp-to-bp (aref bb 0))
                                     (sp-to-bp (aref bb 1))
                                     (sp-to-bp (aref bb 2))
                                     (sp-to-bp (aref bb 3))))
                             (get-pdf-pagebox parsed page-dict (image-dict-pagebox idict)))))
               (pdf-dict-set dict "BBox"
                             (make-pdf-array (mapcar (lambda (v) (pdf-real v)) bbox))))
             (dolist (key '("Group" "LastModified" "Metadata" "PieceInfo" "SeparationInfo"))
               (let ((val (pdf-dict-get page-dict key)))
                 (when val
                   (pdf-dict-set dict key (copy-pdf-object writer state val)))))
             (let ((res (lookup-inherited-page-entry parsed page-dict "Resources" :resolve nil)))
               (when res
                 (pdf-dict-set dict "Resources" (copy-pdf-object writer state res))))
             (parse-attr-into-dict dict (image-dict-attr idict))
             (let* ((contents-raw (parsed-pdf-resolve parsed (pdf-dict-get page-dict "Contents")
                                                      :decode-stream nil))
                    (recomp (or (zerop (pdf-writer-compress-level writer))
                                (not (zerop (image-context-recompress context))))))
               (cond
                 ((pdf-stream-p contents-raw)
                  (if recomp
                      (let ((decoded (decode-pdf-stream contents-raw)))
                        (pdf-write-stream-object writer
                                                 (pdf-stream dict decoded :compress :auto)
                                                 :objnum (image-dict-objnum idict)))
                      (let* ((sdict (pdf-stream-dict contents-raw))
                             (flt (parsed-pdf-resolve parsed (pdf-dict-get sdict "Filter"))))
                        (when flt
                          (pdf-dict-set dict "Filter" (copy-pdf-object writer state flt))
                          (let ((dp (parsed-pdf-resolve parsed (pdf-dict-get sdict "DecodeParms"))))
                            (when dp
                              (pdf-dict-set dict "DecodeParms" (copy-pdf-object writer state dp)))))
                        (pdf-write-stream-object writer
                                                 (pdf-stream dict (pdf-stream-data contents-raw)
                                                             :compress :never)
                                                 :objnum (image-dict-objnum idict)))))
                 ((pdf-array-p contents-raw)
                  (let ((chunks nil))
                    (loop for el across (pdf-array-elements contents-raw)
                          for stm = (parsed-pdf-resolve parsed el :decode-stream t)
                          when (pdf-stream-p stm)
                            do (push (pdf-stream-data stm) chunks))
                    (let ((joined (concat-stream-list-with-spaces (nreverse chunks))))
                      (pdf-write-stream-object writer
                                               (pdf-stream dict joined :compress :auto)
                                               :objnum (image-dict-objnum idict)))))
                 (t
                  (pdf-write-stream-object writer
                                           (pdf-stream dict (make-array 0 :element-type 'octet)
                                                       :compress :auto)
                                           :objnum (image-dict-objnum idict)))))
             (drain-epdf-refs context parsed writer state)
             (image-dict-objnum idict)))
      (unless (image-dict-keepopen idict)
        (unref-epdf-document context (image-dict-filepath idict))))))

(defun write-epdf-object (context writer idict src-objnum)
  (declare (type image-context context)
           (type pdf-writer writer)
           (type image-dict idict)
           (type (integer 1 *) src-objnum))
  (unless (member (image-dict-image-type idict) '(:pdf :pdfmemstream))
    (error 'image-write-error :message "write-epdf-object: image is not a PDF document"))
  (let* ((is-mem (eq (image-dict-image-type idict) :pdfmemstream))
         (epdf-doc (ref-epdf-document context (image-dict-filepath idict) :is-mem is-mem))
         (parsed (epdf-document-parsed epdf-doc))
         (state (get-epdf-writer-state epdf-doc writer)))
    (unwind-protect
         (let ((obj (parsed-pdf-get-object parsed src-objnum :decode-stream nil)))
           (when (pdf-null-p obj)
             (return-from write-epdf-object 0))
           (let ((ref (map-epdf-ref writer state (pdf-ref src-objnum 0))))
             (drain-epdf-refs context parsed writer state)
             (pdf-ref-num ref)))
      (unless (image-dict-keepopen idict)
        (unref-epdf-document context (image-dict-filepath idict))))))

(defun write-pdfstream (context writer idict)
  (declare (ignore context)
           (type pdf-writer writer)
           (type image-dict idict))
  (let ((dict (make-pdf-dict nil)))
    (unless (image-dict-notype idict)
      (pdf-dict-set dict "Type" (pdf-name "XObject"))
      (pdf-dict-set dict "Subtype" (pdf-name "Form"))
      (pdf-dict-set dict "FormType" (pdf-int 1)))
    (unless (image-dict-nobbox idict)
      (let ((bb (image-dict-bbox idict)))
        (pdf-dict-set dict "BBox"
                      (pdf-array (pdf-real (sp-to-bp (aref bb 0)))
                                 (pdf-real (sp-to-bp (aref bb 1)))
                                 (pdf-real (sp-to-bp (aref bb 2)))
                                 (pdf-real (sp-to-bp (aref bb 3)))))))
    (parse-attr-into-dict dict (image-dict-attr idict))
    (let ((payload (or (image-dict-stream-data idict)
                       (make-array 0 :element-type 'octet))))
      (pdf-write-stream-object writer
                               (pdf-stream dict payload :compress :auto)
                               :objnum (image-dict-objnum idict))
      (image-dict-objnum idict))))
