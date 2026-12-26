(in-package :lisptex.harness)

(defun pdf-basename (name)
  (let ((slash (position #\/ name :from-end t)))
    (if slash (subseq name (1+ slash)) name)))

(defun trailer-id (directory name)
  "The /ID LuaTeX and pdfTeX give to the file NAME written in DIRECTORY at the pinned time."
  (format nil "~{~2,'0X~}"
          (coerce (sb-md5:md5sum-string (format nil "20010909T014640Z~A/~A"
                                                directory (pdf-basename name))
                                        :external-format :utf-8)
                  'list)))

(defun find-octets (needle octets start)
  (declare (type octets needle octets) (type fixnum start) (optimize speed))
  (loop with first = (aref needle 0)
        for index of-type fixnum from start to (- (length octets) (length needle))
        when (and (= first (aref octets index))
                  (loop for offset of-type fixnum from 1 below (length needle)
                        always (= (aref needle offset) (aref octets (+ index offset)))))
          return index))

(defun mask-trailer-id (octets directory name)
  "Zero the /ID in OCTETS if it is the one that belongs to DIRECTORY and NAME. Any other stays."
  (let ((id (sb-ext:string-to-octets (trailer-id directory name) :external-format :latin-1))
        (octets (copy-seq octets)))
    (loop for index = (find-octets id octets 0) then (find-octets id octets index)
          while index
          do (fill octets (char-code #\0) :start index :end (+ index (length id))))
    octets))

(defstruct pdf
  (objects nil :type hash-table)
  (trailer nil :type list)
  (pages '() :type list)
  (version "" :type string)
  (warnings nil :type boolean))

(defun load-pdf (path prefix)
  "Read the objects of the file PATH through qpdf, which writes the decoded streams to files whose
names begin with PREFIX."
  (multiple-value-bind (text code)
      (tool-text (list "qpdf" "--json=2" "--json-stream-data=file"
                       (format nil "--json-stream-prefix=~A" prefix)
                       "--decode-level=generalized" path)
                 :accept '(0 3))
    (let* ((json (parse-json (coerce text 'simple-string)))
           (qpdf (json-get json "qpdf"))
           (objects (make-hash-table :test #'equal))
           (trailer nil))
      (loop for (key . object) in (cdr (aref qpdf 1))
            do (if (string= key "trailer")
                   (setf trailer (json-get object "value"))
                   (setf (gethash (subseq key 4) objects) object)))
      (make-pdf :objects objects :trailer trailer
                :pages (map 'list (lambda (page) (json-get page "object")) (json-get json "pages"))
                :version (json-get (aref qpdf 0) "pdfversion")
                :warnings (= code 3)))))

(defun reference-p (value)
  (and (stringp value)
       (uiop:string-suffix-p value " R")
       (digit-char-p (char value 0))))

;;; Content streams

(defun pdf-space-p (character)
  (member (char-code character) '(0 9 10 12 13 32)))

(defun pdf-delimiter-p (character)
  (find character "()<>[]{}/%"))

(defun content-token-end (text start)
  "End of the token of the content stream TEXT that begins at START."
  (let ((end (length text)))
    (flet ((regular (from)
             (or (position-if (lambda (c) (or (pdf-space-p c) (pdf-delimiter-p c))) text :start from)
                 end))
           (after (needle from)
             (let ((found (search needle text :start2 from)))
               (if found (+ found (length needle)) end))))
      (case (char text start)
        (#\( (loop with depth = 0
                   for index from start below end
                   for character = (char text index)
                   do (case character
                        (#\\ (incf index))
                        (#\( (incf depth))
                        (#\) (when (zerop (decf depth)) (return (1+ index)))))
                   finally (return end)))
        (#\< (if (eql #\< (and (< (1+ start) end) (char text (1+ start))))
                 (+ start 2)
                 (after ">" start)))
        (#\> (min end (+ start (if (eql #\> (and (< (1+ start) end) (char text (1+ start)))) 2 1))))
        ((#\[ #\] #\{ #\} #\)) (1+ start))
        (#\/ (regular (1+ start)))
        (#\% (or (position #\Newline text :start start) end))
        (t (regular start))))))

(defun operator-token-p (token)
  (let ((first (char token 0)))
    (and (or (alpha-char-p first) (find first "'\""))
         (not (member token '("true" "false" "null" "BI") :test #'string=)))))

(defun inline-image-end (text start)
  (or (loop for found = (search "EI" text :start2 start) then (search "EI" text :start2 (1+ found))
            while found
            when (and (pdf-space-p (char text (1- found)))
                      (or (= (+ found 2) (length text)) (pdf-space-p (char text (+ found 2)))))
              return (+ found 2))
      (length text)))

(defun content-operators (text)
  "The operators of a content stream, each a string with its operands before it."
  (let ((operators '())
        (operands '())
        (position 0))
    (flet ((finish ()
             (when operands
               (push (format nil "~{~A~^ ~}" (nreverse operands)) operators)
               (setf operands '()))))
      (loop
        (setf position (position-if-not #'pdf-space-p text :start position))
        (unless position (return))
        (let* ((end (content-token-end text position))
               (token (subseq text position end)))
          (setf position end)
          (unless (char= #\% (char token 0))
            (push token operands)
            (when (string= token "ID")
              (setf position (inline-image-end text end))
              (push (subseq text end position) operands))
            (when (operator-token-p token) (finish)))))
      (finish))
    (nreverse operators)))

;;; Differences

(defstruct difference
  (path "" :type string)
  (summary "" :type string)
  (script '() :type list))

(defparameter *difference-limit* 12
  "How many structural differences of a file are described. All are counted.")

(defun brief (value)
  (let ((text (with-output-to-string (stream)
                (labels ((show (value)
                           (cond ((json-dict-p value)
                                  (write-string "<<" stream)
                                  (loop for (key . item) in (cdr value)
                                        do (format stream " ~A " key) (show item))
                                  (write-string " >>" stream))
                                 ((stringp value) (write-string value stream))
                                 ((vectorp value)
                                  (write-string "[" stream)
                                  (loop for item across value do (write-char #\Space stream) (show item))
                                  (write-string " ]" stream))
                                 ((consp value) (write-string (cdr value) stream))
                                 (t (format stream "~(~A~)" value)))))
                  (show value)))))
    (if (> (length text) 160) (concatenate 'string (subseq text 0 157) "...") text)))

(defparameter *ignored-trailer-keys*
  '("/Size" "/Prev" "/XRefStm" "/Type" "/Index" "/W" "/Length" "/Filter" "/DecodeParms")
  "What only describes the cross-reference data of a file.")

(defun content-stream-p (path dictionary)
  (or (search "/Contents" path)
      (search "/CharProcs/" path)
      (equal "/Form" (json-get dictionary "/Subtype"))
      (json-get dictionary "/PatternType")))

(defun printable-text-p (octets)
  (every (lambda (octet) (or (<= 32 octet 126) (member octet '(9 10 13)))) octets))

(defun stream-difference (path dictionary left right)
  "How the decoded streams LEFT and RIGHT differ, or NIL if only the spacing of operators does."
  (let ((offset (mismatch left right)))
    (cond ((null offset) nil)
          ((content-stream-p path dictionary)
           (let* ((left (content-operators (octets-text left)))
                  (right (content-operators (octets-text right)))
                  (index (mismatch left right :test #'string=)))
             (when index
               (make-difference :path path
                                :summary (format nil "operator ~D: ~A / ~A" (1+ index)
                                                 (brief (or (nth index left) "end of stream"))
                                                 (brief (or (nth index right) "end of stream")))
                                :script (diff-lines left right)))))
          ((and (printable-text-p left) (printable-text-p right))
           (make-difference :path path :summary "text of the stream"
                            :script (diff-lines (split-lines (octets-text left))
                                                (split-lines (octets-text right)))))
          (t (make-difference :path path
                              :summary (format nil "stream data: ~D and ~D octets, first difference at ~D"
                                               (length left) (length right) offset))))))

(defun compare-structure (left right)
  "Match the objects of two PDF files one to one, whatever their numbers, beginning with the pages.
Return the first differences and how many there are."
  (let ((differences '())
        (count 0)
        (left-partners (make-hash-table :test #'equal))
        (right-partners (make-hash-table :test #'equal))
        (queue '())
        (next '()))
    (labels ((note (difference)
               (incf count)
               (when (<= count *difference-limit*) (push difference differences)))
             (differ (path left right)
               (note (make-difference :path path :summary (format nil "~A / ~A" (brief left)
                                                                  (brief right)))))
             (pair (a b path)
               (let ((partner (gethash a left-partners))
                     (owner (gethash b right-partners)))
                 (cond ((and (null partner) (null owner))
                        (setf (gethash a left-partners) b
                              (gethash b right-partners) a)
                        (push (list a b path) next))
                       ((not (equal partner b))
                        (note (make-difference
                               :path path
                               :summary (format nil "~A and ~A are not the same object" a b)))))))
             (walk-dictionaries (a b path ignored)
               (let ((keys (remove-duplicates (mapcar #'car (append (cdr a) (cdr b)))
                                              :test #'string= :from-end t)))
                 (dolist (key keys)
                   (unless (member key ignored :test #'string=)
                     (let ((in-a (assoc key (cdr a) :test #'string=))
                           (in-b (assoc key (cdr b) :test #'string=))
                           (path (concatenate 'string path key)))
                       (if (and in-a in-b)
                           (walk (cdr in-a) (cdr in-b) path)
                           (differ path (if in-a (cdr in-a) "missing")
                                   (if in-b (cdr in-b) "missing"))))))))
             (walk (a b path)
               (cond ((and (reference-p a) (reference-p b)) (pair a b path))
                     ((and (json-dict-p a) (json-dict-p b)) (walk-dictionaries a b path '()))
                     ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
                      (if (= (length a) (length b))
                          (loop for x across a
                                for y across b
                                for index from 0
                                do (walk x y (format nil "~A[~D]" path index)))
                          (note (make-difference
                                 :path path
                                 :summary (format nil "~D and ~D elements: ~A / ~A" (length a)
                                                  (length b) (brief a) (brief b))))))
                     ((not (equal a b)) (differ path a b))))
             (visit (a b path)
               (let* ((a (gethash a (pdf-objects left)))
                      (b (gethash b (pdf-objects right)))
                      (a-stream (json-get a "stream"))
                      (b-stream (json-get b "stream")))
                 (cond ((and a-stream b-stream)
                        (let ((dictionary (json-get a-stream "dict")))
                          (walk-dictionaries dictionary (json-get b-stream "dict") path '("/Length"))
                          (let ((difference (stream-difference
                                             path dictionary
                                             (read-file-octets (json-get a-stream "datafile"))
                                             (read-file-octets (json-get b-stream "datafile")))))
                            (when difference (note difference)))))
                       ((or a-stream b-stream)
                        (differ path (if a-stream "a stream" "no stream")
                                (if b-stream "a stream" "no stream")))
                       (t (walk (or (json-get a "value") :null) (or (json-get b "value") :null)
                                path))))))
      (unless (string= (pdf-version left) (pdf-version right))
        (differ "version" (pdf-version left) (pdf-version right)))
      (unless (= (length (pdf-pages left)) (length (pdf-pages right)))
        (note (make-difference :path "pages" :summary (format nil "~D / ~D pages"
                                                              (length (pdf-pages left))
                                                              (length (pdf-pages right))))))
      (loop for a in (pdf-pages left)
            for b in (pdf-pages right)
            for number from 1
            do (pair a b (format nil "page ~D" number)))
      (walk-dictionaries (pdf-trailer left) (pdf-trailer right) "trailer" *ignored-trailer-keys*)
      (loop while (or queue next)
            do (unless queue
                 (setf queue (nreverse next)
                       next '()))
               (apply #'visit (pop queue))))
    (values (nreverse differences) count)))
