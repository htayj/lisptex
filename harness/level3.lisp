(in-package :lisptex.harness)

(deftype verdict () '(member :identical :same-structure :same-pixels :different))

(defparameter *verdicts* '(:identical :same-structure :same-pixels :different)
  "From the best to the worst.")

(defun verdict-accepted-p (verdict accepted)
  (<= (position verdict *verdicts*) (position accepted *verdicts*)))

(defstruct result
  "What parity level 3 says about one output file."
  (name "" :type string)
  (verdict :identical :type verdict)
  (differences '() :type list)
  (difference-count 0 :type fixnum)
  (pixel-lines '() :type list)
  (extractions '() :type list))

(defparameter *picture-directory* nil
  "Where pictures of differing pages go; NIL makes a new directory for each file.")

(defun picture-namer ()
  (let ((directory *picture-directory*))
    (lambda (name)
      (unless directory
        (setf directory
              (sb-posix:mkdtemp
               (concatenate 'string
                            (string-right-trim "/" (uiop:native-namestring
                                                    (truename (uiop:temporary-directory))))
                            "/lisptex-level3-XXXXXX"))))
      (native directory name))))

(defun strip-font-object (line)
  "A line of pdffonts without the object number at its end."
  (let ((end (position #\Space (string-right-trim " " line) :from-end t)))
    (if end
        (let ((number (position #\Space (string-right-trim " " (subseq line 0 end)) :from-end t)))
          (string-right-trim " " (subseq line 0 (or number end))))
        line)))

(defparameter *extractions*
  `(("text" ,(lambda (path) (list "pdftotext" "-layout" path "-")) ,#'identity)
    ("fonts" ,(lambda (path) (list "pdffonts" path)) ,(lambda (lines) (mapcar #'strip-font-object lines)))
    ("info" ,(lambda (path) (list "pdfinfo" path))
            ,(lambda (lines)
               (remove-if (lambda (line) (uiop:string-prefix-p "File size:" line)) lines))))
  "Name, command and clean-up of what is extracted from a PDF file with other tools.")

(defun compare-extractions (left right)
  (loop for (name command clean) in *extractions*
        for (a b) = (mapcar (lambda (path)
                              (funcall clean (split-lines (tool-text (funcall command path)))))
                            (list left right))
        unless (equal a b)
          collect (cons name (diff-lines a b))))

(defun compare-pdf (name left right scratch)
  "Compare two PDF files whose /ID has been masked. SCRATCH is a directory for temporary files."
  (flet ((load-side (path prefix) (load-pdf path (format nil "~A/~A" scratch prefix))))
    (handler-case
        (let ((a (load-side left "left"))
              (b (load-side right "right")))
          (multiple-value-bind (differences count) (compare-structure a b)
            (when (and (pdf-warnings b) (not (pdf-warnings a)))
              (incf count)
              (push (make-difference :path "file" :summary "qpdf warns about the file of the subject")
                    differences))
            (if (zerop count)
                (make-result :name name :verdict :same-structure)
                (let* ((pages (length (pdf-pages a)))
                       (lines (if (= pages (length (pdf-pages b)))
                                  (compare-pixels left right pages (picture-namer))
                                  (list "the numbers of pages differ, nothing was rendered"))))
                  (make-result :name name
                               :verdict (if lines :different :same-pixels)
                               :differences differences :difference-count count
                               :pixel-lines lines
                               :extractions (compare-extractions left right))))))
      (tool-error (condition)
        (when (string= "no such program in PATH" (tool-error-reason condition))
          (error condition))
        (make-result :name name :verdict :different :difference-count 1
                     :differences (list (make-difference
                                         :path "file"
                                         :summary (format nil "cannot be examined: ~A" condition))))))))

(defun compare-dvi (name left right)
  (flet ((lines (octets)
           (handler-case (decode-dvi octets)
             (dvi-syntax-error (condition) (list (princ-to-string condition))))))
    (let ((left (lines left))
          (right (lines right)))
      (make-result
       :name name :verdict :different :difference-count 1
       :differences (list (if (equal left right)
                              (make-difference :path "file"
                                               :summary "other octets for the same commands")
                              (make-difference :path "file" :summary "commands"
                                               :script (diff-lines left right))))))))

(defun compare-binaries (name left right &key (left-directory "") (right-directory ""))
  "Compare the PDF or DVI files LEFT and RIGHT, both called NAME when they were written in
LEFT-DIRECTORY and RIGHT-DIRECTORY."
  (let ((a (read-file-octets left))
        (b (read-file-octets right))
        (pdf-p (string-equal "pdf" (file-type name))))
    (when pdf-p
      (setf a (mask-trailer-id a left-directory name)
            b (mask-trailer-id b right-directory name)))
    (cond ((equalp a b) (make-result :name name))
          ((not pdf-p) (compare-dvi name a b))
          (t (call-with-scratch-directory
              (lambda (scratch)
                (let ((left (concatenate 'string scratch "/left.pdf"))
                      (right (concatenate 'string scratch "/right.pdf")))
                  (write-file-octets (uiop:parse-native-namestring left) a)
                  (write-file-octets (uiop:parse-native-namestring right) b)
                  (compare-pdf name left right scratch))))))))

(defun report-result (result &key (stream *standard-output*) (limit 60))
  (format stream "== ~A: ~(~A~)~@[, ~D structural difference~:P~]~%" (result-name result)
          (result-verdict result)
          (and (plusp (result-difference-count result)) (result-difference-count result)))
  (dolist (difference (result-differences result))
    (format stream "~A: ~A~%" (difference-path difference) (printable (difference-summary difference)))
    (write-unified (difference-script difference) stream :limit limit))
  (let ((more (- (result-difference-count result) (length (result-differences result)))))
    (when (plusp more) (format stream "... and ~D more~%" more)))
  (format stream "~{~A~%~}" (result-pixel-lines result))
  (loop for (name . script) in (result-extractions result)
        do (format stream "-- ~A~%" name)
           (write-unified script stream :limit limit)))
