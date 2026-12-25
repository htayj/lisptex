(in-package :lisptex.pdfbackend)

;;; Opening and finishing the file

(defmethod open-document ((backend pdf-backend) shipper)
  (setf (shipper-output-name shipper) (open-output (backend-host backend) ".pdf")))

(defun fix-version (backend)
  (with-backend (document) backend
    (let ((major (parameter-of backend :major-version))
          (minor (parameter-of backend :minor-version)))
      (cond ((zerop major)
             (warn-user backend "unset major version, using 1 instead")
             (setf major 1))
            ((not (<= 1 major 2))
             (warn-user backend "illegal major version ~d, using 1 instead" major)
             (setf major 1)))
      (unless (<= 0 minor 9)
        (warn-user backend "illegal minor version ~d, using 4 instead" minor)
        (setf minor 4))
      (setf (document-major-version document) major
            (document-minor-version document) minor))))

(defun fix-compression (backend)
  (with-backend (document draft-p) backend
    (setf draft-p (flag-p backend :draft-mode)
          (document-compress-level document) (parameter-within backend :compress-level 0 9)
          (document-object-compress-level document)
          (parameter-within backend :object-compress-level 0 3))
    (when (plusp (document-object-compress-level document))
      (if (or (> (document-major-version document) 1) (>= (document-minor-version document) 5))
          (setf (document-streams-enabled-p document) t)
          (progn (warn-user backend "objcompresslevel > 0 requires minorversion > 4")
                 (setf (document-object-compress-level document) 0))))
    (when draft-p
      (setf (document-compress-level document) 0
            (document-object-compress-level document) 0))))

(defun crc32 (octets)
  (let ((crc #xffffffff))
    (declare (type (unsigned-byte 32) crc))
    (loop for octet across octets
          do (setf crc (logxor crc octet))
             (loop repeat 8
                   do (setf crc (logxor (ash crc -1) (if (logtest crc 1) #xedb88320 0)))))
    (logxor crc #xffffffff)))

(defun job-suffix (host)
  "get_resname_prefix: six characters that tell the resources of this job from those of others."
  (let* ((time (parameter host :time))
         (job (format nil "~4,'0d/~2,'0d/~2,'0d ~2,'0d:~2,'0d ~a ~a ~a"
                      (parameter host :year) (parameter host :month) (parameter host :day)
                      (floor time 60) (mod time 60) (job-property host :job-name)
                      (job-property host :format-ident) (job-property host :banner)))
         (digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
         (code (crc32 (tokens-octets host job))))
    (coerce (loop repeat 6
                  collect (multiple-value-bind (rest digit) (floor code 62)
                            (setf code rest)
                            (char digits digit)))
            'string)))

(defmethod write-header ((backend pdf-backend) shipper)
  (declare (ignore shipper))
  (with-backend (document resource-suffix) backend
    (fix-version backend)
    (fix-compression backend)
    (let ((writer (pdf-backend-page-writer backend)))
      (setf (page:page-writer-decimal-digits writer)
            (parameter-within backend :decimal-digits 3 5)
            (pk-resolution backend) (parameter-within backend :pk-resolution 72 8000)
            (pk-fixed-dpi-p backend) (flag-p backend :pk-fixed-dpi))
      (when (flag-p backend :unique-resource-names)
        (setf resource-suffix (job-suffix (backend-host backend))
              (page:page-writer-resource-suffix writer) (string-octets resource-suffix))))
    (out document (format nil "%PDF-~d.~d~%%" (document-major-version document)
                          (document-minor-version document)))
    (out document (map 'string (lambda (char) (code-char (+ 128 (char-code char)))) "LUATEXPDF"))
    (out-line-end document)))

;;; Tokens for the catalog, the information, name and trailer dictionaries

(defun add-document-tokens (backend name tokens)
  "\\pdfextension info, catalog, names or trailer, for NAME :INFO, :CATALOG, :NAMES or :TRAILER."
  (with-backend (document document-tokens) backend
    (setf (getf document-tokens name)
          (concatenate 'string (getf document-tokens name "") (text-of backend tokens)))))

(defun set-open-action (backend shipper action)
  "\\pdfextension catalog openaction"
  (with-backend (document open-action) backend
    (when open-action (fail "pdf backend" "duplicate of openaction"))
    (ensure-header-written shipper)
    (setf open-action (with-new-object (document) (write-action backend action)))))

(defun add-document-entries (backend name)
  (add-data (pdf-backend-document backend) (getf (document-tokens backend) name ""))
  (add-table-text backend name))

(defun write-catalog (backend pages outlines names threads)
  (with-backend (document open-action) backend
    (with-new-object (document)
      (with-dictionary (document)
        (add-entry document "Type" :name "Catalog")
        (when pages (add-entry document "Pages" :reference pages))
        (when threads (add-entry document "Threads" :reference threads))
        (when outlines (add-entry document "Outlines" :reference outlines))
        (when names (add-entry document "Names" :reference names))
        (when pages (add-data document (getf (document-tokens backend) :catalog "")))
        (when open-action (add-entry document "OpenAction" :reference open-action))
        (add-table-text backend :catalog)))))

(defconstant +unix-epoch+ 2208988800 "1 January 1970 as a universal time")

(defun date-token (host)
  "The start of the job as D:YYYYMMDDHHmmSS and the offset from UTC."
  (let ((offset (job-property host :utc-offset)))
    (multiple-value-bind (second minute hour day month year)
        (decode-universal-time (+ +unix-epoch+ (job-property host :start-time) (* 60 offset)) 0)
      (format nil "D:~4,'0d~2,'0d~2,'0d~2,'0d~2,'0d~2,'0d~a" year month day hour minute second
              (if (zerop offset)
                  "Z"
                  (multiple-value-bind (hours minutes) (truncate offset 60)
                    (format nil "~:[+~;-~]~2,'0d'~2,'0d'" (minusp hours) (abs hours)
                            (abs minutes))))))))

(defun write-information (backend)
  (with-backend (document document-tokens) backend
    (let* ((host (backend-host backend))
           (suppressed (parameter-of backend :suppress-optional-info))
           (given (concatenate 'string (getf document-tokens :info "")
                               (string #\Newline) (or (table-text backend :info) ""))))
      (flet ((wanted-p (bit key)
               (not (or (logtest bit suppressed) (and key (search key given))))))
        (with-new-object (document 3)
          (with-dictionary (document)
            (add-document-entries backend :info)
            (when (wanted-p 128 "/Producer")
              (add-name document "Producer")
              (out document (format nil " (LuaTeX-~a)" (job-property host :version))))
            (when (wanted-p 16 "/Creator") (add-entry document "Creator" :string "TeX"))
            (when (wanted-p 32 "/CreationDate")
              (add-entry document "CreationDate" :string (date-token host)))
            (when (wanted-p 64 "/ModDate")
              (add-entry document "ModDate" :string (date-token host)))
            (when (wanted-p 256 "/Trapped") (add-entry document "Trapped" :name "False"))
            (when (wanted-p 1 nil)
              (add-entry document (if (flag-p backend :ptex-prefix)
                                      "PTEX_FullBanner"
                                      "PTEX.FullBanner")
                         :string (octets-string
                                  (tokens-octets host (job-property host :banner)))))))))))

(defun job-digest (host file-name)
  "The file identifier: a digest of the start of the job and the full name of the output file."
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time (+ +unix-epoch+ (job-property host :start-time)) 0)
    (pdf:octets-to-hex
     (pdf:md5-octets
      (as-octets (tokens-octets host (format nil "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d~2,'0dZ~a/~a"
                                             year month day hour minute second
                                             (job-property host :directory) file-name)))))))

(defun write-identifier (backend shipper)
  (with-backend (document) backend
    (unless (logtest 512 (parameter-of backend :suppress-optional-info))
      (let ((host (backend-host backend)))
        (add-name document "ID")
        (cond ((table-text backend :trailer-id)
               (out document (table-text backend :trailer-id)))
              ((pdf-tokens host :trailer-id) (add-tokens backend (pdf-tokens host :trailer-id)))
              (t (let ((digest (job-digest host (shipper-output-name shipper))))
                   (with-array (document)
                     (add-raw document (format nil "<~a> <~:*~a>" digest))))))))))

(defun write-trailer-entries (backend shipper root information)
  (with-backend (document) backend
    (add-entry document "Root" :reference root)
    (when information (add-entry document "Info" :reference information))
    (add-data document (getf (document-tokens backend) :trailer ""))
    ;; LuaTeX looks at the string set from Lua only when it writes a cross-reference stream.
    (when (document-streams-enabled-p document) (add-table-text backend :trailer))
    (write-identifier backend shipper)))

(defun write-trailer (backend shipper root information)
  (with-backend (document) backend
    (flet ((entries () (write-trailer-entries backend shipper root information)))
      (write-file-end
       document
       (cond ((document-streams-enabled-p document)
              (flush-object-stream document)
              (write-cross-reference-stream document #'entries))
             (t (prog1 (write-cross-reference-table document)
                  (out document (format nil "trailer~%"))
                  (setf (document-space-p document) nil)
                  (with-dictionary (document)
                    (add-entry document "Size" :integer (1+ (object-count document)))
                    (entries))
                  (out-line-end document))))))))

(defun check-missing-pages (backend)
  "Warn about the pages after the last one that something refers to."
  (with-backend (document) backend
    (let ((pages (sort (loop for entry across (document-entries document)
                             when (eq (entry-type entry) :page) collect entry)
                       #'> :key #'entry-key)))
      (loop for entry in pages
            until (entry-data entry)
            do (warn-user backend "page ~d has been referenced but does not exist"
                          (entry-key entry))))))

(defun check-references (backend)
  (with-backend (document last-page) backend
    (check-missing-pages backend)
    (check-missing-destinations backend :destination "destination"
                                (lambda () (add-reference document last-page)))
    (check-missing-destinations backend :structure-destination "structure destination"
                                (lambda () (add-raw document "null")))))

(defun write-pages (backend)
  (undivert-pages backend 0 0)
  (write-page-tree (pdf-backend-document backend) (reverse (gethash 0 (page-lists backend)))
                   (lambda ()
                     (let ((document (pdf-backend-document backend)))
                       (let ((tokens (pdf-tokens (backend-host backend) :pages-attributes)))
                         (when tokens
                           (add-tokens backend tokens)
                           (out document " ")))
                       (add-table-text backend :pages-attributes)
                       (out document " ")))))

(defun write-document-end (backend shipper)
  (with-backend (document) backend
    (let ((pages-p (plusp (shipper-total-pages shipper))) pages outlines names threads)
      (flush-shared-image-objects backend)
      (notify (backend-host backend) :file-finished)
      (when pages-p (check-references backend))
      (write-fonts backend)
      (when pages-p
        (setf pages (write-pages backend)
              outlines (write-outlines backend)
              names (write-names backend)
              threads (write-threads backend shipper)))
      (let ((root (write-catalog backend pages outlines names threads)))
        (write-trailer backend shipper root
                       (unless (flag-p backend :omit-infodict) (write-information backend)))))))

(defun force-output-file (backend)
  "pdf.setforcefile: write a file even without pages."
  (setf (force-output-p backend) t))

(defun grown-size (size used)
  "The size of a table of LuaTeX that starts with SIZE and grows by a fifth when it is full."
  (loop while (< size used) do (incf size (floor size 5))
        finally (return size)))

(defun output-memory (document)
  "What pdf_get_mem has handed out: words for raw objects, beads, outlines and forms."
  (1+ (loop for entry across (document-entries document)
            sum (case (entry-type entry)
                  (:object (if (entry-data entry) 5 0))
                  (:outline 8)
                  (:form 10)
                  (t (if (typep (entry-data entry) 'bead) 5 0))))))

(defun output-memory-size (used)
  (loop with size = 10000
        while (< size used) do (incf size (floor size 4))
        finally (return size)))

(defun write-statistics (backend)
  (with-backend (document) backend
    (let ((objects (object-count document)) (streams (document-streams-written document))
          (names (length (document-destination-names document)))
          (words (output-memory document)))
      (write-log (backend-host backend)
                 (format nil "~%PDF statistics: ~d PDF objects out of ~d (max. 8388607)~%~
                              ~@[~{ ~d compressed objects within ~d object stream~:[~;s~]~%~}~]~
                              ~& ~d named destinations out of ~d (max. 131072)~%~
                              ~& ~d words of extra memory for PDF output out of ~d (max. 100000000)~%"
                         objects (grown-size 1000 objects)
                         (and (plusp streams)
                              (list (document-compressed-count document) streams (> streams 1)))
                         names (grown-size 1000 names)
                         words (output-memory-size words))))))

(defun report-end (backend shipper)
  "The last lines on the terminal, unless there is a stop_run callback."
  (let ((after (hook (backend-host backend) :stop-run)))
    (cond ((null after)
           (report-output shipper (sink-fill (document-file (pdf-backend-document backend))))
           (write-statistics backend))
          ((not (eq after :disabled)) (funcall after)))))

(defmethod finish-document ((backend pdf-backend) shipper fatal)
  (let ((host (backend-host backend)))
    (cond (fatal
           (print-error-line host " ==> Fatal error occurred, no output PDF file produced!"))
          ((not (or (plusp (shipper-total-pages shipper)) (force-output-p backend)))
           (let ((after (hook host :stop-run)))
             (cond ((null after) (warn-user backend "no pages of output."))
                   ((not (eq after :disabled)) (funcall after))))
           (when (document-stream-begun-p (pdf-backend-document backend))
             (fail "pdf backend"
                   "already written content discarded, no output file produced.")))
          ((draft-p backend)
           (let ((after (hook host :stop-run)))
             (when (functionp after) (funcall after))
             (warn-user backend "draftmode enabled, not changing output pdf")
             (when (null after) (write-statistics backend))))
          (t
           (ensure-header-written shipper)
           (write-document-end backend shipper)
           (write-output host (document-octets (pdf-backend-document backend)))
           (report-end backend shipper)))))
