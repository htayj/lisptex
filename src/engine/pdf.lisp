(in-package #:lisptex.engine)

;;; What LISPTEX.PDFBACKEND asks of the engine (pdfgen.c, pdftables.c, texfileio.c), and the state
;;; of the PDF primitives.

(defun backend ()
  (pb:host-backend ship-host))

(defun backend-integer (name)
  (int-par (+ +backend-int-base-code+ (position name *backend-integers*))))

(defun (setf backend-integer) (value name)
  (setf (int-par (+ +backend-int-base-code+ (position name *backend-integers*))) value))

(defun backend-dimension-code (name)
  (+ (- +backend-dimen-base+ +dimen-base+) (position name *backend-dimensions*)))

(defun backend-dimension (name)
  (dimen-par (backend-dimension-code name)))

(defun (setf backend-dimension) (value name)
  (setf (dimen-par (backend-dimension-code name)) value))

(defun backend-token-list (name)
  (equiv (+ +backend-toks-base+ (position name *backend-token-lists*))))

(defun pdf-output-p ()
  "get_o_mode() == OMODE_PDF"
  (plusp (int-par +output-mode-code+)))

(defun fix-pdf-version ()
  "fix_pdf_version: the version of the file is that of the moment when the header is written or
the first image is made, whichever comes first."
  (let ((major (backend-integer :major-version))
        (minor (backend-integer :minor-version)))
    (cond ((null (pdf-major-version pdf-state))
           (setf (pdf-major-version pdf-state)
                 (cond ((zerop major)
                        (normal-warning "pdf backend" "unset major version, using 1 instead")
                        1)
                       ((not (<= 1 major 2))
                        (normal-warning "pdf backend"
                                        (format nil "illegal major version ~d, using 1 instead"
                                                major))
                        1)
                       (t major))))
          ((/= (pdf-major-version pdf-state) major)
           (normal-warning "pdf backend" "the major version cannot be changed after data is written to the PDF file")))
    (cond ((null (pdf-minor-version pdf-state))
           (setf (pdf-minor-version pdf-state)
                 (cond ((not (<= 0 minor 9))
                        (normal-warning "pdf backend"
                                        (format nil "illegal minor version ~d, using 4 instead"
                                                minor))
                        4)
                       (t minor))))
          ((/= (pdf-minor-version pdf-state) minor)
           (normal-warning "pdf backend" "minorversion cannot be changed after data is written to the PDF file")))))

(defmethod so:write-header :before ((backend pb:pdf-backend) shipper)
  (declare (ignore shipper))
  (fix-pdf-version)
  (latch-image-settings))

(defmethod pb:pdf-parameter ((host engine-ship-host) name)
  (cond ((eq name :draft-mode) (int-par +draft-mode-code+))
        ((and (eq name :major-version) (pdf-major-version pdf-state)))
        ((and (eq name :minor-version) (pdf-minor-version pdf-state)))
        ((find name *backend-integers*) (backend-integer name))
        ((find name *backend-dimensions*) (backend-dimension name))
        (t 0)))

(defmethod pb:pdf-tokens ((host engine-ship-host) name)
  (let ((tokens (and (find name *backend-token-lists*) (backend-token-list name))))
    (and tokens (plusp (length tokens)) tokens)))

(defmethod pb:pdf-table-string ((host engine-ship-host) name)
  (values (gethash name (pdf-table-strings pdf-state))))

(defmethod pb:tokens-octets ((host engine-ship-host) (tokens vector))
  (cond ((stringp tokens) (call-next-method))
        ((typep tokens '(array (unsigned-byte 32) (*))) (tokenlist-to-cstring tokens t))
        (t tokens)))

(defun start-time ()
  "get_start_time: seconds since 1970, from SOURCE_DATE_EPOCH if that is set."
  (or (pdf-start-time pdf-state)
      (setf (pdf-start-time pdf-state)
            (let ((text (uiop:getenv "SOURCE_DATE_EPOCH")))
              (or (and text (ignore-errors (parse-integer text)))
                  (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))))))

(defun utc-offset ()
  "The minutes local time is ahead of UTC at the start of the job."
  (multiple-value-bind (second minute hour date month year day daylight zone)
      (decode-universal-time (+ (start-time) (encode-universal-time 0 0 0 1 1 1970 0)))
    (declare (ignore second minute hour date month year day))
    (round (* -60 (- zone (if daylight 1 0))))))

(defun reference-banner ()
  "What LuaTeX writes as PTEX.FullBanner. A PDF file is compared with the reference by octets, so
this is the banner of the pinned TeX Live binary and not our own."
  (or (uiop:getenvp "LISPTEX_PDF_BANNER")
      (format nil "This is ~a, Version 1.22.0 (TeX Live 2025/nixos.org)"
              (if (eq ll:*engine* :luahbtex) "LuaHBTeX" "LuaTeX"))))

(defmethod pb:job-property ((host engine-ship-host) name)
  (ecase name
    (:start-time (start-time))
    (:utc-offset (utc-offset))
    (:directory (string-right-trim "/" (sb-ext:native-namestring
                                         (or work-directory *default-pathname-defaults*))))
    (:job-name (or job-name "texput"))
    (:format-ident (if ini " (INITEX)" ""))
    (:banner (reference-banner))
    (:version "1.22.0")))

;;; Files

(defparameter *file-kinds*
  '((:map "find_map_file" "read_map_file" :map)
    (:encoding "find_enc_file" "read_enc_file" :enc)
    (:type1 "find_type1_file" "read_type1_file" :type1)
    (:truetype "find_truetype_file" "read_truetype_file" :truetype)
    (:opentype "find_opentype_file" "read_opentype_file" :opentype)
    (:data "find_data_file" "read_data_file" :tex)
    (:image "find_image_file" nil :tex)))

(defun callback-path (callback name)
  (multiple-value-bind (ok results) (run-callback callback (list (string-octets name)) "R")
    (and ok (first results) (octets-string (c-string-octets (first results))))))

(defun find-backend-file (kind name)
  "luatex_find_file"
  (destructuring-bind (find-callback read-callback format) (rest (assoc kind *file-kinds*))
    (declare (ignore read-callback))
    (cond ((callback-function-p find-callback) (callback-path find-callback name))
          ((eq kind :opentype) (or (kpse-find name :opentype nil) (kpse-find name :truetype nil)))
          ((eq kind :data)
           (or (and output-directory
                    (let ((path (merge-pathnames (sb-ext:parse-native-namestring name)
                                                 output-directory)))
                      (and (probe-file path) (sb-ext:native-namestring path))))
               (kpse-find name :tex t)))
          (t (kpse-find name format (eq kind :image))))))

(defun read-backend-file (kind path)
  (let ((callback (third (assoc kind *file-kinds*))))
    (if (and callback (callback-function-p callback))
        (multiple-value-bind (ok results) (run-callback callback (list (string-octets path)) "bSd")
          (and ok (first results) (second results)
               (let ((data (second results)) (size (third results)))
                 (if (and (integerp size) (< size (length data))) (subseq data 0 size) data))))
        (file-octets path))))

(defmethod pb:read-data-file ((host engine-ship-host) kind name)
  (let ((path (find-backend-file kind name)))
    (when (and path (plusp (length path)))
      (let ((octets (read-backend-file kind path)))
        (and octets (values octets path))))))

(defmethod pb:note-file ((host engine-ship-host) kind path)
  (let ((type (ecase kind
                ((:map :encoding) :map)
                (:font-subset :subset)
                ((:font :data) :font)
                (:image :image))))
    (pr:report-start-file printer type path)
    (pr:report-stop-file printer type)))

(defun write-reported-image (function backend number)
  "write_img shows the file it writes."
  (let ((dictionary (im:image-dict-of (pb::image-of backend number))))
    (cond ((eq (im:image-dict-state dictionary) :written)
           (funcall function backend number))
          (t (pr:report-start-file printer :image (or (im:image-dict-filepath dictionary) "(null)"))
             (multiple-value-prog1 (funcall function backend number)
               (pr:report-stop-file printer :image))))))

(sb-int:unencapsulate 'pb::write-image 'report-file)
(sb-int:encapsulate 'pb::write-image 'report-file #'write-reported-image)

(defmethod pb:write-log ((host engine-ship-host) text)
  (when (or (plusp term-offset) (plusp file-offset)) (print-ln))
  (when log-opened
    (write-sequence (string-octets text) (pr::printer-log printer))))

(defmethod pb:font-details-of ((host engine-ship-host) font)
  (fl:font-details font-table font))

;;; Callbacks

(defmethod pb:notify ((host engine-ship-host) event)
  (let ((name (ecase event
                (:page-finished "finish_pdfpage")
                (:form-finished "finish_pdfpage")
                (:file-finished "finish_pdffile"))))
    (when (callback-function-p name)
      (if (eq event :file-finished)
          (run-callback name '())
          (let ((outer (pdf-after-stream pdf-state)))
            (setf (pdf-after-stream pdf-state) t)
            (unwind-protect
                 (run-callback name (list (if (eq event :page-finished) t :false)))
              (setf (pdf-after-stream pdf-state) outer)))))))

(defmethod pb:page-list-of ((host engine-ship-host) page)
  (if (callback-function-p "page_order_index")
      (multiple-value-bind (ok results) (run-callback "page_order_index" (list page) "d")
        (if (and ok (integerp (first results))) (first results) 0))
      0))

(defmethod pb:next-descriptor-number ((host engine-ship-host) font-name)
  (when (callback-function-p "font_descriptor_objnum_provider")
    (multiple-value-bind (ok results)
        (run-callback "font_descriptor_objnum_provider" (list (string-octets font-name)) "d")
      (and ok (integerp (first results)) (first results)))))

(defun finish-pdf-run (fatal)
  "What LuaTeX does besides finishing the file: a run without pages still has its statistics, and
a file that got no content does not stay."
  (let ((backend (so:shipper-backend shipper))
        (name (so:shipper-output-name shipper)))
    (when (and (not fatal)
               (zerop (so:shipper-total-pages shipper))
               (not (pb::force-output-p backend))
               (null (pb::hook ship-host :stop-run)))
      (pb::write-statistics backend))
    (when (and name (probe-file name)
               (zerop (with-open-file (stream name :element-type '(unsigned-byte 8))
                        (file-length stream))))
      (delete-file name))))

(defun backend-error (file tag message)
  "normal_error, which names the image file being read."
  (let ((outer (pr:printer-current-file-name printer)))
    (setf (pr:printer-current-file-name printer) (or file outer))
    (unwind-protect
         (if (eql 0 (search "unknown image type" message))
             (normal-error "pdf backend" "internal error: unknown image type")
             (normal-error tag message))
      (setf (pr:printer-current-file-name printer) outer))))

(defun image-error-parts (text)
  "The tag and the message of an error of lisptex-pdfimage, which has them in one text."
  (let ((colon (search ": " text)))
    (cond ((eql 0 (search "unknown image type" text))
           (values "pdf backend" "internal error: unknown image type"))
          ((and colon (every (lambda (char)
                               (or (lower-case-p char) (digit-char-p char) (char= char #\Space)))
                             (subseq text 0 colon)))
           (values (subseq text 0 colon) (subseq text (+ colon 2))))
          (t (values "pdf backend" text)))))

(defun call-with-backend-errors (function)
  (let ((file nil))
    (handler-case
        (handler-bind ((error (lambda (condition)
                                (declare (ignore condition))
                                (setf file pb:*current-file*))))
          (funcall function))
      (pb:pdfbackend-error (condition)
        (backend-error file (pb::error-kind condition) (pb::error-message condition)))
      (lisptex.pdfpage:pdfpage-error (condition)
        (backend-error file "pdf backend" (princ-to-string condition)))
      (im:image-error (condition)
        (multiple-value-bind (tag message) (image-error-parts (princ-to-string condition))
          (backend-error file tag message))))))

(defun write-own-annotations (function backend)
  "Objects that pdf.registerannot put among the annotations of the page are not written with it."
  (let* ((resources (pb::resources backend))
         (document (pb:pdf-backend-document backend))
         (all (getf (pb::resources-lists resources) :annotation))
         (own (remove-if-not (lambda (number)
                               (typep (pb::entry-data (pb::entry document number)) 'pb::mark))
                             all)))
    (setf (getf (pb::resources-lists resources) :annotation) own)
    (unwind-protect (funcall function backend)
      (setf (getf (pb::resources-lists resources) :annotation) all))))

(sb-int:unencapsulate 'pb::write-annotations 'registered)
(sb-int:encapsulate 'pb::write-annotations 'registered #'write-own-annotations)
