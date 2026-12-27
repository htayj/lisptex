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

(defun pdf-mode-in-use-p ()
  "The mode check_o_mode goes by: the one the output has, or else that of \\outputmode."
  (let ((used (so:shipper-output-mode shipper)))
    (if used (eq used :pdf) (pdf-output-p))))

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
        ((eq name :pk-resolution)
         (let ((value (backend-integer :pk-resolution)))
           (if (zerop value) pk-dpi value)))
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

(defmethod pb:tokens-octets ((host engine-ship-host) (reference integer))
  "lua_pdf_literal: the data of a literal made in Lua is a registry reference to a string."
  (let ((state lua-state))
    (lua:lua-check-stack state 1)
    (lua:lua-push-raw-ref state reference)
    (prog1 (or (lua:lua-to-bytes state -1)
               (let ((text (and (lua:lua-number-p state -1)
                                (lua:lua-to-string state -1 :coerce t :encoding :latin-1))))
                 (map '(vector (unsigned-byte 8)) #'char-code (or text ""))))
      (lua:lua-pop state 1))))

(defun parse-source-date-epoch (text)
  "Match LuaTeX's init_start_time: strtoull(text, &endptr, 10) cast to int, 0 on syntax or range
error, and NIL when the resulting 32-bit signed start_time is negative."
  (declare (type string text))
  (let ((len (length text))
        (i 0)
        (negative nil)
        (value 0)
        (overflow nil))
    (declare (type fixnum len i))
    (loop while (and (< i len)
                     (member (char-code (char text i)) '(9 10 11 12 13 32)))
          do (incf i))
    (when (< i len)
      (case (char text i)
        (#\- (setf negative t) (incf i))
        (#\+ (incf i))))
    (let ((digits-start i))
      (loop while (< i len)
            for digit = (digit-char-p (char text i) 10)
            while digit
            do (setf value (+ (* value 10) digit))
               (when (> value #xFFFFFFFFFFFFFFFF)
                 (setf overflow t))
               (incf i))
      (let* ((epoch (cond ((or (/= i len) overflow (= i digits-start)) 0)
                          (negative (logand (- value) #xFFFFFFFFFFFFFFFF))
                          (t value)))
             (signed (i32 (ldb (byte 32 0) epoch))))
        (and (>= signed 0) signed)))))

(defun init-start-time ()
  (unless (pdf-start-time pdf-state)
    (let ((text (and kpse (kp:kpse-var-value kpse "SOURCE_DATE_EPOCH"))))
      (when text
        (let ((parsed (parse-source-date-epoch text)))
          (when parsed
            (setf (pdf-start-time pdf-state) parsed)))))))

(defun start-time ()
  "get_start_time: seconds since 1970, from init_start_time or texconfig if set, else now."
  (or (pdf-start-time pdf-state)
      (setf (pdf-start-time pdf-state)
            (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))))

(defun utc-offset ()
  "The minutes local time is ahead of UTC at the start of the job, none in a job that keeps to UTC."
  (if (job-utc job)
      0
      (multiple-value-bind (second minute hour date month year day daylight zone)
          (decode-universal-time (+ (start-time) (encode-universal-time 0 0 0 1 1 1970 0)))
        (declare (ignore second minute hour date month year day))
        (round (* -60 (- zone (if daylight 1 0)))))))

(defun reference-banner ()
  "What LuaTeX writes as PTEX.FullBanner. A PDF file is compared with the reference by octets, so
this is the banner of the pinned TeX Live binary and not our own."
  (or (uiop:getenvp "LISPTEX_PDF_BANNER")
      (format nil "This is ~a, Version 1.22.0 (TeX Live 2025/nixos.org)"
              (if (equal ll:*engine* "luahbtex") "LuaHBTeX" "LuaTeX"))))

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
    (cond ((callback-function-p find-callback)
           (let ((found (callback-path find-callback name)))
             (or (and found (plusp (length found)) found)
                 (and (eq kind :image) (search "data:application/pdf," name) name))))
          ((eq kind :image)
           (if (search "data:application/pdf," name)
               name
               (kpse-find-raw name :tex t)))
          ((eq kind :opentype) (or (kpse-find name :opentype nil) (kpse-find name :truetype nil)))
          ((eq kind :data)
           (unless (job-kpse-init job)
             (kpse-unavailable "find_read_file"))
           (or (and output-directory
                    (let ((path (merge-pathnames (sb-ext:parse-native-namestring name)
                                                 output-directory)))
                      (and (probe-file path) (sb-ext:native-namestring path))))
               (kpse-find name :tex t)))
          (t (kpse-find name format nil)))))

(defun read-backend-file (kind path)
  (let ((callback (third (assoc kind *file-kinds*))))
    (cond ((and callback (callback-function-p callback))
           (multiple-value-bind (ok results) (run-callback callback (list (string-octets path)) "bSd")
             (and ok (first results) (second results)
                  (let ((data (second results)) (size (third results)))
                    (if (and (integerp size) (< size (length data))) (subseq data 0 size) data)))))
          ((or (eq kind :image) (active-kpse))
           (file-octets path))
          (t nil))))

(defmethod pb:read-data-file ((host engine-ship-host) kind name)
  (let ((path (find-backend-file kind name)))
    (when (and path (plusp (length path)))
      (let ((octets (read-backend-file kind path)))
        (and octets (values octets path))))))

(defun file-note-type (kind)
  (ecase kind
    ((:map :encoding) :map)
    (:font-subset :subset)
    ((:font :data) :font)
    (:image :image)))

(defmethod pb:note-file ((host engine-ship-host) kind path)
  (pr:report-start-file printer (file-note-type kind)
                        (if (and (eq kind :image) (zerop (length path))) "(null)" path))
  (when (eq kind :map) (setf (pr:printer-current-file-name printer) path)))

(defmethod pb:note-file-end ((host engine-ship-host) kind)
  (when (eq kind :map) (setf (pr:printer-current-file-name printer) nil))
  (pr:report-stop-file printer (file-note-type kind)))

(defun pk-path-matches-p (path name dpi)
  "Whether what kpathsea found is the font NAME, and not one it stands for, at about DPI."
  (let* ((slash (position #\/ path :from-end t))
         (file (subseq path (if slash (1+ slash) 0)))
         (parent (and slash (subseq path 0 slash)))
         (dot (position #\. file :from-end t))
         (at (or (and dot (parse-integer file :start (1+ dot) :junk-allowed t))
                 (let ((dpi-at (and parent (search "dpi" parent :from-end t))))
                   (and dpi-at (parse-integer parent :start (+ dpi-at 3) :junk-allowed t))))))
    (and dot at (string= name (subseq file 0 dot))
         (<= (abs (- at dpi)) (1+ (truncate dpi 500))))))

(defun mktexpk-enabled-p (instance)
  (let ((value (kp:kpse-var-value instance "MKTEXPK")))
    (if (callback-function-p "read_pk_file")
        (equal value "1")
        (or (null value) (string= value "") (string= value "1")
            (let ((prog (kp:kpse-var-value instance "LUATEXMAKEPK")))
              (and prog (plusp (length prog))))))))

(defun record-missing-pk (instance command)
  (let ((log (or (kp:kpse-var-value instance "MISSFONT_LOG") "missfont.log")))
    (when (and (plusp (length log)) (not (string-equal log "none")))
      (let ((path (merge-pathnames (sb-ext:parse-native-namestring log)
                                   (or work-directory *default-pathname-defaults*))))
        (handler-case
            (progn
              (with-open-file (out path :direction :output :if-exists :append
                                        :if-does-not-exist :create :external-format :latin-1)
                (write-line command out))
              (unless (pdf-missfont-logged pdf-state)
                (setf (pdf-missfont-logged pdf-state) t)
                (format sb-sys:*stderr* "kpathsea: Appending font creation commands to ~A.~%" log)
                (finish-output sb-sys:*stderr*)))
          ((or file-error stream-error) () nil))))))

(defun make-pk-font (instance name dpi bdpi mode)
  (let* ((prog (let ((override (and (not (callback-function-p "read_pk_file"))
                                    (kp:kpse-var-value instance "LUATEXMAKEPK"))))
                 (if (and override (plusp (length override))) override "mktexpk")))
         (mfmode (if (and mode (plusp (length mode))) mode "/"))
         (mag (multiple-value-bind (whole rem) (truncate dpi bdpi)
                (format nil "~D+~D/~D" whole rem bdpi)))
         (args (list "--mfmode" mfmode "--bdpi" (princ-to-string bdpi)
                     "--mag" mag "--dpi" (princ-to-string dpi) name))
         (command (format nil "~A~{ ~A~}" prog args)))
    (update-terminal)
    (finish-output sb-sys:*stdout*)
    (format sb-sys:*stderr* "~%kpathsea: Running ~A~%" command)
    (finish-output sb-sys:*stderr*)
    (let ((process (handler-case
                       (sb-ext:run-program prog args
                                           :search t :input nil :output :stream :error t :wait nil
                                           :external-format :latin-1
                                           :directory (and work-directory
                                                           (sb-ext:native-namestring work-directory)))
                     (simple-error () nil))))
      (unless process
        (record-missing-pk instance command)
        (return-from make-pk-font nil))
      (let* ((code nil)
             (output (unwind-protect
                          (with-output-to-string (out)
                            (loop for char = (read-char (sb-ext:process-output process) nil)
                                  while char do (write-char char out)))
                       (sb-ext:process-wait process)
                       (setf code (sb-ext:process-exit-code process))
                       (sb-ext:process-close process))))
        (let ((path (string-trim '(#\Newline #\Return #\Space #\Tab) output)))
          (if (and (eql code 0)
                   (plusp (length path))
                   (probe-file (native-path path)))
              (progn
                (kp:kpse-db-insert instance path)
                path)
              (progn
                (record-missing-pk instance command)
                nil)))))))

(defun find-pk-font (name dpi)
  "kpse_find_pk, invoking mktexpk when enabled and no matching PK file exists."
  (let ((instance (active-kpse)))
    (unless instance
      (return-from find-pk-font nil))
    (let* ((bdpi (max 72 (min 8000 (pb:pdf-parameter ship-host :pk-resolution))))
           (mode-tokens (pb:pdf-tokens ship-host :pk-mode))
           (mode (and mode-tokens (octets-string (pb:tokens-octets ship-host mode-tokens)))))
      (unless (callback-function-p "read_pk_file")
        (kp:kpse-init-prog instance "LUATEX" bdpi mode))
      (let* ((found (kp:kpse-find-file instance name :pk dpi))
             (path (or (and found (pk-path-matches-p found name dpi) found)
                       (let ((cached (gethash (cons name dpi) (pdf-generated-pk pdf-state))))
                         (and cached (probe-file (native-path cached)) cached))
                       (and (mktexpk-enabled-p instance)
                            (let ((made (make-pk-font instance name dpi bdpi mode)))
                              (when made
                                (setf (gethash (cons name dpi) (pdf-generated-pk pdf-state)) made))
                              made)))))
        (and path (pk-path-matches-p path name dpi) path)))))

(defmethod pb:finds-pk-fonts-p ((host engine-ship-host)) (callback-function-p "find_pk_file"))

(defmethod pb:read-pk-font ((host engine-ship-host) name dpi new-dpi)
  (let* ((found (callback-function-p "find_pk_file"))
         (path (if found
                   (multiple-value-bind (ok results)
                       (run-callback "find_pk_file" (list (string-octets name) new-dpi) "S")
                     (and ok (octets-string (c-string-octets (first results)))))
                   (find-pk-font name dpi)))
         (octets (cond ((or (null path) (string= path "")) nil)
                       ((callback-function-p "read_pk_file")
                        (setf found t)
                        (multiple-value-bind (ok results)
                            (run-callback "read_pk_file" (list (string-octets path)) "bSd")
                          (and ok (first results) (plusp (third results)) (second results))))
                       (t (let ((data (file-octets path)))
                            (when data (record-input path))
                            data)))))
    (if octets (values octets path) (values nil nil (and found :skip)))))

(defmethod pb:character-procedures ((host engine-ship-host))
  (when (callback-function-p "provide_charproc_data")
    (lambda (operation font &optional code)
      (multiple-value-bind (ok results)
          (run-callback "provide_charproc_data"
                        (if code (list operation font code) (list operation font))
                        (ecase operation (1 "") (2 "df") (3 "fR")))
        (if ok (values-list results) (values nil nil))))))

(defmethod pb:packet-image ((host engine-ship-host) (reference integer))
  (lua:lua-push-raw-ref lua-state reference)
  (let ((image (lua:lua-to-lisp lua-state -1)))
    (lua:lua-pop lua-state 1)
    (if (typep image 'im:image) image (call-next-method))))

(defmethod pb:process-image-content ((host engine-ship-host) octets)
  (if (callback-function-p "process_pdf_image_content")
      (multiple-value-bind (ok results)
          (run-callback "process_pdf_image_content" (list (c-string-octets octets)) "S")
        (if ok (first results) #()))
      octets))

(defmethod pb:divert-printing ((host engine-ship-host))
  (setf selector pr:+new-string+))

(defmethod pb:call-with-diverted-printing ((host engine-ship-host) function)
  (let ((outer selector))
    (setf selector pr:+new-string+)
    (unwind-protect (funcall function)
      (setf selector outer))))

(defmethod pb:take-diverted-printing ((host engine-ship-host))
  (let ((buffer (pr::printer-string-buffer printer)))
    (prog1 (coerce buffer '(simple-array (unsigned-byte 8) (*)))
      (setf (fill-pointer buffer) 0))))

(defmethod pb:write-log ((host engine-ship-host) text)
  (when (or (plusp term-offset) (plusp file-offset)) (print-ln))
  (when log-opened
    (write-sequence (string-octets text) (pr::printer-log printer))))

(defmethod pb:font-details-of ((host engine-ship-host) font)
  (let ((details (fl:font-details font-table font)) (font (fl::existing-font font-table font)))
    (setf (pb::font-details-design-size details) (lisptex.fonts:font-design-size font)
          (pb::font-details-last-code details) (lisptex.fonts:font-ec font))
    details))

(defmethod pb:marked-characters ((host engine-ship-host) font)
  (let ((font (fl::existing-font font-table font)))
    (loop for code being the hash-keys of (lisptex.fonts:font-chars font) using (hash-value char)
          when (lisptex.fonts:char-info-used char) collect code)))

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

(defmethod pb:glyph-stream-provider ((host engine-ship-host))
  (when (callback-function-p "glyph_stream_provider")
    (lambda (tex-font gid mode &optional ogid)
      (if ogid
          (multiple-value-bind (ok results)
              (run-callback "glyph_stream_provider" (list tex-font gid mode ogid) "dddd")
            (if ok (values-list results) (values nil nil nil nil)))
          (multiple-value-bind (ok results)
              (run-callback "glyph_stream_provider" (list tex-font gid mode) "L")
            (and ok (first results)))))))

(defmethod pb:file-header-octets ((host engine-ship-host) name count)
  (when (and name (plusp (length name)))
    (handler-case
        (with-open-file (stream (native-path name)
                                :element-type '(unsigned-byte 8)
                                :if-does-not-exist nil)
          (when stream
            (let ((buf (make-array count :element-type '(unsigned-byte 8))))
              (subseq buf 0 (read-sequence buf stream)))))
      ((or file-error stream-error) () nil))))

(defun finish-pdf-run (fatal)
  "What LuaTeX does besides finishing the file: a run without pages still has its statistics, and
a file that got no content does not stay."
  (let ((backend (so:shipper-backend shipper))
        (name (or (job-output-file-path job) (so:shipper-output-name shipper))))
    (when (and (not fatal)
               (zerop (so:shipper-total-pages shipper))
               (not (pb::force-output-p backend))
               (null (pb::hook ship-host :stop-run)))
      (pb::write-statistics backend))
    (when (and name (not (pb::draft-p backend)) (probe-file name)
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
          ((eql 0 (search "PDF inclusion: " text)) (values "pdf inclusion" text))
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
