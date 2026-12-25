(in-package :lisptex.pdfbackend.tests)

;;; A run is (settings commands page ...). SETTINGS is a plist of \pdfvariables, a page is that of
;;; lisptex-shipout/tests, and the commands come before the pages:
;;;   (:object text &key stream attributes immediate uncompressed)
;;;   (:form box &key type attributes resources margin)      (:tokens name text)
;;;   (:outline title action count attributes), an action being the list RANDOM-ACTION makes
;;;   (:image source width height depth &key page pagebox attributes immediate saved resolution)
;;;       SAVED being the (width height depth) of \saveimageresource, and RESOLUTION the
;;;       \pdfvariable imageresolution set between it and \useimageresource
;;;   (:unicode glyph text)      (:map text type), TYPE being :line or :file

(defparameter *settings*
  '((:compress-level "compresslevel") (:object-compress-level "objcompresslevel")
    (:decimal-digits "decimaldigits") (:major-version "majorversion")
    (:minor-version "minorversion") (:h-origin "horigin" "sp") (:v-origin "vorigin" "sp")
    (:link-margin "linkmargin" "sp") (:destination-margin "destmargin" "sp")
    (:thread-margin "threadmargin" "sp") (:form-margin "xformmargin" "sp")
    (:pk-resolution "pkresolution") (:pk-fixed-dpi "pkfixeddpi")
    (:linking "linking") (:omit-charset "omitcharset") (:omit-cidset "omitcidset")
    (:omit-infodict "omitinfodict") (:omit-mediabox "omitmediabox")
    (:omit-procset "omitprocset") (:gen-tounicode "gentounicode")
    (:suppress-optional-info "suppressoptionalinfo") (:unique-resource-names "uniqueresname")
    (:ptex-prefix "ptexprefix") (:image-resolution "imageresolution")
    (:recompress "recompress") (:page-box "pagebox") (:image-hicolor "imagehicolor")
    (:image-add-filename "imageaddfilename") (:image-apply-gamma "imageapplygamma")
    (:gamma "gamma") (:image-gamma "imagegamma")))

(defparameter *token-settings*
  '((:page-attributes "pageattr") (:page-resources "pageresources")
    (:pages-attributes "pagesattr") (:form-attributes "xformattr")
    (:form-resources "xformresources") (:trailer-id "trailerid")))

(defparameter *default-settings* '(:h-origin 4736286 :v-origin 4736286 :decimal-digits 3))

(defclass pdf-run-host (st::run-host backend:pdf-host)
  ((settings :initarg :settings :accessor settings)
   (job :initarg :job :reader job :documentation "The answers to JOB-PROPERTY.")
   (log :initform "" :accessor log-only :documentation "What went to the log alone.")))

(defvar *run-files* '() "Lists (name octets) of files both sides find in the directory of the run.")

(defun shown-path (host path)
  "kpathsea finds the files that are in the directory of the run as ./name."
  (let ((directory (concatenate 'string (getf (job host) :directory) "/")))
    (if (eql 0 (search directory path))
        (concatenate 'string "./" (subseq path (length directory)))
        path)))

(defmethod st::current-file ((host pdf-run-host))
  (and backend:*current-file* (shown-path host backend:*current-file*)))

(defmethod backend:write-log ((host pdf-run-host) text)
  (setf (log-only host) (concatenate 'string (log-only host) text)))

(defmethod backend:note-file ((host pdf-run-host) kind path)
  "Only files in the directory of the run and images are looked at, by IMAGE-NOTES."
  (let ((path (shown-path host path)))
    (when (or (eq kind :image) (eql 0 (search "./" path)))
      (nodes:put-text (shipout:host-printer host)
                      (format nil "~a~a" (if (member kind '(:map :encoding)) "{" "<") path)))))
(defmethod backend:note-file-end ((host pdf-run-host) kind)
  (nodes:put-text (shipout:host-printer host) (if (member kind '(:map :encoding)) "}" ">")))

(defmethod shipout:run-late-lua ((host pdf-run-host) node)
  "The marker register calls pdf.registerannot."
  (let ((text (nodes:late-lua-data node)))
    (if (and (stringp text) (eql 0 (search "pdf.registerannot(" text)))
        (backend:register-annotation (backend:host-backend host)
                                     (parse-integer text :start (length "pdf.registerannot(")
                                                         :junk-allowed t))
        (call-next-method))))

(defmethod backend:pdf-parameter ((host pdf-run-host) name)
  (getf (settings host) name (if (eq name :major-version) 1 0)))
(defmethod backend:pdf-tokens ((host pdf-run-host) name) (getf (settings host) name))

(defmethod backend:pdf-table-string ((host pdf-run-host) name)
  (and (eq name :trailer-id) (getf (settings host) :lua-trailer-id)))

(defmethod backend:job-property ((host pdf-run-host) name)
  (ecase name
    (:start-time 1000000000)
    (:utc-offset 0)
    (:job-name "oracle")
    (:format-ident " (INITEX)")
    (:version "1.22.0")
    ((:directory :banner) (getf (job host) name))))

(defvar *files* (make-hash-table :test #'equal) "What kpsewhich found and what is in it.")

(defun find-tex-file (name)
  (let ((path (uiop:run-program (list "kpsewhich" name) :output '(:string :stripped t)
                                                        :ignore-error-status t)))
    (and (plusp (length path)) path)))

(defun run-file-path (host name) (concatenate 'string (getf (job host) :directory) "/" name))

(defmethod backend:read-pk-font ((host pdf-run-host) name dpi new-dpi)
  (declare (ignore new-dpi))
  (loop with tolerance = (1+ (truncate dpi 500))
        for near in (cons dpi (loop for n from (- dpi tolerance) to (+ dpi tolerance) collect n))
        for file = (format nil "~a.~dpk" name near)
        for octets = (second (assoc file *run-files* :test #'string=))
        when octets return (values octets (run-file-path host file))))

(defmethod backend:read-data-file ((host pdf-run-host) kind name)
  (let ((file (assoc name *run-files* :test #'string=)))
    (when file
      (return-from backend:read-data-file
        (values (second file) (run-file-path host name)))))
  (when (eq kind :image)
    (let ((path (merge-pathnames name (concatenate 'string (getf (job host) :directory) "/"))))
      (return-from backend:read-data-file
        (and (probe-file path) (values (st::read-octets path) (namestring path))))))
  (let ((entry (or (gethash name *files*)
                   (setf (gethash name *files*)
                         (let ((path (if (probe-file name) name (find-tex-file name))))
                           (if path (cons (st::read-octets path) path) :missing))))))
    (unless (eq entry :missing) (values (car entry) (cdr entry)))))

(defvar *extra-fonts* '()
  "Lists (number font details lua) of fonts besides those of lisptex-shipout/tests. LUA is a table
for font.define.")

(defvar *host-class* 'pdf-run-host)
(defvar *host-made* #'identity "Called with each host once it has its shipper.")
(defvar *extra-lua* "" "Lua text that LuaTeX runs before the fonts of *EXTRA-FONTS* are defined.")
(defvar *extra-images* '() "Lists (name . source) of image files besides those of the commands.")
(defvar *files-compared* 0)

(defmethod backend:font-details-of ((host pdf-run-host) font)
  (let ((extra (assoc font *extra-fonts*)))
    (if extra (third extra) (backend:tfm-font-details (st::font-of font)))))

;;; Our side

(defun command-action (backend action)
  (declare (ignore backend))
  (destructuring-bind (kind named target file window data) action
    (make-action kind named (princ-to-string target) file window data)))

(defun run-command (backend shipper packer command commands)
  "The kind and number of the object COMMAND makes, if it makes one the pages can use."
  (ecase (first command)
    (:object
     (destructuring-bind (text &key stream attributes immediate uncompressed) (rest command)
       (let ((number (backend:define-object backend text :stream-p stream :attributes attributes
                                                         :uncompressed-p uncompressed)))
         (when immediate (backend:write-object-now backend shipper number))
         (cons :object number))))
    (:form
     (destructuring-bind (box &key type attributes resources margin immediate) (rest command)
       (let* ((box (first (st::realize packer box)))
              (box (replace-markers box (lambda (fields) (marker-node backend '() '() fields))))
              (number (backend:define-form backend box :type (or type 0) :attributes attributes
                                                       :resources resources :margin margin)))
         (when immediate (backend:write-form-now backend shipper number))
         (cons :form number))))
    (:tokens (backend:add-document-tokens backend (second command) (third command)) nil)
    (:unicode (backend:define-glyph-unicode backend (second command) (third command)) nil)
    (:map (backend:add-map-item backend (second command) (third command)) nil)
    (:image
     (destructuring-bind (source width height depth &key (page 1) pagebox attributes immediate
                                                      saved resolution)
         (rest command)
       (let ((number (apply #'backend:define-image backend (image-file-name source commands)
                            :page page :attr attributes
                            (append (loop for size in saved
                                          for key in '(:width :height :depth)
                                          when size append (list key size))
                                    (and pagebox (list :pagebox pagebox))))))
         (when immediate (backend:write-image-now backend shipper number))
         (when resolution
           (let ((host (backend::backend-host backend)))
             (setf (settings host) (list* :image-resolution resolution (settings host)))))
         (cons :image (backend:image-rule backend number :width width :height height
                                                         :depth depth)))))
    (:outline
     (destructuring-bind (title action count attributes) (rest command)
       (shipout:ensure-header-written shipper)
       (backend:add-outline backend title :action (command-action backend action) :count count
                                          :attributes attributes))
     nil)))

(defun results (kind pairs) (loop for (k . value) in pairs when (eq k kind) collect value))

(defun make-host (settings job)
  "A host with its shipper and the fonts."
  (let ((host (st::install-fonts
               (make-instance *host-class* :settings (append settings *default-settings*) :job job
                                           :printer (make-instance 'st::terminal-and-log)))))
    (setf (st::host-shipper host) (shipout:make-shipper host)
          (shipout:simple-host-parameters host) (list :output-mode 1))
    (loop for (number font) in *extra-fonts* do (shipout:install-font host number font))
    (funcall *host-made* host)
    host))

(defun our-document (run job)
  "The file as a string, or the condition that stopped the run, and the log."
  (destructuring-bind (settings commands &rest pages) run
    (let* ((host (make-host settings job))
           (packer (pack:make-packer :fonts (shipout:host-metrics host)))
           (shipper (st::host-shipper host))
           (backend (backend:host-backend host)))
      (handler-case
          (let ((made (loop for command in commands
                            for result = (run-command backend shipper packer command
                                                      commands)
                            when result collect result)))
            (loop for (parameters counts box) in pages
                  do (setf (shipout:simple-host-parameters host)
                           (list* :output-mode 1
                                  :page-left-offset (+ 4736287 (getf parameters :h-offset 0))
                                  :page-top-offset (+ 4736287 (getf parameters :v-offset 0))
                                  parameters))
                     (replace (shipout:simple-host-counts host) counts)
                     (shipout:ship-out
                      shipper
                      (replace-markers (first (st::realize packer box))
                                       (lambda (fields)
                                         (if (string= (first fields) "image")
                                             (nodes:copy-node
                                              (nth (parse-integer (second fields))
                                                   (results :image made)))
                                             (marker-node backend (results :form made)
                                                          (results :object made) fields))))))
            (shipout:finish-shipping shipper)
            (values (map 'string #'code-char (shipout:simple-host-output host))
                    (concatenate 'string (our-log host) (log-only host))))
        ((or backend:pdfbackend-error shipout:shipout-error lisptex.pdfpage:pdfpage-error
             image:image-error)
            (condition)
          condition)))))

(defun scratch-job (directory)
  "The facts about a job in DIRECTORY that no LuaTeX was run for."
  (list :directory (string-right-trim "/" (namestring (truename directory))) :banner ""))

(defun our-log (host)
  (get-output-stream-string (st::log-octets (st::log-file (shipout:host-printer host)))))

;;; LuaTeX's side

(defun quoted (text)
  "TEXT for a token list in the TeX source."
  (uiop:frob-substrings text '("\\") "\\string\\"))

(defun action-source (action)
  "ACTION as \\pdfextension outline scans it."
  (destructuring-bind (kind named target file window data) action
    (if (= kind 3)
        (format nil "user{~a}" data)
        (format nil "goto ~@[file{~a} ~]~a~a"
                (field-tokens file)
                (cond ((= kind 0) (format nil "page ~d{~a}" target data))
                      ((= named 1) (format nil "name{~a}" (quoted target)))
                      (t (format nil "num ~d " target)))
                (ecase window (0 "") (1 "newwindow ") (2 "nonewwindow "))))))

(defun command-source (command index commands)
  "The TeX source for COMMAND, the boxes of which builders.lua makes from the chunk INDEX."
  (ecase (first command)
    (:object
     (destructuring-bind (text &key stream attributes immediate uncompressed) (rest command)
       (format nil "~:[~;\\immediate~]\\pdfextension obj ~:[~;uncompressed ~]~:[~;stream ~]~
                    ~@[attr{~a}~]{~a}~
                    \\directlua{add(objects,\\the\\numexpr\\pdffeedback lastobj)}~%"
               immediate uncompressed stream attributes text)))
    (:form
     (destructuring-bind (box &key type attributes resources margin immediate) (rest command)
       (declare (ignore box))
       (format nil "\\directlua{page(~d)}~:[~;\\immediate~]\\saveboxresource ~@[type ~d ~]~
                    ~@[attr{~a}~]~@[resources{~a}~]~@[margin ~d ~]0 ~
                    \\directlua{add(forms,\\the\\lastsavedboxresourceindex)}~%"
               index immediate type attributes resources margin)))
    (:tokens (format nil "\\pdfextension ~(~a~){~a}~%" (second command) (third command)))
    (:unicode (format nil "\\pdfextension glyphtounicode{~a}{~a}~%" (second command)
                      (third command)))
    (:map (format nil "\\pdfextension map~(~a~){~a}~%" (third command) (second command)))
    (:image
     (destructuring-bind (source width height depth &key (page 1) pagebox attributes immediate
                                                      saved resolution)
         (rest command)
       (format nil "~:[~;\\immediate~]\\saveimageresource ~@[width ~dsp ~]~@[height ~dsp ~]~
                    ~@[depth ~dsp ~]~@[attr{~a} ~]page ~d ~
                    ~@[~(~a~)box ~]{~a}~@[\\pdfvariable imageresolution=~d ~]\\setbox1=\\hbox{\\useimageresource ~
                    ~@[width ~dsp ~]~@[height ~dsp ~]~@[depth ~dsp ~]~
                    \\lastsavedimageresourceindex}~
                    \\directlua{add(images,node.copy(tex.box[1].head))}~%"
               immediate (first saved) (second saved) (third saved) attributes page pagebox
               (image-file-name source commands) resolution
               width height depth)))
    (:outline
     (destructuring-bind (title action count attributes) (rest command)
       (format nil "\\pdfextension outline ~@[attr{~a} ~]~a~:[ count ~d ~; ~*~]{~a}~%"
               attributes (action-source action) (zerop count) count title)))))

(defun settings-source (settings)
  (with-output-to-string (s)
    (loop for (name value) on settings by #'cddr
          for (variable unit) = (rest (assoc name *settings*))
          do (cond (variable (format s "\\pdfvariable ~a=~d~@[~a~] " variable value unit))
                   ((eq name :lua-trailer-id)
                    (format s "\\directlua{pdf.settrailerid('~a')} " value))
                   (t (format s "\\pdfvariable ~a{~a} "
                              (second (assoc name *token-settings*)) value))))))

(defparameter *driver-lua* "
function add(list, number) list[#list + 1] = number end
local chunks = {}
for chunk in io.lines('pages.txt') do chunks[#chunks + 1] = chunk end
function page(i) tex.box[0] = M(assert(load('return ' .. chunks[i]))()) end
function P() end
images = {}
function markers.image(f) return node.copy(images[f[2] + 1]) end

")

(defun effective-settings (settings)
  "Later duplicates are dropped, as the first counts."
  (loop with seen = '()
        for (name value) on (append settings *default-settings*) by #'cddr
        unless (member name seen)
          append (list name value) and do (push name seen)))

(defun run-text (run)
  (destructuring-bind (settings commands &rest pages) run
    (let ((index 0))
      (with-output-to-string (s)
        (format s "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 \\newlinechar=-1~%")
        (format s "\\directlua{tex.enableprimitives('',tex.extraprimitives()) ~
                   dofile('builders.lua')}~%\\outputmode=1 ")
        (format s "~a~%" (settings-source (effective-settings settings)))
        (loop for (name identifier size) in st::*font-names*
              do (format s "\\font\\~a=~a at ~dsp~%" identifier name size))
        (loop for (number) in *extra-fonts*
              do (format s "\\directlua{extrafont(~d)}~%" number))
        (dolist (command commands)
          (write-string (command-source command (if (eq (first command) :form)
                                                    (incf index)
                                                    0)
                                        commands)
                        s))
        (dolist (page pages) (write-string (st::page-source page (incf index)) s))
        (format s "\\end~%")))))

(defun run-boxes (run)
  (destructuring-bind (settings commands &rest pages) run
    (declare (ignore settings))
    (append (loop for command in commands
                  when (eq (first command) :form) collect (second command))
            (mapcar #'third pages))))

(defun banner-of (terminal)
  (let ((end (search "  (INITEX)" terminal))) (and end (subseq terminal 0 end))))

(defun extra-fonts-lua ()
  (with-output-to-string (s)
    (format s "function extrafont(n)~%")
    (loop for (number nil nil lua) in *extra-fonts*
          do (format s "if n == ~d then assert(font.define(~a) == n) end~%" number lua))
    (format s "end~%")))

(sb-posix:setenv "MKTEXPK" "0" 1)

(defun reference-document (run directory)
  "The file LuaTeX makes, or NIL, the terminal output, the facts about the job, and the log."
  (let ((packer (pack:make-packer :fonts (extended-metrics))))
    (write-image-files (second run) directory)
    (loop for (name octets) in *run-files*
          do (st::write-octets octets (merge-pathnames name directory)))
    (loop for (name . source) in *extra-images*
          do (st::write-octets (image-octets source) (merge-pathnames name directory)))
    (flet ((path (name) (merge-pathnames name directory)))
      (write-octet-text (concatenate 'string *lua-builders* *marker-lua* *driver-lua*
                                     *extra-lua* (extra-fonts-lua))
                        (path "builders.lua"))
      (write-octet-text (format nil "~{~a~%~}"
                                (loop for box in (run-boxes run)
                                      collect (st::box-source
                                               (first (st::realize packer box)))))
                        (path "pages.txt"))
      (let ((terminal (st::execute (run-text run) directory)) (output (path "oracle.pdf")))
        (values (and (probe-file output)
                     (search "Output written on" (read-octet-text (path "oracle.log")))
                     (read-octet-text output))
                terminal
                (list :directory (string-right-trim "/" (namestring (truename directory)))
                      :banner (banner-of terminal))
                (read-octet-text (path "oracle.log")))))))

(defun extended-metrics ()
  (let ((host (st::install-fonts (make-instance 'shipout:simple-host))))
    (loop for (number font) in *extra-fonts* do (shipout:install-font host number font))
    (shipout:host-metrics host)))

(defun log-lines (log)
  "The warnings of the back end and the statistics in LOG."
  (let ((statistics (search "PDF statistics:" log)))
    (append (loop with more = nil
                  for line in (uiop:split-string (subseq log 0 statistics)
                                                 :separator '(#\Newline))
                  when (or more (eql 0 (search "warning  (" line)))
                    collect line and do (setf more (= (length line) 79))
                  else do (setf more nil))
            (and statistics
                 (remove "" (uiop:split-string (subseq log statistics) :separator '(#\Newline))
                         :test #'string=)))))

(defun image-notes (log)
  "The files of images as LuaTeX notes them, with what is printed while each is written. Lines are
broken at other places on the two sides, for only LuaTeX's log has the rest of the output."
  (let ((text (remove #\Newline log)))
    (loop for start = (search "<./" text) then (search "<./" text :start2 end)
          for end = (and start (position #\> text :start start))
          while end
          collect (subseq text start end))))

(defun log-difference (ours theirs)
  (let* ((ours (append (image-notes ours) (log-lines ours)))
         (theirs (append (image-notes theirs) (log-lines theirs)))
         (at (mismatch ours theirs :test #'string=)))
    (when at (list :log at :ours (nth at ours) :luatex (nth at theirs)))))

(defun run-difference (run)
  "NIL if both sides write the same file and the same about it in the log, or both stop with an
error."
  (with-scratch (directory)
    (multiple-value-bind (theirs terminal job their-log) (reference-document run directory)
      (multiple-value-bind (ours our-log) (our-document run job)
        (cond ((and (stringp ours) theirs)
               (incf *files-compared*)
               (or (document-difference ours theirs) (log-difference our-log their-log)))
              ((or (stringp ours) theirs)
               (list :ours (if (stringp ours) :a-file (princ-to-string ours))
                     :luatex (if theirs
                                 :a-file
                                 (subseq terminal (max 0 (- (length terminal) 600)))))))))))
