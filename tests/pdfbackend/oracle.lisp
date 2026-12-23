(in-package :lisptex.pdfbackend.tests)

;;; A run is (settings commands page ...). SETTINGS is a plist of \pdfvariables, a page is that of
;;; lisptex-shipout/tests, and the commands come before the pages:
;;;   (:object text &key stream attributes immediate uncompressed)
;;;   (:form box &key type attributes resources margin)      (:tokens name text)
;;;   (:outline title action count attributes), an action being the list RANDOM-ACTION makes
;;;   (:image path width height depth)                       (:unicode glyph text)

(defparameter *settings*
  '((:compress-level "compresslevel") (:object-compress-level "objcompresslevel")
    (:decimal-digits "decimaldigits") (:major-version "majorversion")
    (:minor-version "minorversion") (:h-origin "horigin" "sp") (:v-origin "vorigin" "sp")
    (:link-margin "linkmargin" "sp") (:destination-margin "destmargin" "sp")
    (:thread-margin "threadmargin" "sp") (:form-margin "xformmargin" "sp")
    (:linking "linking") (:omit-charset "omitcharset") (:omit-cidset "omitcidset")
    (:omit-infodict "omitinfodict") (:omit-mediabox "omitmediabox")
    (:omit-procset "omitprocset") (:gen-tounicode "gentounicode")
    (:suppress-optional-info "suppressoptionalinfo") (:unique-resource-names "uniqueresname")
    (:ptex-prefix "ptexprefix") (:image-resolution "imageresolution")
    (:recompress "recompress") (:page-box "pagebox")))

(defparameter *token-settings*
  '((:page-attributes "pageattr") (:page-resources "pageresources")
    (:pages-attributes "pagesattr") (:form-attributes "xformattr")
    (:form-resources "xformresources") (:trailer-id "trailerid")))

(defparameter *default-settings* '(:h-origin 4736286 :v-origin 4736286 :decimal-digits 3))

(defclass pdf-run-host (st::run-host backend:pdf-host)
  ((settings :initarg :settings :reader settings)
   (job :initarg :job :reader job :documentation "The answers to JOB-PROPERTY.")))

(defmethod backend:pdf-parameter ((host pdf-run-host) name)
  (getf (settings host) name (if (eq name :major-version) 1 0)))
(defmethod backend:pdf-tokens ((host pdf-run-host) name) (getf (settings host) name))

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

(defmethod backend:read-data-file ((host pdf-run-host) kind name)
  (declare (ignore kind))
  (let ((entry (or (gethash name *files*)
                   (setf (gethash name *files*)
                         (let ((path (if (probe-file name) name (find-tex-file name))))
                           (if path (cons (st::read-octets path) path) :missing))))))
    (unless (eq entry :missing) (values (car entry) (cdr entry)))))

(defvar *extra-fonts* '()
  "Lists (number font details lua) of fonts besides those of lisptex-shipout/tests. LUA is a table
for font.define.")

(defmethod backend:font-details-of ((host pdf-run-host) font)
  (let ((extra (assoc font *extra-fonts*)))
    (if extra (third extra) (backend:tfm-font-details (st::font-of font)))))

;;; Our side

(defun command-action (backend action)
  (declare (ignore backend))
  (destructuring-bind (kind named target file window data) action
    (make-action kind named (princ-to-string target) file window data)))

(defun run-command (backend shipper packer command)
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
    (:image
     (destructuring-bind (path width height depth) (rest command)
       (let ((rule (backend:image-rule backend (backend:define-image backend path)
                                       :width width :height height :depth depth)))
         (cons :image rule))))
    (:outline
     (destructuring-bind (title action count attributes) (rest command)
       (shipout:ensure-header-written shipper)
       (backend:add-outline backend title :action (command-action backend action) :count count
                                          :attributes attributes))
     nil)))

(defun results (kind pairs) (loop for (k . value) in pairs when (eq k kind) collect value))

(defun our-document (run job)
  "The file as a string, or the condition that stopped the run."
  (destructuring-bind (settings commands &rest pages) run
    (let* ((host (st::install-fonts
                  (make-instance 'pdf-run-host :settings (append settings *default-settings*)
                                               :job job
                                               :printer (make-instance 'st::terminal-and-log))))
           (packer (pack:make-packer :fonts (shipout:host-metrics host)))
           (shipper (setf (st::host-shipper host) (shipout:make-shipper host)))
           (backend (backend:host-backend host)))
      (loop for (number font) in *extra-fonts* do (shipout:install-font host number font))
      (setf (shipout::simple-host-parameters host) (list :output-mode 1))
      (handler-case
          (let ((made (loop for command in commands
                            for result = (run-command backend shipper packer command)
                            when result collect result)))
            (loop for (parameters counts box) in pages
                  do (setf (shipout::simple-host-parameters host)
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
                                             (nodes:copy-node (first (results :image made)))
                                             (marker-node backend (results :form made)
                                                          (results :object made) fields))))))
            (shipout:finish-shipping shipper)
            (map 'string #'code-char (shipout:simple-host-output host)))
        ((or backend:pdfbackend-error shipout:shipout-error lisptex.pdfpage:pdfpage-error)
            (condition)
          condition)))))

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

(defun command-source (command index)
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
    (:image
     (destructuring-bind (path width height depth) (rest command)
       (format nil "\\saveimageresource{~a}\\setbox1=\\hbox{\\useimageresource ~
                    ~@[width ~dsp ~]~@[height ~dsp ~]~@[depth ~dsp ~]~
                    \\lastsavedimageresourceindex}~%"
               path width height depth)))
    (:outline
     (destructuring-bind (title action count attributes) (rest command)
       (format nil "\\pdfextension outline ~@[attr{~a} ~]~a~:[ count ~d ~; ~*~]{~a}~%"
               attributes (action-source action) (zerop count) count title)))))

(defun settings-source (settings)
  (with-output-to-string (s)
    (loop for (name value) on settings by #'cddr
          for (variable unit) = (rest (assoc name *settings*))
          do (if variable
                 (format s "\\pdfvariable ~a=~d~@[~a~] " variable value unit)
                 (format s "\\pdfvariable ~a{~a} "
                         (second (assoc name *token-settings*)) value)))))

(defparameter *driver-lua* "
function add(list, number) list[#list + 1] = number end
local chunks = {}
for chunk in io.lines('pages.txt') do chunks[#chunks + 1] = chunk end
function page(i) tex.box[0] = M(assert(load('return ' .. chunks[i]))()) end
function P() end
markers.image = function() return node.copy(tex.box[1].head) end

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
                                                    0))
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

(defun reference-document (run directory)
  "The file LuaTeX makes, or NIL, the terminal output, and the facts about the job."
  (let ((packer (pack:make-packer :fonts (extended-metrics))))
    (flet ((path (name) (merge-pathnames name directory)))
      (write-octet-text (concatenate 'string *lua-builders* *marker-lua* *driver-lua*
                                     (extra-fonts-lua))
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
                      :banner (banner-of terminal)))))))

(defun extended-metrics ()
  (let ((host (st::install-fonts (make-instance 'shipout:simple-host))))
    (loop for (number font) in *extra-fonts* do (shipout:install-font host number font))
    (shipout:host-metrics host)))

(defun run-difference (run)
  "NIL if both sides write the same file, or both stop with an error."
  (with-scratch (directory)
    (multiple-value-bind (theirs terminal job) (reference-document run directory)
      (let ((ours (our-document run job)))
        (cond ((and (stringp ours) theirs) (document-difference ours theirs))
              ((or (stringp ours) theirs)
               (list :ours (if (stringp ours) :a-file (princ-to-string ours))
                     :luatex (if theirs
                                 :a-file
                                 (subseq terminal (max 0 (- (length terminal) 600)))))))))))
