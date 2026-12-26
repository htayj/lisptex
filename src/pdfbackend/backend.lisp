(in-package :lisptex.pdfbackend)

(defstruct (outline (:constructor make-outline (action title count attributes parent)))
  (action 0 :type fixnum)
  (title 0 :type fixnum)
  (count 0 :type fixnum)
  (attributes nil)
  (parent 0 :type fixnum)
  (previous 0 :type fixnum)
  (next 0 :type fixnum)
  (first 0 :type fixnum)
  (last 0 :type fixnum))

(defclass pdf-backend (backend)
  ((host :initarg :host :reader backend-host)
   (document :initform (make-document) :reader pdf-backend-document)
   (page-writer :reader pdf-backend-page-writer)
   (map-table :reader pdf-backend-map-table)
   (resources :initform nil :accessor resources)
   (page-lists :initform (make-hash-table) :reader page-lists)
   (last-page :initform 0 :accessor last-page)
   (last-stream :initform 0 :accessor last-stream)
   (page-group :initform 0 :accessor page-group)
   (current-form :initform nil :accessor current-form)
   (form-count :initform 0 :accessor form-count)

   (link-stack :initform '() :accessor link-stack)
   (last-rectangle :initform (list 0 0 0 0) :accessor last-rectangle
                   :documentation "The edges of the rectangle setmatrix last changed.")
   (links-suspended-p :initform nil :accessor links-suspended-p)

   (first-outline :initform 0 :accessor first-outline)
   (last-outline :initform 0 :accessor last-outline)
   (parent-outline :initform 0 :accessor parent-outline)
   (open-action :initform nil :accessor open-action)
   (document-tokens :initform '() :accessor document-tokens
                    :documentation "Octets given for :INFO, :CATALOG, :NAMES and :TRAILER.")

   (fonts :initform (make-hash-table) :reader font-uses)
   (font-attributes :initform (make-hash-table) :reader font-attributes
                    :documentation "By font number, also for fonts that are not in use.")
   (encodings :initform (make-hash-table :test #'equal) :reader encodings)
   (descriptors :initform (make-hash-table :test #'equal) :reader descriptors)
   (simple-fonts :initform '() :accessor simple-fonts)
   (unicode-maps :initform (make-hash-table :test #'equal) :reader unicode-maps
                 :documentation "What SFNT:SUBSET-SIMPLE-TRUETYPE keeps of each file.")
   (pk-resolution :initform 72 :accessor pk-resolution)
   (pk-fixed-dpi-p :initform nil :accessor pk-fixed-dpi-p)
   (subset-tags :initform (t1:make-tag-registry) :reader subset-tags)
   (glyph-unicodes :initform (make-hash-table :test #'equal) :reader glyph-unicodes)

   (images :initform (make-hash-table) :reader images)
   (image-context :initform nil :accessor image-context)
   (object-writer :initform nil :accessor object-writer)

   (draft-p :initform nil :accessor draft-p)
   (force-output-p :initform nil :accessor force-output-p)
   (resource-suffix :initform nil :accessor resource-suffix))
  (:documentation "LuaTeX's PDF back end. It exists before anything is written, so that objects can
be reserved and outlines and fonts prepared; everything it writes stays in memory up to the end."))

(defmacro with-backend ((document &rest slots) backend &body body)
  "Bind DOCUMENT to the document of BACKEND, and SLOTS as WITH-ACCESSORS does with equal names."
  (let ((object (gensym)))
    `(let* ((,object ,backend) (,document (pdf-backend-document ,object)))
       (declare (ignorable ,document))
       (with-accessors ,(loop for slot in slots collect (list slot slot)) ,object ,@body))))

(defun warn-user (backend control &rest arguments)
  "formatted_warning of the pdf backend"
  (report-warning (backend-host backend) "pdf backend" (apply #'format nil control arguments)))

(defvar *quiet-specials* nil "True while a virtual font writes a special.")

(defun give-warning (backend tag text)
  "Report a warning of lisptex-pdfpage. Without a TAG it is a line of its own."
  (let ((host (backend-host backend)))
    (cond (tag (report-warning host tag text))
          ((not *quiet-specials*)
           (pack:put-fresh-line (host-printer host))
           (nodes:put-text (host-printer host) text)))))

(defmethod initialize-instance :after ((backend pdf-backend) &key)
  (with-slots (host page-writer map-table) backend
    (setf page-writer (page:make-page-writer
                       :on-warning (lambda (tag text) (give-warning backend tag text))
                       :on-capture (lambda () (divert-printing host))
                       :while-capturing (lambda (function)
                                          (call-with-diverted-printing host function))
                       :take-captured (lambda () (take-diverted-printing host)))
          map-table (t1:make-map-table
                     :reader (lambda (name)
                               (multiple-value-bind (octets path) (read-data-file host :map name)
                                 (when octets
                                   (note-file host :map (or path name))
                                   (as-octets octets))))
                     :on-end (lambda () (note-file-end host :map))))))

(defmacro with-font-warnings ((backend) &body body)
  "Pass on the warnings and errors of lisptex-pdffont-t1."
  `(handler-bind ((t1:pdffont-warning
                    (lambda (warning)
                      (report-warning (backend-host ,backend) (t1:message-category warning)
                                      (t1:message-text warning))
                      (muffle-warning warning)))
                  (t1:pdffont-error
                    (lambda (condition)
                      (fail (t1:message-category condition) "~a" (t1:message-text condition)))))
     ,@body))

(defclass pdf-host (shipout-host)
  ((backend :initform nil))
  (:documentation "Mix this into a host to have the back end before the first page."))

(defgeneric host-backend (host)
  (:method ((host pdf-host))
    (with-slots (backend) host
      (or backend (setf backend (make-instance 'pdf-backend :host host))))))

(defmethod make-output-backend ((host shipout-host) (mode (eql :pdf)))
  (make-instance 'pdf-backend :host host))
(defmethod make-output-backend ((host pdf-host) (mode (eql :pdf))) (host-backend host))

(defun parameter-of (backend name) (pdf-parameter (backend-host backend) name))
(defun parameter-within (backend name low high) (max low (min high (parameter-of backend name))))
(defun flag-p (backend name) (plusp (parameter-of backend name)))

(defun text-of (backend tokens)
  "The octets of TOKENS as characters."
  (octets-string (tokens-octets (backend-host backend) tokens)))

(defun add-tokens (backend tokens)
  "pdf_print_toks"
  (when tokens
    (add-data (pdf-backend-document backend)
              (as-octets (tokens-octets (backend-host backend) tokens)))))

(defun add-literal-tokens (backend tokens)
  "lua_pdf_literal with noline=1"
  (when tokens
    (add-raw (pdf-backend-document backend)
             (as-octets (tokens-octets (backend-host backend) tokens)))))

(defun table-text (backend name)
  (let ((string (pdf-table-string (backend-host backend) name)))
    (and string (plusp (length string)) (octets-string (tokens-octets (backend-host backend)
                                                                      string)))))

(defun add-table-text (backend name)
  (add-data (pdf-backend-document backend) (or (table-text backend name) "")))

(defun add-parameter-tokens (backend name)
  (add-tokens backend (pdf-tokens (backend-host backend) name))
  (add-table-text backend name))

(defun set-document-version (backend &key major minor)
  "pdf.setmajorversion and pdf.setminorversion as far as the open document goes. The header keeps
what it has."
  (with-backend (document) backend
    (when major (setf (document-major-version document) major))
    (when minor (setf (document-minor-version document) minor))))

(defun digits (backend) (page:page-writer-decimal-digits (pdf-backend-page-writer backend)))

(defun add-lengths (backend &rest lengths)
  (dolist (length lengths) (add-points (pdf-backend-document backend) length (digits backend))))

(defun on-page-p (shipper) (eq (shipper-shipping shipper) :page))
