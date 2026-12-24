(in-package #:lisptex.engine)

;;; The \\pdfvariable parameters in the order of pdftables.h, and what the PDF primitives remember.

(defparameter *backend-integers*
  #(:compress-level :decimal-digits :image-resolution :pk-resolution :unique-resource-names
    :major-version :minor-version :page-box :inclusion-error-level :ignore-unknown-images
    :gamma :image-apply-gamma :image-gamma :image-hicolor :image-add-filename
    :object-compress-level :inclusion-copy-fonts :gen-tounicode :pk-fixed-dpi
    :suppress-optional-info :omit-cidset :recompress :omit-charset :omit-infodict
    :omit-mediabox :linking :omit-procset :ptex-prefix))

(defparameter *backend-dimensions*
  #(:h-origin :v-origin :thread-margin :destination-margin :link-margin :form-margin))

(defparameter *backend-token-lists*
  #(:page-attributes :page-resources :pages-attributes :form-attributes :form-resources
    :pk-mode :trailer-id))

(defstruct (pdf-state (:conc-name pdf-))
  (last-object 0 :type fixnum)
  (last-annotation 0 :type fixnum)
  (last-link 0 :type fixnum)
  (return-value 0 :type fixnum)
  (last-form 0 :type fixnum)
  (last-image 0 :type fixnum)
  (last-image-pages 0 :type fixnum)
  (table-strings (make-hash-table) :type hash-table)
  (font-attributes (make-hash-table) :type hash-table)
  (start-time nil))

(defmacro with-backend-errors (&body body)
  "The errors of the back end and of the image readers are normal_error in LuaTeX."
  `(handler-case (progn ,@body)
     (pb:pdfbackend-error (condition)
       (normal-error (pb::error-kind condition) (pb::error-message condition)))
     (lisptex.pdfpage:pdfpage-error (condition)
       (normal-error "pdf backend" (princ-to-string condition)))
     (lisptex.pdfimage:image-error (condition)
       (normal-error "pdf backend" (princ-to-string condition)))))
