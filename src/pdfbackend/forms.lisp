(in-package :lisptex.pdfbackend)

(defstruct (form (:constructor make-form (box type attributes resources margin
                                          &aux (width (nodes:box-width box))
                                               (height (nodes:box-height box))
                                               (depth (nodes:box-depth box)))))
  (box nil)
  (type 0 :type fixnum)
  (attributes nil)
  (resources nil)
  (margin 0 :type fixnum)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (depth 0 :type fixnum))

(defun define-form (backend box &key (type 0) attributes resources margin)
  "\\pdfextension xform (\\saveboxresource): the number of a form showing BOX, which now belongs to
the form."
  (unless box (fail "pdf backend" "xforms cannot be used with a void box"))
  (with-backend (document) backend
    (let ((number (create-object document :form (incf (form-count backend)))))
      (setf (entry-data (entry document number))
            (make-form box type attributes resources
                       (or margin (parameter-of backend :form-margin))))
      number)))

(defun form-of (document number) (entry-data (entry-of-type document :form number)))

(defun form-dimensions (backend number)
  "Width, height and depth."
  (let ((form (form-of (pdf-backend-document backend) number)))
    (values (form-width form) (form-height form) (form-depth form))))

(defun resource-rule (subtype number width height depth)
  (let ((rule (nodes:new-node nodes:+rule+ subtype)))
    (setf (nodes:rule-width rule) width
          (nodes:rule-height rule) height
          (nodes:rule-depth rule) depth
          (nodes:rule-index rule) number)
    rule))

(defun partial-size (width height depth)
  "The lengths that are NIL are running."
  (image:make-scaled-whd :wd (or width nodes:+null-flag+) :ht (or height nodes:+null-flag+)
                         :dp (or depth nodes:+null-flag+)))

(defun scaled-dimensions (natural width height depth)
  "tex_scale of the three NATURAL lengths."
  (if (or width height depth)
      (let ((size (image:tex-scale (apply #'partial-size natural)
                                   (partial-size width height depth))))
        (values (image:scaled-whd-wd size) (image:scaled-whd-ht size)
                (image:scaled-whd-dp size)))
      (values-list natural)))

(defconstant +form-rule+ 1)
(defconstant +image-rule+ 2)

(defun form-rule (backend number &key width height depth)
  "The rule node of \\pdfextension refxform (\\useboxresource)."
  (multiple-value-call #'resource-rule +form-rule+ number
    (scaled-dimensions (multiple-value-list (form-dimensions backend number))
                       width height depth)))

(defconstant +overflow+ (- (ash 1 31)) "What C makes of an infinite double.")

(defun place-form (backend shipper rule)
  (with-backend (document resources) backend
    (let* ((number (nodes:rule-index rule))
           (form (form-of document number))
           (one 1000000)
           (width (nodes:rule-width rule))
           (height (nodes:rule-height rule))
           (depth (nodes:rule-depth rule)))
      (flet ((ratio (new old)
               (if (zerop old) +overflow+ (values (arith:ext-xn-over-d one new old)))))
        (page:place-xobject
         (pdf-backend-page-writer backend) (form-name document number)
         (if (and (= width (form-width form)) (= height (form-height form))
                  (= depth (form-depth form)))
             (list one 0 0 one)
             (list (ratio width (form-width form)) 0 0
                   (ratio (+ height depth) (+ (form-height form) (form-depth form)))))
         6 (shipper-h shipper) (shipper-v shipper)))
      (add-resource document resources :form number))))

(defun form-name (document number) (format nil "Fm~d" (entry-key (entry document number))))

(defun write-form-entries (backend shipper form)
  "The entries of the form dictionary."
  (with-backend (document resources) backend
    (let ((type (form-type form)) (margin (form-margin form)))
      (when (= type 0)
        (add-entries document "Type" :name "XObject" "Subtype" :name "Form"
                              "FormType" :integer 1))
      (add-parameter-tokens backend :form-attributes)
      (add-tokens backend (form-attributes form))
      (when (member type '(0 1 3))
        (add-name document "BBox")
        (with-array (document)
          (add-lengths backend (- margin) (- margin)
                       (+ (shipper-page-width shipper) margin)
                       (+ (shipper-page-height shipper) margin))))
      (when (member type '(0 2 3))
        (add-name document "Matrix")
        (with-array (document) (dolist (n '(1 0 0 1 0 0)) (add-integer document n))))
      (add-entry document "Resources" :reference (resources-number resources)))))

(defun ship-form (backend shipper number)
  "Write the form NUMBER while the end of a page or of another form is being written."
  (with-backend (document resources current-form last-stream) backend
    (let ((page-resources resources) (form current-form)
          (width (shipper-page-width shipper)) (height (shipper-page-height shipper))
          (place (shipout::shipper-place shipper)) (shipping (shipper-shipping shipper))
          (origin-h (shipper-origin-h shipper)) (origin-v (shipper-origin-v shipper)))
      (setf current-form number)
      (ship-out shipper (form-box (form-of document number)) :form)
      (setf resources page-resources
            current-form form
            (shipout::shipper-page-width shipper) width
            (shipout::shipper-page-height shipper) height
            (shipout::shipper-place shipper) place
            (shipout::shipper-shipping shipper) shipping
            (shipout::shipper-origin-h shipper) origin-h
            (shipout::shipper-origin-v shipper) origin-v))))

(defun write-pending-forms (backend shipper)
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :form))
      (unless (written-p document number) (ship-form backend shipper number)))))

(defun write-form-now (backend shipper number)
  "\\immediate\\pdfextension xform"
  (ensure-header-written shipper)
  (ship-form backend shipper number))
