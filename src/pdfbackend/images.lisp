(in-package :lisptex.pdfbackend)

(defun page-box (backend)
  "What \\pdfvariable pagebox stands for. get_pagebox stops at the crop box for unknown values."
  (case (parameter-of backend :page-box)
    (1 :media) (3 :bleed) (4 :trim) (5 :art) (t :crop)))

(defun find-image-file (backend name)
  (nth-value 1 (read-data-file (backend-host backend) :image name)))

(defun images-context (backend)
  (or (image-context backend)
      (flet ((value (name) (parameter-of backend name)))
        (setf (image-context backend)
              (image:make-image-context
               :gamma (value :gamma) :image-gamma (value :image-gamma)
               :image-apply-gamma (value :image-apply-gamma)
               :image-hicolor (value :image-hicolor)
               :image-resolution (value :image-resolution)
               :image-add-filename (value :image-add-filename)
               :suppress-optional-info (value :suppress-optional-info)
               :recompress (value :recompress)
               :ptex-prefix (flag-p backend :ptex-prefix)
               :pdf-major-version (value :major-version)
               :pdf-minor-version (value :minor-version)
               :inclusion-error-level (value :inclusion-error-level)
               :ignore-unknown-images (flag-p backend :ignore-unknown-images)
               :pagebox (page-box backend)
               :content-hook (lambda (octets)
                               (process-image-content (backend-host backend) octets))
               :find-file-hook (lambda (name &rest rest)
                                 (declare (ignore rest))
                                 (find-image-file backend name))
               :warning-hook (lambda (tag text) (give-warning backend tag text)))))))

(defun install-image (backend image)
  "Give IMAGE, an image of lisptex-pdfimage, an object and return its number."
  (with-backend (document images) backend
    (let* ((context (images-context backend)) (dictionary (image:image-dict-of image)))
      (image:scan-image context image)
      (when (zerop (image:image-dict-objnum dictionary))
        (let ((index (incf (image:image-context-ximage-count context))))
          (setf (image:image-dict-objnum dictionary) (create-object document :image index)
                (image:image-dict-index dictionary) index)))
      (setf (gethash (image:image-dict-index dictionary) images) image)
      (image:image-dict-objnum dictionary))))

(defun define-image (backend file-name &rest options &key &allow-other-keys)
  "\\pdfextension ximage (\\saveimageresource). OPTIONS are those of lisptex-pdfimage's NEW-IMAGE."
  (let* ((*current-file* file-name)
         (image (apply #'image:new-image (images-context backend)
                       :filename file-name
                       (append options (list :pagebox (page-box backend)))))
         (dictionary (image:image-dict-of image)))
    (setf (image:image-dict-width dictionary) (image:image-width image)
          (image:image-dict-height dictionary) (image:image-height image)
          (image:image-dict-depth dictionary) (image:image-depth image))
    (install-image backend image)))

(defun image-of (backend number)
  (gethash (entry-key (entry-of-type (pdf-backend-document backend) :image number))
           (images backend)))

(defun image-pages (backend number)
  (image:image-dict-total-pages (image:image-dict-of (image-of backend number))))

(defun image-rule (backend number &key width height depth)
  "The rule node of \\pdfextension refximage (\\useimageresource). Rules know images by their
index. An image used without a size has the one it was saved with, scaled for the resolution of the
moment of use."
  (let ((dictionary (image:image-dict-of (image-of backend number))))
    (if (eq (image:image-dict-state dictionary) :new)
        (progn (report-warning (backend-host backend) "image"
                               "don't rely on the image data to be okay")
               (resource-rule +image-rule+ 0 0 0 0))
        (let ((size (image:scale-image dictionary
                                       (if (or width height depth)
                                           (partial-size width height depth)
                                           (image:make-scaled-whd
                                            :wd (image:image-dict-width dictionary)
                                            :ht (image:image-dict-height dictionary)
                                            :dp (image:image-dict-depth dictionary)))
                                       0 (parameter-of backend :image-resolution))))
          (resource-rule +image-rule+ (image:image-dict-index dictionary)
                         (image:scaled-whd-wd size) (image:scaled-whd-ht size)
                         (image:scaled-whd-dp size))))))

(defun place-image-rule (backend shipper rule)
  "pdf_place_image"
  (place-image backend shipper
               (image:image-dict-of (or (gethash (nodes:rule-index rule) (images backend))
                                        (fail "pdf backend" "no image ~d"
                                              (nodes:rule-index rule))))
               (nodes:rule-width rule) (nodes:rule-height rule) (nodes:rule-depth rule)
               (nodes:rule-transform rule)))

(defun place-packet-image (backend shipper image)
  "vf_out_image"
  (install-image backend image)
  (place-image backend shipper (image:image-dict-of image)
               (image:image-width image) (image:image-height image) (image:image-depth image)
               (image:image-transform image)))

(defun place-image (backend shipper dictionary width height depth transform)
  "place_img"
  (with-backend (document resources page-group) backend
    (multiple-value-bind (matrix digits)
        (image-matrix dictionary width height depth transform
                      (shipper-h shipper) (shipper-v shipper))
      (destructuring-bind (a b c d h v) matrix
        (when (zerop page-group) (setf page-group (image:image-dict-group-ref dictionary)))
        (page:place-xobject (pdf-backend-page-writer backend)
                            (format nil "Im~d" (image:image-dict-index dictionary))
                            (list a b c d) digits h v)))
    (add-resource document resources :image (image:image-dict-objnum dictionary))))

(defconstant +hundred-points+ (truncate (* 7227 65536) 72) "one_hundred_bp")

(defun image-matrix (dictionary width height depth transform h v)
  "place_img: the matrix as six integers, a to d scaled by the power of ten given by the second
value and the last two a position on the page."
  (let* ((pdf (member (image:image-dict-image-type dictionary) '(:pdf :pdfmemstream :pdfstream)))
         (total (+ height depth))
         (turns (logand (+ transform (image:image-dict-rotation dictionary)) 3))
         (a (/ 1d6 (if pdf (image:image-dict-xsize dictionary) +hundred-points+)))
         (d (/ 1d6 (if pdf (image:image-dict-ysize dictionary) +hundred-points+)))
         (b 0d0) (c 0d0)
         (x (if pdf (/ (float (image:image-dict-xorig dictionary) 1d0)
                       (image:image-dict-xsize dictionary))
                0d0))
         (y (if pdf (/ (float (image:image-dict-yorig dictionary) 1d0)
                       (image:image-dict-ysize dictionary))
                0d0))
         (mirrored (> (logand transform 7) 3)))
    (when mirrored (setf a (- a) x (- x)))
    (ecase turns
      (0)
      (1 (setf b a c (- d) a 0d0 d 0d0)
       (psetf y x x (- y)))
      (2 (setf a (- a) d (- d) x (- x) y (- y)))
      (3 (setf b (- a) c d a 0d0 d 0d0)
       (psetf y (- x) x y)))
    (let ((left (- h (* x width))) (bottom (- v (* y total))))
      (ecase (logand (+ transform (image:image-dict-rotation dictionary) (if mirrored 1 0)) 3)
        (0)
        (1 (incf left width))
        (2 (incf left width) (incf bottom total))
        (3 (incf bottom total)))
      (flet ((rounded (n)
               (if (minusp n) (- (values (floor (+ (- n) 0.5d0)))) (values (floor (+ n 0.5d0))))))
        (values (mapcar #'rounded (list (* a width) (* b total) (* c width) (* d total)
                                        left bottom))
                (if pdf 6 4))))))

(defun writer-of (backend)
  (with-backend (document object-writer) backend
    (or object-writer
        (setf object-writer (make-object-writer document (digits backend))))))

(defun write-image (backend number)
  "pdf_write_image"
  (unless (draft-p backend) (write-image-file backend number)))

(defun write-image-file (backend number)
  "write_img"
  (let ((image (image-of backend number)) (host (backend-host backend)))
    (note-file host :image (or (image:image-dict-filepath (image:image-dict-of image)) ""))
    (image:write-image (images-context backend) (writer-of backend) image)
    (note-file-end host :image)))

(defmacro with-initial-image-settings ((context) &body body)
  "Run BODY with what LuaTeX uses before it loads \\pdfvariable imagehicolor and imageapplygamma,
which it does when it writes the header."
  `(let ((hicolor (image:image-context-image-hicolor ,context))
         (apply-gamma (image:image-context-image-apply-gamma ,context)))
     (setf (image:image-context-image-hicolor ,context) 1
           (image:image-context-image-apply-gamma ,context) 0)
     (unwind-protect (progn ,@body)
       (setf (image:image-context-image-hicolor ,context) hicolor
             (image:image-context-image-apply-gamma ,context) apply-gamma))))

(defun write-image-now (backend shipper number &key in-draft-mode)
  "\\immediate\\pdfextension ximage, and with IN-DRAFT-MODE true img.immediatewrite, which does not
look at the mode. LuaTeX decides how to convert an image before it writes the header the object
needs."
  (unless (written-p (pdf-backend-document backend) number)
    (flet ((write-it ()
             (if in-draft-mode
                 (write-image-file backend number)
                 (write-image backend number))))
      (cond ((shipper-header-written shipper) (write-it))
            (t (ensure-header-written shipper)
               (with-initial-image-settings ((images-context backend)) (write-it)))))))

(defun write-pending-images (backend)
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :image))
      (unless (written-p document number) (write-image backend number)))))

(defun flush-shared-image-objects (backend)
  "The page 0 objects of JBIG2 files."
  (image:flush-pending-images (images-context backend) (writer-of backend)))
