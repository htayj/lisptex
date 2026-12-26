(in-package :lisptex.pdfbackend)

;;; pdf_begin_page and pdf_end_page. The contents of a page or form are collected by lisptex-pdfpage
;;; and written when it ends, which leaves the order of the file as LuaTeX has it.

(defmethod reference-point ((backend pdf-backend) shipper)
  (values (parameter-of backend :h-origin)
          (- (shipper-page-height shipper) (parameter-of backend :v-origin))))

(defmethod shipout:begin-page ((backend pdf-backend) shipper box)
  (declare (ignore box))
  (with-backend (document resources last-page last-stream) backend
    (setf resources (make-resources (create-object document :other)))
    (cond ((on-page-p shipper)
           (setf last-page (page-object-number backend (1+ (shipper-total-pages shipper)))
                 (entry-data (entry document last-page)) t
                 last-stream (create-object document :page-stream)))
          (t (setf last-stream (current-form backend))))
    (page:begin-page (pdf-backend-page-writer backend) :kind (shipper-shipping shipper)
                     :x (shipper-h shipper) :y (shipper-v shipper))))

(defun page-object-number (backend page)
  "\\pdffeedback pageref"
  (get-object (pdf-backend-document backend) :page page))

(defun undivert-pages (backend from to)
  (merge-page-lists (page-lists backend) from to))

(defun write-contents (backend shipper octets)
  (with-backend (document last-stream) backend
    (with-stream-object (document last-stream octets)
      (unless (on-page-p shipper)
        (write-form-entries backend shipper (form-of document last-stream))))))

(defun write-references (document numbers)
  "A new array of NUMBERS, for the object that REFER writes a reference to."
  (with-array (document) (dolist (number numbers) (add-reference document number))))

(defun write-page (backend shipper)
  "The page dictionary and the arrays of annotations and beads it refers to."
  (with-backend (document resources last-page last-stream page-group) backend
    (let* ((parent (append-page document (page-lists backend) last-page
                                (page-list-of (backend-host backend)
                                              (shipper-total-pages shipper))))
           (annotations (append (resource-list resources :annotation)
                                (resource-list resources :link)))
           (beads (resource-list resources :bead))
           (annotations-number 0)
           (beads-number 0))
      (with-object (document last-page)
        (with-dictionary (document)
          (add-entries document "Type" :name "Page" "Contents" :reference last-stream
                                "Resources" :reference (resources-number resources))
          (unless (flag-p backend :omit-mediabox)
            (add-name document "MediaBox")
            (with-array (document)
              (add-integer document 0)
              (add-integer document 0)
              (add-lengths backend (shipper-page-width shipper) (shipper-page-height shipper))))
          (add-parameter-tokens backend :page-attributes)
          (add-entry document "Parent" :reference parent)
          (unless (zerop page-group) (add-entry document "Group" :reference page-group))
          (when annotations
            (setf annotations-number (create-object document :annotations))
            (add-entry document "Annots" :reference annotations-number))
          (when beads
            (setf beads-number (create-object document :beads))
            (add-entry document "B" :reference beads-number))))
      (setf page-group 0)
      (when annotations
        (with-object (document annotations-number) (write-references document annotations)))
      (when beads
        (with-object (document beads-number) (write-references document beads))))))

(defun add-resource-names (document name-of numbers suffix)
  (dolist (number numbers)
    (add-entry document (format nil "~a~@[~a~]" (funcall name-of number) suffix)
               :reference number)))

(defun write-procedure-sets (backend fonts images)
  (with-backend (document) backend
    (let ((sets (reduce #'logior images
                        :key (lambda (number)
                               (image:image-dict-procset
                                (image:image-dict-of (image-of backend number))))
                        :initial-value 0)))
      (add-name document "ProcSet")
      (with-array (document)
        (add-name document "PDF")
        (when fonts (add-name document "Text"))
        (loop for (name bit) in `(("ImageB" ,image:+procset-image-b+)
                                  ("ImageC" ,image:+procset-image-c+)
                                  ("ImageI" ,image:+procset-image-i+))
              when (logtest bit sets) do (add-name document name))))))

(defun write-resources (backend shipper)
  (with-backend (document resources resource-suffix) backend
    (let ((fonts (resource-list resources :font))
          (forms (resource-list resources :form))
          (images (resource-list resources :image)))
      (with-object (document (resources-number resources))
        (with-dictionary (document)
          (cond ((on-page-p shipper) (add-parameter-tokens backend :page-resources))
                (t (let ((form (form-of document (current-form backend))))
                     (add-parameter-tokens backend :form-resources)
                     (add-tokens backend (form-resources form))
                     (add-literal-tokens backend (form-resources-string form)))))
          (flet ((name-with (prefix)
                   (lambda (number)
                     (format nil "~a~d" prefix (entry-key (entry document number))))))
            (when fonts
              (add-name document "Font")
              (with-dictionary (document)
                (add-resource-names document (name-with "F") fonts resource-suffix)))
            (when (or forms images)
              (add-name document "XObject")
              (with-dictionary (document)
                (add-resource-names document (name-with "Fm") forms resource-suffix)
                (add-resource-names document (name-with "Im") images resource-suffix))))
          (when (and (= (document-major-version document) 1)
                     (not (flag-p backend :omit-procset)))
            (write-procedure-sets backend fonts images)))))))

(defmethod shipout:end-page ((backend pdf-backend) shipper)
  (let ((content (page:end-page (pdf-backend-page-writer backend)))
        (host (backend-host backend)))
    (write-contents backend shipper (page:page-content-octets content))
    (notify host (if (on-page-p shipper) :page-finished :form-finished))
    (when (on-page-p shipper) (write-page backend shipper))
    (write-pending-objects backend)
    (write-pending-forms backend shipper)
    (write-pending-images backend)
    (when (on-page-p shipper)
      (write-annotations backend)
      (write-links backend)
      (write-destinations backend)
      (write-bead-rectangles backend))
    (write-resources backend shipper)))
