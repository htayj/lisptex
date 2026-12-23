(in-package :lisptex.pdfbackend)

(defstruct (raw-object (:constructor make-raw-object (data &key attributes stream-p file-p
                                                                uncompressed-p)))
  "What \\pdfextension obj defines, as octets."
  (data nil :type octets)
  (attributes nil :type (or null octets))
  (stream-p nil :type boolean)
  (file-p nil :type boolean)
  (uncompressed-p nil :type boolean))

(defun reserve-object (backend) (create-object (pdf-backend-document backend) :object))

(defun define-object (backend tokens &key use-object attributes stream-p file-p uncompressed-p)
  "\\pdfextension obj: the number of a new object, or USE-OBJECT, which was reserved for it. The
object is only written when a page refers to it."
  (with-backend (document) backend
    (let* ((number (or use-object (reserve-object backend)))
           (entry (entry-of-type document :object number))
           (host (backend-host backend)))
      (when (or (scheduled-p document number) (entry-data entry))
        (fail "pdf backend" "scheduled object is already used"))
      (setf (entry-data entry)
            (make-raw-object (as-octets (tokens-octets host tokens))
                             :attributes (and attributes
                                              (as-octets (tokens-octets host attributes)))
                             :stream-p stream-p :file-p file-p :uncompressed-p uncompressed-p))
      number)))

(defun refer-to-object (backend number)
  "\\pdfextension refobj, when it is shipped out."
  (with-backend (document resources) backend
    (entry-of-type document :object number)
    (unless (scheduled-p document number)
      (add-resource document resources :object number))))

(defun raw-object-contents (backend object)
  (if (raw-object-file-p object)
      (let ((name (octets-string (raw-object-data object))) (host (backend-host backend)))
        (multiple-value-bind (octets path) (read-data-file host :data name)
          (declare (ignore path))
          (unless octets (fail "pdf backend" "cannot open file for embedding"))
          (when (zerop (length octets)) (fail "pdf backend" "empty file for embedding"))
          (note-file host :data name)
          (as-octets octets)))
      (raw-object-data object)))

(defun write-object (backend number)
  (with-backend (document) backend
    (let* ((object (or (entry-data (entry document number)) (fail "pdf backend" "invalid object")))
           (data (raw-object-contents backend object))
           (level (document-compress-level document)))
      (when (raw-object-uncompressed-p object)
        ;; LuaTeX does not turn the compression of objects back on after this.
        (setf (document-compress-level document) 0
              (document-object-compress-level document) 0))
      (if (raw-object-stream-p object)
          (with-stream-object (document number data)
            (when (raw-object-attributes object)
              (add-raw document (raw-object-attributes object))))
          (with-object (document number (if (raw-object-uncompressed-p object)
                                            +never-in-stream+
                                            1))
            (out document data)))
      (setf (document-compress-level document) level))))

(defun write-object-now (backend shipper number)
  "\\immediate\\pdfextension obj"
  (ensure-header-written shipper)
  (write-object backend number))

(defun write-pending-objects (backend)
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :object))
      (unless (written-p document number) (write-object backend number)))))
