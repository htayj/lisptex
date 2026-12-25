(in-package :lisptex.pdfbackend)

;;; Annotations, destinations and what links and threads share with them: a node with the rectangle
;;; it covers on the page.

(defstruct (mark (:constructor make-mark (node &key continued-p (margin 0)
                                               (width (nodes:region-width node))
                                               (height (nodes:region-height node))
                                               (depth (nodes:region-depth node)))))
  "The rectangle covered by NODE. CONTINUED-P is true of the parts of links that later boxes add.
The edges are in no particular order."
  (node nil)
  (continued-p nil :type boolean)
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (depth 0 :type fixnum)
  (margin 0 :type fixnum)
  (left 0 :type fixnum)
  (bottom 0 :type fixnum)
  (right 0 :type fixnum)
  (top 0 :type fixnum))

(defconstant +right-to-left+ 1)
(defconstant +downward-to-right+ 2)
(defconstant +downward-to-left+ 3)

(defconstant +left-skip-glue+ 8)
(defconstant +right-skip-glue+ 9)

(defconstant +literal+ 16)
(defconstant +late-literal+ 17)
(defconstant +object-reference+ 18)
(defconstant +annotation+ 19)
(defconstant +start-link+ 20)
(defconstant +end-link+ 21)
(defconstant +destination+ 22)
(defconstant +thread+ 24)
(defconstant +start-thread+ 25)
(defconstant +end-thread+ 26)
(defconstant +color-stack+ 29)
(defconstant +set-matrix+ 30)
(defconstant +save+ 31)
(defconstant +restore+ 32)
(defconstant +link-state+ 33)

(defun running-p (length) (= length nodes:+null-flag+))

(defun transformed-p (backend shipper)
  (and (on-page-p shipper) (page:matrix-active-p (pdf-backend-page-writer backend))))

(defun set-edges (backend shipper mark left bottom right top)
  (multiple-value-bind (left bottom right top)
      (cond ((transformed-p backend shipper)
             (setf (last-rectangle backend) (list left bottom right top))
             (page:transform-rectangle (pdf-backend-page-writer backend) left bottom right top))
            (t (values left bottom right top)))
    (setf (mark-left mark) left (mark-bottom mark) bottom
          (mark-right mark) right (mark-top mark) top)))

(defun place-at (shipper direction h v)
  (let ((place (make-place 0 0 direction)))
    (move-place place (shipper-place shipper) h v)
    (values (place-h place) (place-v place))))

(defun set-rectangle (backend shipper mark box h v
                      &key (width (mark-width mark)) (direction (shipper-direction shipper))
                           (shift 0) (inset shift))
  "set_rect_dimens: the rectangle of MARK at (H, V) in the list of BOX. Running dimensions reach to
the edges of BOX. SHIFT and INSET move the start and the end of a given WIDTH back."
  (let ((height (mark-height mark)) (depth (mark-depth mark)))
    (multiple-value-bind (left bottom)
        (place-at shipper direction (- shift)
                  (if (running-p depth) (- (nodes:box-depth box) v) depth))
      (multiple-value-bind (right top)
          (place-at shipper direction
                    (if (running-p width) (- (nodes:box-width box) h) (- width inset))
                    (- (if (running-p height) (+ (nodes:box-height box) v) height)))
        (set-edges backend shipper mark left bottom right top)))))

(defun add-rectangle (backend mark)
  (let ((margin (mark-margin mark)) (left (mark-left mark)) (right (mark-right mark))
        (bottom (mark-bottom mark)) (top (mark-top mark)))
    (add-lengths backend (- (min left right) margin) (- (min bottom top) margin)
                 (+ (max left right) margin) (+ (max bottom top) margin))))

(defun add-rectangle-entry (backend mark)
  (with-backend (document) backend
    (add-name document "Rect")
    (with-array (document) (add-rectangle backend mark))))

(defun forbid-in-form (shipper what)
  (unless (on-page-p shipper) (fail "pdf backend" "~a cannot be inside an xform" what)))

;;; Annotations

(defun reserve-annotation (backend) (create-object (pdf-backend-document backend) :annotation))

(defun define-annotation (backend &optional reserved)
  "The object number for a new annotation node: RESERVED if that is given and unused."
  (with-backend (document) backend
    (cond ((null reserved) (reserve-annotation backend))
          ((entry-data (entry-of-type document :annotation reserved))
           (fail "pdf backend" "annot object in use"))
          (t reserved))))

(defun place-annotation (backend shipper node box h v)
  (forbid-in-form shipper "annotations")
  (unless (shipper-doing-leaders shipper)
    (with-backend (document resources) backend
      (when (scheduled-p document (nodes:annotation-object node))
        (setf (nodes:annotation-object node) (reserve-annotation backend)))
      (let ((mark (make-mark node :margin (nodes:region-margin node)))
            (number (nodes:annotation-object node)))
        (set-rectangle backend shipper mark box h v)
        (setf (entry-data (entry document number)) mark)
        (add-resource document resources :annotation number)))))

(defun register-annotation (backend number)
  "pdf.registerannot: list the object NUMBER, of any type, among the annotations of the page."
  (with-backend (document resources) backend
    (add-resource document resources :annotation number)))

(defun write-annotations (backend)
  "Objects of other types were only registered, and whoever did that writes them. An annotation
that was reserved and never placed is made of LuaTeX's node 0, which is all zeros."
  (with-backend (document resources) backend
    (dolist (number (resource-list resources :annotation))
      (let* ((entry (entry document number)) (mark (entry-data entry)))
        (when (eq (entry-type entry) :annotation)
          (with-object (document number)
            (with-dictionary (document)
              (add-entry document "Type" :name "Annot")
              (cond (mark (add-tokens backend (nodes:annotation-data (mark-node mark)))
                          (add-rectangle-entry backend mark))
                    (t (add-name document "Rect")
                       (with-array (document)
                         (loop repeat 4 do (add-integer document 0))))))))))))

;;; Destinations

(defconstant +xyz+ 0)
(defconstant +fit+ 1)
(defconstant +fit-horizontally+ 2)
(defconstant +fit-vertically+ 3)
(defconstant +fit-box+ 4)
(defconstant +fit-box-horizontally+ 5)
(defconstant +fit-box-vertically+ 6)
(defconstant +fit-rectangle+ 7)

(defun destination-named-p (node) (plusp (nodes:destination-named node)))
(defun structure-destination-p (node) (/= 0 (nodes:destination-object node)))

(defun destination-type (node)
  (if (structure-destination-p node) :structure-destination :destination))

(defun warn-duplicate-destination (backend node)
  (warn-user backend "ignoring duplicate destination with the ~:[num '~d'~;name '~a'~]"
             (destination-named-p node)
             (identifier backend (nodes:destination-target node) (destination-named-p node))))

(defun check-destination (backend node)
  "Called when \\pdfextension dest has made NODE. If it is false the destination exists and the
node must be dropped."
  (with-backend (document) backend
    (let ((number (find-object document (destination-type node)
                               (identifier backend (nodes:destination-target node)
                                           (destination-named-p node)))))
      (or (null number)
          (null (entry-data (entry document number)))
          (warn-duplicate-destination backend node)))))

(defun place-destination (backend shipper node box h v)
  (forbid-in-form shipper "destinations")
  (unless (shipper-doing-leaders shipper)
    (with-backend (document resources) backend
      (let* ((number (get-object document (destination-type node)
                                 (identifier backend (nodes:destination-target node)
                                             (destination-named-p node))))
             (entry (entry document number)))
        (if (entry-data entry)
            (warn-duplicate-destination backend node)
            (let ((mark (make-mark node :margin (parameter-of backend :destination-margin)))
                  (kind (nodes:destination-kind node)))
              (setf (entry-data entry) mark)
              (add-resource document resources :destination number)
              (cond ((or (= kind +fit-rectangle+)
                         (and (transformed-p backend shipper)
                              (not (member kind (list +fit+ +fit-box+)))))
                     (set-rectangle backend shipper mark box h v))
                    (t (setf (mark-left mark) (shipper-h shipper)
                             (mark-top mark) (shipper-v shipper))))))))))

(defun write-view (backend mark)
  (with-backend (document) backend
    (let ((node (mark-node mark)))
      (flet ((view (name &rest lengths)
               (add-name document name)
               (apply #'add-lengths backend lengths)))
        (ecase (nodes:destination-kind node)
          (#.+xyz+
           (view "XYZ" (mark-left mark) (mark-top mark))
           (let ((zoom (nodes:destination-zoom node)))
             (add-raw document (if (zerop zoom)
                                   "null"
                                   (format nil "~d.~d" (truncate zoom 1000) (rem zoom 1000))))))
          (#.+fit+ (view "Fit"))
          (#.+fit-horizontally+ (view "FitH" (mark-top mark)))
          (#.+fit-vertically+ (view "FitV" (mark-left mark)))
          (#.+fit-box+ (view "FitB"))
          (#.+fit-box-horizontally+ (view "FitBH" (mark-top mark)))
          (#.+fit-box-vertically+ (view "FitBV" (mark-left mark)))
          (#.+fit-rectangle+ (view "FitR") (add-rectangle backend mark)))))))

(defun write-destinations (backend)
  (with-backend (document resources last-page) backend
    (dolist (number (resource-list resources :destination))
      (let* ((mark (entry-data (entry document number)))
             (node (mark-node mark))
             (structure (structure-destination-p node)))
        (flet ((view ()
                 (with-array (document)
                   (add-reference document
                                  (if structure (nodes:destination-object node) last-page))
                   (write-view backend mark))))
          (with-object (document number)
            (if (and (destination-named-p node) (not structure))
                (with-dictionary (document) (add-name document "D") (view))
                (view))))))))

(defun check-missing-destinations (backend type kind fallback)
  "Give the destinations that are referred to but do not exist the view FALLBACK writes."
  (with-backend (document) backend
    (do-objects (number entry document type)
      (unless (entry-data entry)
        (warn-user backend "unreferenced ~a with ~:[num '~d'~;name '~a'~]" kind
                   (stringp (entry-key entry)) (entry-key entry))
        (with-object (document number)
          (with-array (document)
            (funcall fallback)
            (add-name document "Fit")))))))
