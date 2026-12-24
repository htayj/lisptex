(in-package :lisptex.fontlib)

;;; The font table of texfont.c. The engine subclasses FONT-TABLE and implements the generic
;;; functions below.

(defclass font-table ()
  ((fonts :initform (make-array 16 :initial-element nil :adjustable t) :reader table-fonts)
   (max-id :initform 0 :accessor max-font-id
           :documentation "font_id_maxval: not always the number of a font.")
   (vf-level :initform 0 :accessor vf-level)
   (state :initform nil :accessor font-table-state)
   (key-refs :initform nil :accessor key-refs)
   (function-wrapper :initform #'identity :accessor function-wrapper)
   (node-library :initarg :node-library :initform nil :accessor font-table-node-library
                 :documentation "The node library of the Lua state, for node commands in virtual
characters."))
  (:documentation "Texfonts by number. Number 0 is \\nullfont. A font source for lisptex-pack and
lisptex-math."))

(defgeneric current-font (table)
  (:documentation "The number of the current font.")
  (:method (table) (declare (ignore table)) 0))

(defgeneric (setf current-font) (id table)
  (:documentation "zset_cur_font: select font ID as its control sequence would, locally."))

(defgeneric named-font (table name)
  (:documentation "The number of the font the control sequence NAME (octets) selects, or NIL.")
  (:method (table name) (declare (ignore table name)) nil))

(defgeneric default-hyphen-char (table)
  (:method (table) (declare (ignore table)) 0))

(defgeneric default-skew-char (table)
  (:method (table) (declare (ignore table)) 0))

(defgeneric read-font-data (table kind name)
  (:documentation "The octets of the file for the font NAME, or NIL. KIND is :METRICS (TFM or OFM,
the callbacks find_font_file and read_font_file) or :VIRTUAL (VF or OVF, find_vf_file and
read_vf_file).")
  (:method (table kind name) (declare (ignore table kind name)) nil))

(defgeneric font-warning (table tag message)
  (:documentation "normal_warning")
  (:method (table tag message) (declare (ignore table)) (warn "~a: ~a" tag message)))

(defgeneric font-notice (table message)
  (:documentation "Print MESSAGE on a line of its own (print_nlp).")
  (:method (table message) (declare (ignore table)) (warn "~a" message)))

(defgeneric font-fatal-error (table tag message)
  (:documentation "normal_error, which ends the run. The default raises a Lua error.")
  (:method (table tag message) (declare (ignore table)) (raise "~a: ~a" tag message)))

(defgeneric report-oversized-font (table)
  (:documentation "The TeX error \"Font scaled to 2048pt or higher\" with the help line \"I will
ignore the scaling factor.\"")
  (:method (table) (declare (ignore table)) nil))

(defgeneric report-unloadable-font (table name size)
  (:documentation "The TeX error for a font of a virtual font that cannot be loaded, unless
\\suppressfontnotfounderror is set. The control sequence in the message is empty.")
  (:method (table name size) (declare (ignore table name size)) nil))

(defgeneric run-define-font-callback (table name size id)
  (:documentation "Run the define_font callback. Return :NONE if there is none, :DISABLED if it was
set to false, NIL if it failed, else T with the result on the top of the Lua stack.")
  (:method (table name size id) (declare (ignore table name size id)) :none))

(defgeneric dvi-output-p (table)
  (:documentation "Whether \\outputmode is, or is going to be, DVI.")
  (:method (table) (declare (ignore table)) nil))

(defun fail (table tag control &rest arguments)
  (let ((message (apply #'format nil control arguments)))
    (font-fatal-error table tag message)
    (raise "~a: ~a" tag message)))

(defparameter *vf-fatal-reasons*
  '(:vf-scaling ("vf" "vf scaling") :unexpected-eof ("virtual font" "unexpected eof")
    :invalid-dvi-command ("vf" "invalid DVI command (1)")))

(defmacro with-vf-errors ((table) &body body)
  `(handler-case (progn ,@body)
     (fonts:vf-fatal-error (condition)
       (destructuring-bind (tag message)
           (getf *vf-fatal-reasons* (fonts:font-error-reason condition)
                 (list "vf" (princ-to-string condition)))
         (fail ,table tag "~a" message)))))

(defun find-texfont (table id)
  "The texfont numbered ID, or NIL."
  (let ((fonts (table-fonts table)))
    (and (integerp id) (<= 0 id (max-font-id table)) (< id (length fonts)) (aref fonts id))))

(defun valid-font-p (table id) (and (find-texfont table id) t))

(defun install-font (table font &optional id)
  "Put the texfont FONT, or a completed font of LOAD-TFM, into the table and return its number, ID
or the first free one."
  (let* ((fonts (table-fonts table))
         (id (or id (position nil fonts) (length fonts))))
    (when (>= id (length fonts)) (adjust-array fonts (+ id 16) :initial-element nil))
    (setf (aref fonts id) font
          (max-font-id table) (max id (max-font-id table)))
    id))

(defun allocate-font (table)
  "new_font: the number of a new, blank font."
  (install-font table (fonts:make-texfont :name nil)))

(defun delete-font (table id)
  (when (find-texfont table id)
    (setf (aref (table-fonts table) id) nil)
    (when (= id (max-font-id table)) (decf (max-font-id table)))))

(defmethod initialize-instance :after ((table font-table) &key)
  (install-font table (fonts:make-texfont :name "nullfont" :area "" :touched t) 0))

(defun look-up-font (table name size)
  "tfm_lookup: the first font of that name and size, or 0. SIZE 0 stands for any."
  (loop for id from 1 to (max-font-id table)
        for font = (find-texfont table id)
        when (and font (equal name (fonts:font-name font))
                  (or (zerop size) (= size (fonts:font-size font))))
          return id
        finally (return 0)))

(defun font-label (font)
  "The name of FONT as printf shows it."
  (or (fonts:font-name font) "(null)"))

(defun existing-font (table id)
  (or (find-texfont table id) (error "There is no font ~a." id)))

(macrolet ((define-code (name accessor)
             `(progn
                (defun ,name (table id) (,accessor (existing-font table id)))
                (defun (setf ,name) (value table id)
                  (setf (,accessor (existing-font table id)) value)))))
  (define-code hyphen-char fonts:texfont-hyphen-char)
  (define-code skew-char fonts:texfont-skew-char))

(defun mark-font-touched (table id)
  "For scan_font_ident, when a font identifier was read. Lua can no longer change the font."
  (setf (fonts:texfont-touched (existing-font table id)) t))

(defun mark-font-used (table id)
  "For the back end, when it places the first character."
  (setf (fonts:texfont-used (existing-font table id)) t))

(defun copy-font (table id)
  "\\copyfont: the number of a copy."
  (install-font table (with-vf-errors (table) (fonts:copy-texfont-data (existing-font table id)))))

(defun letter-space (table id amount &key no-ligatures)
  "\\letterspacefont: the number of the virtual font."
  (install-font table (with-vf-errors (table)
                        (fonts:letter-space-font (existing-font table id) id amount
                                                 :no-ligatures no-ligatures))))
