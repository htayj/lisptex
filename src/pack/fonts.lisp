(in-package :lisptex.pack)

(defgeneric char-dimensions (fonts font char)
  (:documentation "Width, height and depth of CHAR in the font numbered FONT; zeros if missing."))

(defgeneric char-known-p (fonts font char))

(defgeneric char-expansion (fonts font char)
  (:documentation "\\efcode, in thousandths."))

(defgeneric char-protrusion (fonts font char side)
  (:documentation "\\lpcode or \\rpcode in thousandths of a quad; SIDE is :LEFT or :RIGHT."))

(defgeneric font-expansion (fonts font)
  (:documentation "The stretch limit, shrink limit and step of \\expandglyphsinfont, or zeros."))

(defgeneric font-quad (fonts font))

(defgeneric note-lost-char (fonts font char)
  (:documentation "char_warning, called when \\tracinglostchars exceeds 3.")
  (:method (fonts font char) (declare (ignore fonts font char)) nil))

(defstruct (entry (:constructor make-entry (font)))
  (font nil :type fonts:font)
  (stretch 0 :type halfword)
  (shrink 0 :type halfword)
  (step 0 :type halfword)
  (expansions (make-hash-table) :type hash-table)
  (left-protrusions (make-hash-table) :type hash-table)
  (right-protrusions (make-hash-table) :type hash-table))

(defclass font-table ()
  ((entries :initform (make-hash-table) :reader entries))
  (:documentation "Fonts of the fonts module by number, with their microtypographic settings."))

(defun entry (table font)
  (or (gethash font (entries table))
      (error "There is no font ~a." font)))

(defun add-font (table number font)
  (setf (gethash number (entries table)) (make-entry font))
  table)

(defun set-font-expansion (table font stretch shrink step)
  (let ((entry (entry table font)))
    (setf (entry-stretch entry) stretch
          (entry-shrink entry) shrink
          (entry-step entry) step)))

(defun set-code (table font char codes value)
  (when (char-known-p table font char)
    (setf (gethash char (funcall codes (entry table font))) value)))

(defun set-char-expansion (table font char value)
  (set-code table font char #'entry-expansions value))

(defun set-char-protrusion (table font char side value)
  (set-code table font char
            (ecase side (:left #'entry-left-protrusions) (:right #'entry-right-protrusions))
            value))

(defmethod char-dimensions ((table font-table) font char)
  (let ((metric (fonts:find-char (entry-font (entry table font)) char)))
    (if metric
        (values (fonts:metric-width metric) (fonts:metric-height metric)
                (fonts:metric-depth metric))
        (values 0 0 0))))

(defmethod char-known-p ((table font-table) font char)
  (fonts:char-exists-p (entry-font (entry table font)) char))

(defmethod char-expansion ((table font-table) font char)
  (values (gethash char (entry-expansions (entry table font))
                   (if (char-known-p table font char) 1000 0))))

(defmethod char-protrusion ((table font-table) font char side)
  (let ((entry (entry table font)))
    (values (gethash char
                     (if (eq side :left)
                         (entry-left-protrusions entry)
                         (entry-right-protrusions entry))
                     0))))

(defmethod font-expansion ((table font-table) font)
  (let ((entry (entry table font)))
    (values (entry-stretch entry) (entry-shrink entry) (entry-step entry))))

(defmethod font-quad ((table font-table) font)
  (fonts:font-param (entry-font (entry table font)) 6))
