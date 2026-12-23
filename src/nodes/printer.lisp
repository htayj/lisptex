(in-package :lisptex.nodes)

(defclass printer ()
  ((escape-char :initarg :escape-char :initform 92 :accessor printer-escape-char)
   (depth :initarg :depth :initform 0 :accessor printer-depth
          :documentation "\\showboxdepth")
   (breadth :initarg :breadth :initform 0 :accessor printer-breadth
            :documentation "\\showboxbreadth")
   (tracing-fonts :initarg :tracing-fonts :initform 0 :accessor printer-tracing-fonts)
   (short-display-font :initform 0 :accessor printer-short-display-font)
   (nesting :initform (make-array 16 :element-type 'character :adjustable t :fill-pointer 0)
            :reader printer-nesting))
  (:documentation "Where node displays go. Subclasses implement the output operations and
describe fonts, tokens and PDF objects, which belong to other modules."))

(defgeneric put-code (printer code)
  (:documentation "TeX's print of a character code: from #x110000 on, the byte CODE - #x110000."))

(defgeneric put-text (printer string)
  (:documentation "LuaTeX's tprint, which breaks long lines at other places than PUT-CODE."))

(defgeneric put-line-break (printer)
  (:documentation "print_ln"))

(defgeneric put-tokens (printer tokens)
  (:documentation "Show the token list TOKENS, without the braces. NIL is the empty list."))

(defgeneric put-glyph (printer glyph)
  (:documentation "Show the character of GLYPH; the place of the glyph_info callback.")
  (:method (printer glyph) (put-code printer (glyph-char glyph))))

(defgeneric put-object (printer object)
  (:documentation "What \\pdfrefobj shows of the PDF object numbered OBJECT.")
  (:method (printer object) (declare (ignore printer object)) nil))

(defgeneric describe-font (printer font)
  (:documentation "NIL if FONT is not a valid font. Otherwise its file name, its control sequence
name or NIL, its size and its design size.")
  (:method (printer font)
    (declare (ignore printer))
    (and (eql font 0) (values "nullfont" "nullfont" 0 0))))

(defclass stream-printer (printer)
  ((stream :initarg :stream :initform *standard-output* :accessor printer-stream))
  (:documentation "Writes to a character stream, without line breaking or escaping."))

(defmethod put-code ((printer stream-printer) code)
  (write-char (code-char (if (>= code #x110000) (- code #x110000) code))
              (printer-stream printer)))

(defmethod put-text ((printer stream-printer) string)
  (write-string string (printer-stream printer)))

(defmethod put-line-break ((printer stream-printer))
  (terpri (printer-stream printer)))

(defmethod put-tokens ((printer stream-printer) tokens)
  (when tokens (princ tokens (printer-stream printer))))

(defun put-string (printer string)
  "A string from TeX's pool, printed character by character."
  (map nil (lambda (char) (put-code printer (char-code char))) string))

(defun put-escape (printer)
  (let ((escape (printer-escape-char printer)))
    (when (< -1 escape #x110000)
      (put-code printer escape))))

(defun put-escaped (printer string)
  (put-escape printer)
  (put-text printer string))

(defun put-integer (printer integer)
  (put-string printer (format nil "~d" integer)))

(defun put-decimal (printer decimal)
  "DECIMAL is a formatted scaled value; LuaTeX prints its fraction in one piece."
  (let ((point (position #\. decimal)))
    (put-string printer (subseq decimal 0 point))
    (put-text printer (subseq decimal point))))

(defun put-scaled (printer scaled)
  (put-decimal printer (arith:format-scaled scaled)))

(defun put-order (printer order unit)
  (cond ((not (<= 0 order 4)) (put-text printer "foul"))
        ((plusp order)
         (put-text printer "fi")
         (loop repeat (1- order) do (put-code printer (char-code #\l))))
        (unit (put-text printer unit))))

(defun put-glue (printer amount order &optional unit)
  (put-scaled printer amount)
  (put-order printer order unit))

(defun put-glue-set (printer ratio order)
  (let ((text (arith:format-glue-set ratio :normal)))
    (cond ((char= (char text 0) #\>)
           (put-code printer (char-code #\>))
           (put-decimal printer (subseq text 1)))
          ((char= (char text 0) #\<)
           (put-text printer "< -")
           (put-decimal printer (subseq text 3)))
          (t (put-decimal printer text)))
    (put-order printer order nil)))

(defun put-spec (printer spacing &optional unit)
  "SPACING is a glue, glue specification or math node, or NIL for zero glue."
  (cond ((null spacing) (put-scaled printer 0) (when unit (put-text printer unit)))
        (t
         (put-scaled printer (spacing-width spacing))
         (when unit (put-text printer unit))
         (unless (zerop (spacing-stretch spacing))
           (put-text printer " plus ")
           (put-glue printer (spacing-stretch spacing) (spacing-stretch-order spacing) unit))
         (unless (zerop (spacing-shrink spacing))
           (put-text printer " minus ")
           (put-glue printer (spacing-shrink spacing) (spacing-shrink-order spacing) unit)))))

(defun put-rule-dimension (printer dimension)
  (if (= dimension +null-flag+)
      (put-code printer (char-code #\*))
      (put-scaled printer dimension)))

(defun put-dimensions (printer height depth width put-dimension)
  "(HEIGHT+DEPTH)xWIDTH after the opening parenthesis."
  (funcall put-dimension printer height)
  (put-code printer (char-code #\+))
  (funcall put-dimension printer depth)
  (put-text printer ")x")
  (funcall put-dimension printer width))

(defun put-braced-tokens (printer tokens)
  (put-code printer (char-code #\{))
  (put-tokens printer tokens)
  (put-code printer (char-code #\})))

(defun put-font-identifier (printer font)
  "FONT must be valid."
  (multiple-value-bind (name identifier size design-size) (describe-font printer font)
    (let ((tracing (printer-tracing-fonts printer))
          (scaled (/= size design-size)))
      (flet ((put-size (at)
               (put-text printer at)
               (put-scaled printer size)
               (put-text printer "pt")))
        (cond ((<= 2 tracing 6)
               (put-text printer "<")
               (when (>= tracing 4) (put-integer printer font))
               (when (>= tracing 5) (put-text printer ": "))
               (unless (= tracing 4)
                 (put-text printer name)
                 (when (or scaled (member tracing '(3 6)))
                   (put-size " @ ")))
               (put-code printer (char-code #\>)))
              (t
               (cond (identifier (put-escape printer) (put-string printer identifier))
                     (t (put-escaped printer "FONT") (put-integer printer font)))
               (when (plusp tracing)
                 (put-text printer " (")
                 (put-text printer name)
                 (when scaled (put-size "@"))
                 (put-code printer (char-code #\))))))))))

(defun put-font (printer font)
  (if (describe-font printer font)
      (put-font-identifier printer font)
      (put-code printer (char-code #\*))))
