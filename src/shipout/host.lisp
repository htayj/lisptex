(in-package :lisptex.shipout)

(define-condition shipout-error (error)
  ((kind :initarg :kind :reader shipout-error-kind)
   (message :initarg :message :reader shipout-error-message))
  (:report (lambda (c s)
             (format s "~a: ~a" (shipout-error-kind c) (shipout-error-message c))))
  (:documentation "Fatal in LuaTeX. KIND is :CONFUSION, :OVERFLOW or the tag of a normal_error."))

(defun shipout-error (kind control &rest arguments)
  (error 'shipout-error :kind kind :message (apply #'format nil control arguments)))

(defclass shipout-host ()
  ()
  (:documentation "What shipping out needs from the engine."))

(defgeneric parameter (host name)
  (:documentation "The integer or dimension parameter NAME: :OUTPUT-MODE, :TRACING-OUTPUT,
:TRACING-STATS, :H-OFFSET, :V-OFFSET, :PAGE-WIDTH, :PAGE-HEIGHT, :PAGE-LEFT-OFFSET,
:PAGE-RIGHT-OFFSET, :PAGE-TOP-OFFSET, :PAGE-DIRECTION, :GLYPH-DIMENSIONS-MODE, :YEAR, :MONTH, :DAY,
:TIME or :DVI-BUFFER-SIZE (dvi_buf_size of texmf.cnf)."))

(defgeneric count-register (host number)
  (:documentation "\\count NUMBER, for 0 to 9."))

(defgeneric prepare-magnification (host)
  (:documentation "prepare_mag: freeze \\mag, reporting a bad or changed value, and return it."))

(defgeneric host-printer (host)
  (:documentation "A nodes printer writing to the terminal and the log, which also implements
PUT-FRESH-LINE, BEGIN-DIAGNOSTIC and END-DIAGNOSTIC of lisptex.pack."))

(defgeneric output-offsets (host)
  (:documentation "term_offset and file_offset."))

(defgeneric line-length (host)
  (:documentation "max_print_line")
  (:method (host) (declare (ignore host)) 79))

(defgeneric update-terminal (host)
  (:method (host) (declare (ignore host)) nil))

(defgeneric hook (host name)
  (:documentation "The callback NAME: a function of no arguments, NIL if it is not set, or
:DISABLED if it was set to false. NAME is :START-PAGE-NUMBER, :STOP-PAGE-NUMBER or :STOP-RUN.")
  (:method (host name) (declare (ignore host name)) nil))

(defgeneric report-shipout-error (host id message help)
  (:documentation "print_err of MESSAGE, the HELP lines and error(); shipping carries on when this
returns. ID is :HUGE-PAGE."))

(defgeneric report-warning (host tag message)
  (:documentation "normal_warning"))

(defgeneric print-error-line (host text)
  (:documentation "print_err without calling error(), for fatal ends.")
  (:method (host text)
    (let ((printer (host-printer host)))
      (pack:put-fresh-line printer)
      (put-text printer "! ")
      (put-text printer text))))

(defgeneric reset-dead-cycles (host)
  (:documentation "Set \\deadcycles to 0."))

(defgeneric memory-usage (host)
  (:documentation "var_used and dyn_used, shown when \\tracingstats exceeds 1.")
  (:method (host) (declare (ignore host)) (values 0 0)))

(defgeneric host-metrics (host)
  (:documentation "A font source of lisptex.pack."))

(defgeneric font-definition (host font)
  (:documentation "The name, checksum, size and design size of the font numbered FONT."))

(defgeneric font-used (host font)
  (:documentation "Called once per font, where LuaTeX sets font_used: in DVI mode after the
definition went into the output with the first character, in PDF mode when the font gets its object,
which is at its first character or earlier if its number is asked for. A virtual font whose
characters all have packets is never used. FONT-DEFINITION is also asked at other times.")
  (:method (host font) (declare (ignore host font)) nil))

(defgeneric char-packet (host font char)
  (:documentation "The virtual font packet of CHAR in the form lisptex.fonts parses, or NIL. The
fonts of its :FONT commands are font numbers of the host.")
  (:method (host font char) (declare (ignore host font char)) nil))

(defgeneric note-missing-glyph (host font char)
  (:documentation "The place of the glyph_not_found callback.")
  (:method (host font char) (declare (ignore host font char)) nil))

(defgeneric run-stream-whatsit (host node)
  (:documentation "Carry out the \\openout, \\write or \\closeout NODE. Not called in leaders."))

(defgeneric run-late-lua (host node)
  (:documentation "Run the \\latelua NODE."))

(defgeneric run-packet-lua (host function font char)
  (:documentation "luacall_vf: run the lua command of a Lua-defined virtual character.")
  (:method (host function font char)
    (declare (ignore host function font char))
    (shipout-error "vf" "no support for lua commands")))

(defgeneric special-octets (host node)
  (:documentation "The octets of a \\special as show_token_list prints them, after expanding the
tokens of a late special."))

(defgeneric open-output (host extension)
  (:documentation "Open the output file, asking for another name on failure, and return the name
to print. EXTENSION is \".dvi\" or \".pdf\"."))

(defgeneric write-output (host octets)
  (:documentation "Write the whole output file and close it."))

(defgeneric output-comment (host)
  (:documentation "The --output-comment string, or NIL for the default preamble comment.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric make-output-backend (host mode)
  (:documentation "A new back end for MODE, :DVI or :PDF."))

(defclass simple-host (shipout-host)
  ((parameters :initarg :parameters :initform '() :accessor simple-host-parameters)
   (printer :initarg :printer :initform (make-instance 'stream-printer
                                                       :stream (make-broadcast-stream))
            :reader host-printer)
   (magnification :initarg :magnification :initform 1000 :reader prepare-magnification)
   (counts :initform (make-array 10 :initial-element 0) :reader simple-host-counts)
   (metrics :initform (make-instance 'pack:font-table) :reader host-metrics)
   (fonts :initform (make-hash-table) :reader simple-host-fonts)
   (hooks :initarg :hooks :initform '() :accessor simple-host-hooks)
   (output :initform nil :accessor simple-host-output)
   (warnings :initform '() :accessor simple-host-warnings)
   (errors :initform '() :accessor simple-host-errors)
   (whatsits :initform '() :accessor simple-host-whatsits
             :documentation "The stream and \\latelua whatsits run, latest first."))
  (:documentation "A host holding everything in tables, for tests and for use without an engine."))

(defconstant +one-hundred-inch+ 473628672)
(defconstant +one-inch+ 4736287)

(defparameter *initex-parameters*
  (list :page-left-offset +one-inch+ :page-right-offset +one-inch+ :page-top-offset +one-inch+
        :mag 1000 :year 2001 :month 9 :day 9 :time 106 :dvi-buffer-size 16384))

(defmethod parameter ((host simple-host) name)
  (getf (simple-host-parameters host) name (getf *initex-parameters* name 0)))

(defmethod count-register ((host simple-host) number)
  (aref (simple-host-counts host) number))

(defun install-font (host number font)
  "Make the FONT of lisptex.fonts available as NUMBER."
  (setf (gethash number (simple-host-fonts host)) font)
  (pack:add-font (host-metrics host) number font)
  number)

(defun simple-host-font (host number)
  (or (gethash number (simple-host-fonts host))
      (error "There is no font ~a." number)))

(defmethod font-definition ((host simple-host) number)
  (let ((font (simple-host-font host number)))
    (values (fonts:font-name font) (fonts:font-checksum font) (fonts:font-size font)
            (fonts:font-design-size font))))

(defmethod char-packet ((host simple-host) number char)
  (let ((vf (fonts:font-vf (simple-host-font host number))))
    (and vf (values (gethash char (fonts:vf-packets vf))))))

(defmethod output-offsets ((host simple-host)) (values 0 0))
(defmethod hook ((host simple-host) name) (getf (simple-host-hooks host) name))
(defmethod reset-dead-cycles ((host simple-host)) nil)

(defmethod report-shipout-error ((host simple-host) id message help)
  (declare (ignore message help))
  (push id (simple-host-errors host)))

(defmethod report-warning ((host simple-host) tag message)
  (push (list tag message) (simple-host-warnings host)))

(defmethod run-stream-whatsit ((host simple-host) node) (push node (simple-host-whatsits host)))
(defmethod run-late-lua ((host simple-host) node) (push node (simple-host-whatsits host)))

(defmethod special-octets ((host simple-host) node)
  (sb-ext:string-to-octets (or (write-whatsit-tokens node) "") :external-format :utf-8))

(defmethod open-output ((host simple-host) extension)
  (concatenate 'string "texput" extension))

(defmethod write-output ((host simple-host) octets)
  (setf (simple-host-output host) octets))
