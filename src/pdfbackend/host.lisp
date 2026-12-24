(in-package :lisptex.pdfbackend)

;;; What the back end asks of the engine besides the host protocol of lisptex-shipout.

(define-condition pdfbackend-error (error)
  ((kind :initarg :kind :reader error-kind)
   (message :initarg :message :reader error-message))
  (:report (lambda (condition stream)
             (format stream "~a: ~a" (error-kind condition) (error-message condition)))))

(defun fail (kind control &rest arguments)
  "normal_error"
  (error 'pdfbackend-error :kind kind :message (apply #'format nil control arguments)))

(defgeneric pdf-parameter (host name)
  (:documentation "An integer or dimension \\pdfvariable, by its name as a keyword: :COMPRESS-LEVEL,
:DECIMAL-DIGITS, :MAJOR-VERSION, :H-ORIGIN, :LINK-MARGIN, :GEN-TOUNICODE ..., or :DRAFT-MODE. The
default is what INITEX starts with.")
  (:method (host name)
    (declare (ignore host))
    (if (eq name :major-version) 1 0)))

(defgeneric pdf-tokens (host name)
  (:documentation "The token list \\pdfvariable :PAGE-ATTRIBUTES, :PAGE-RESOURCES, :PAGES-ATTRIBUTES,
:FORM-ATTRIBUTES, :FORM-RESOURCES or :TRAILER-ID, or NIL.")
  (:method (host name) (declare (ignore host name)) nil))

(defgeneric pdf-table-string (host name)
  (:documentation "The string set from Lua for :INFO, :CATALOG, :NAMES, :TRAILER, :TRAILER-ID,
:PAGE-ATTRIBUTES, :PAGE-RESOURCES, :PAGES-ATTRIBUTES, :FORM-ATTRIBUTES or :FORM-RESOURCES, or NIL.")
  (:method (host name) (declare (ignore host name)) nil))

(defgeneric tokens-octets (host tokens)
  (:documentation "tokenlist_to_cstring: the octets of TOKENS, which come from a node or an
argument of this module.")
  (:method (host (tokens string))
    (declare (ignore host))
    (sb-ext:string-to-octets tokens :external-format :utf-8))
  (:method (host (tokens vector)) (declare (ignore host)) tokens)
  (:method (host (tokens null)) (declare (ignore host)) (vector)))

(defgeneric job-property (host name)
  (:documentation "Facts about the job: :START-TIME (seconds since 1970), :UTC-OFFSET (minutes),
:DIRECTORY, :JOB-NAME, :FORMAT-IDENT, :BANNER and :VERSION.")
  (:method (host name)
    (declare (ignore host))
    (ecase name
      ((:start-time :utc-offset) 0)
      (:directory "/")
      (:job-name "texput")
      (:format-ident " (INITEX)")
      (:banner "This is LuaTeX, Version 1.22.0 (TeX Live 2025)")
      (:version "1.22.0"))))

(defgeneric read-data-file (host kind name)
  (:documentation "The octets and the path of the file NAME, or NIL. KIND is :MAP, :ENCODING,
:TYPE1, :TRUETYPE, :OPENTYPE, :IMAGE or :DATA.")
  (:method (host kind name) (declare (ignore host kind name)) nil))

(defgeneric page-list-of (host page)
  (:documentation "The page_order_index callback: the diversion page number PAGE goes to.")
  (:method (host page) (declare (ignore host page)) 0))

(defgeneric draw-user-rule (host)
  (:documentation "The process_rule callback, a function of a rule node, a width and a height, or
NIL.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric packet-image (host reference)
  (:documentation "The image of lisptex-pdfimage that REFERENCE stands for, the operand of an image
command of a virtual character: for Lua fonts the registry reference of what img.new returned.")
  (:method (host (reference image:image)) (declare (ignore host)) reference)
  (:method (host reference)
    (declare (ignore host))
    (fail "vf" "no image for the reference ~a" reference)))

(defgeneric notify (host event)
  (:documentation "The finish_pdfpage (:PAGE-FINISHED, :FORM-FINISHED) and finish_pdffile
(:FILE-FINISHED) callbacks.")
  (:method (host event) (declare (ignore host event)) nil))

(defgeneric note-file (host kind path)
  (:documentation "Report on the terminal that a file is used; KIND is :FONT, :FONT-SUBSET, :MAP,
:ENCODING, :DATA or :IMAGE. For an image, which is noted right before it is written, the end of the
note comes with NOTE-FILE-END, as there can be warnings between them.")
  (:method (host kind path) (declare (ignore host kind path)) nil))

(defgeneric note-file-end (host kind)
  (:documentation "report_stop_file: called when the image that NOTE-FILE reported, of KIND :IMAGE,
is written. For the other kinds NOTE-FILE is the whole report.")
  (:method (host kind) (declare (ignore host kind)) nil))

(defgeneric write-log (host text)
  (:documentation "Write TEXT, some lines with their ends, to the log but not to the terminal.")
  (:method (host text) (declare (ignore host text)) nil))

(defgeneric next-descriptor-number (host font-name)
  (:documentation "The font_descriptor_objnum_provider callback, 0 or NIL to have one allocated.")
  (:method (host font-name) (declare (ignore host font-name)) nil))

(defstruct font-details
  "What the back end needs to know of a font. The functions take a character code and return
scaled points, the glyph index, or the ToUnicode string in hexadecimal digits or NIL."
  (name "" :type string)
  (size 655360 :type arith:scaled)
  (encoding-bytes 1 :type (integer 0 2))
  (format :unknown :type (member :unknown :type1 :type3 :truetype :opentype))
  (file-name nil :type (or null string))
  (full-name nil :type (or null string))
  (ps-name nil :type (or null string))
  (embedding :unknown :type (member :unknown :none :subset :full))
  (to-unicode-p nil :type boolean)
  (units-per-em 0 :type (unsigned-byte 31))
  (slant 0 :type fixnum)
  (extend 1000 :type fixnum)
  (squeeze 1000 :type fixnum)
  (line-width 0 :type fixnum)
  (render-mode 0 :type (integer 0 3))
  (writing-mode :horizontal :type (member :horizontal :vertical))
  (registry nil :type (or null string))
  (ordering nil :type (or null string))
  (supplement 0 :type fixnum)
  (sub-font 0 :type fixnum)
  (x-height 0 :type arith:scaled)
  (quad 0 :type arith:scaled)
  (char-width (constantly 0) :type function)
  (char-height (constantly 0) :type function)
  (char-depth (constantly 0) :type function)
  (char-index #'identity :type function)
  (char-to-unicode (constantly nil) :type function))

(defgeneric font-details-of (host font)
  (:documentation "The FONT-DETAILS of the font numbered FONT."))

(defun tfm-font-details (font)
  "The details of a font of lisptex-fonts, as \\font sets them."
  (flet ((metric (reader)
           (lambda (code)
             (let ((metric (fonts:find-char font code))) (if metric (funcall reader metric) 0)))))
    (make-font-details :name (fonts:font-name font) :size (fonts:font-size font)
                       :x-height (fonts:font-param font 5) :quad (fonts:font-param font 6)
                       :char-width (metric #'fonts:metric-width)
                       :char-height (metric #'fonts:metric-height)
                       :char-depth (metric #'fonts:metric-depth))))
