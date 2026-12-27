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

(defvar *current-file* nil
  "cur_file_name: the name of the image file that \\saveimageresource is reading or the path of the
font or encoding being read, which LuaTeX's normal_warning puts in brackets before the tag, or NIL.
Images of Lua's img library and the writing of images do not set it.")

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

(defgeneric process-image-content (host octets)
  (:documentation "The process_pdf_image_content callback: what to write for OCTETS, the contents of
an included page that is a single stream and has been decompressed.")
  (:method (host octets) (declare (ignore host)) octets))

(defgeneric notify (host event)
  (:documentation "The finish_pdfpage (:PAGE-FINISHED, :FORM-FINISHED) and finish_pdffile
(:FILE-FINISHED) callbacks.")
  (:method (host event) (declare (ignore host event)) nil))

(defgeneric note-file (host kind path)
  (:documentation "Report on the terminal that a file is used; KIND is :FONT, :FONT-SUBSET, :MAP,
:ENCODING, :DATA or :IMAGE. The end of the note comes with NOTE-FILE-END, as there can be warnings
between them.")
  (:method (host kind path) (declare (ignore host kind path)) nil))

(defgeneric note-file-end (host kind)
  (:documentation "report_stop_file: called when what NOTE-FILE reported last, of the same KIND, has
been read or written.")
  (:method (host kind) (declare (ignore host kind)) nil))

(defmacro with-noted-file ((host kind path) &body body)
  "Run BODY, which reads the file at PATH, between the two halves of the note. Warnings and errors
name the file."
  (let ((object (gensym)) (type (gensym)) (name (gensym)))
    `(let* ((,object ,host) (,type ,kind) (,name ,path) (*current-file* ,name))
       (note-file ,object ,type ,name)
       (multiple-value-prog1 (progn ,@body)
         (note-file-end ,object ,type)))))

(defgeneric read-pk-font (host name dpi new-dpi)
  (:documentation "The octets and the path of the PK file of the font NAME at DPI, and NIL if there
is none; then :SKIP as third value leaves the font out with a warning, which is what happens with the
find_pk_file and read_pk_file callbacks. NEW-DPI is what find_pk_file gets.")
  (:method (host name dpi new-dpi) (declare (ignore host name dpi new-dpi)) nil))

(defgeneric finds-pk-fonts-p (host)
  (:documentation "True with a find_pk_file callback, for which LuaTeX does not round the resolution
to a magstep.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric character-procedures (host)
  (:documentation "The provide_charproc_data callback as a function of an operation, a font number and
a character code: 1 announces a character, 2 returns the object number of its procedure and its width,
and 3, without a code, the font scale and the resources as octets or NIL. NIL without the callback.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric divert-printing (host)
  (:documentation "Called when LuaTeX's selector stays at new_string, after it has read back an
empty color: what the host prints from now on goes to where TAKE-DIVERTED-PRINTING finds it, until
an error restores the selector.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric call-with-diverted-printing (host function)
  (:documentation "Call FUNCTION with printing diverted as by DIVERT-PRINTING.")
  (:method (host function) (declare (ignore host)) (funcall function)))

(defgeneric take-diverted-printing (host)
  (:documentation "The octets printed since the last call while printing was diverted, or NIL.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric write-log (host text)
  (:documentation "Write TEXT, some lines with their ends, to the log but not to the terminal.")
  (:method (host text) (declare (ignore host text)) nil))

(defgeneric marked-characters (host font)
  (:documentation "The codes of the characters of FONT that carry the mark `used' in the font
itself. In LuaTeX that mark is the one the backend sets, so a font table that comes with it, as
through font.addcharacters, brings those characters into the PDF file.")
  (:method (host font) (declare (ignore host font)) '()))

(defgeneric next-descriptor-number (host font-name)
  (:documentation "The font_descriptor_objnum_provider callback, 0 or NIL to have one allocated.")
  (:method (host font-name) (declare (ignore host font-name)) nil))

(defgeneric glyph-stream-provider (host)
  (:documentation "The glyph_stream_provider callback as a function of a font number, a glyph
index, a mode (1, 2 or 3) and optionally an original glyph index for mode 3; returns octets for
modes 1 and 2, four integers (advw lsb advh tsb) for mode 3, or NIL without the callback.")
  (:method (host) (declare (ignore host)) nil))

(defgeneric file-header-octets (host name count)
  (:documentation "Up to COUNT leading octets of NAME opened directly on the filesystem, or NIL if
NAME cannot be opened directly.")
  (:method (host name count)
    (declare (ignore host))
    (when (and name (plusp (length name)))
      (handler-case
          (with-open-file (stream (sb-ext:parse-native-namestring name)
                                  :element-type '(unsigned-byte 8)
                                  :if-does-not-exist nil)
            (when stream
              (let ((buf (make-array count :element-type '(unsigned-byte 8))))
                (subseq buf 0 (read-sequence buf stream)))))
        ((or file-error stream-error) () nil)))))

(defstruct font-details
  "What the back end needs to know of a font. The functions take a character code and return
scaled points, the glyph index, or the ToUnicode string in hexadecimal digits or NIL."
  (name "" :type string)
  (size 655360 :type arith:scaled)
  (design-size 655360 :type arith:scaled)
  (last-code 255 :type fixnum)
  (encoding-bytes 1 :type (integer 0 2))
  (stream-provider 0 :type (signed-byte 8))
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
  (identity :horizontal :type (member :horizontal :vertical))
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
                       :design-size (fonts:font-design-size font)
                       :x-height (fonts:font-param font 5) :quad (fonts:font-param font 6)
                       :char-width (metric #'fonts:metric-width)
                       :char-height (metric #'fonts:metric-height)
                       :char-depth (metric #'fonts:metric-depth))))
