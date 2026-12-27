(in-package #:lisptex.pdffont-sfnt)

(defconstant +cff-stdstr-max+ 391)
(defconstant +cff-last-dict-op1+ 26)
(defconstant +cff-last-dict-op2+ 39)
(defconstant +cff-last-dict-op+ 65)
(defconstant +cff-cidcount-default+ 8720)
(defconstant +cs-arg-stack-max+ 48)
(defconstant +cs-trans-array-max+ 32)
(defconstant +cs-subr-nest-max+ 10)

(defparameter +cff-stdstr+
  #(".notdef" "space" "exclam" "quotedbl" "numbersign"
    "dollar" "percent" "ampersand" "quoteright" "parenleft"
    "parenright" "asterisk" "plus" "comma" "hyphen"
    "period" "slash" "zero" "one" "two"
    "three" "four" "five" "six" "seven"
    "eight" "nine" "colon" "semicolon" "less"
    "equal" "greater" "question" "at" "A"
    "B" "C" "D" "E" "F"
    "G" "H" "I" "J" "K"
    "L" "M" "N" "O" "P"
    "Q" "R" "S" "T" "U"
    "V" "W" "X" "Y" "Z"
    "bracketleft" "backslash" "bracketright" "asciicircum" "underscore"
    "quoteleft" "a" "b" "c" "d"
    "e" "f" "g" "h" "i"
    "j" "k" "l" "m" "n"
    "o" "p" "q" "r" "s"
    "t" "u" "v" "w" "x"
    "y" "z" "braceleft" "bar" "braceright"
    "asciitilde" "exclamdown" "cent" "sterling" "fraction"
    "yen" "florin" "section" "currency" "quotesingle"
    "quotedblleft" "guillemotleft" "guilsinglleft" "guilsinglright" "fi"
    "fl" "endash" "dagger" "daggerdbl" "periodcentered"
    "paragraph" "bullet" "quotesinglbase" "quotedblbase" "quotedblright"
    "guillemotright" "ellipsis" "perthousand" "questiondown" "grave"
    "acute" "circumflex" "tilde" "macron" "breve"
    "dotaccent" "dieresis" "ring" "cedilla" "hungarumlaut"
    "ogonek" "caron" "emdash" "AE" "ordfeminine"
    "Lslash" "Oslash" "OE" "ordmasculine" "ae"
    "dotlessi" "lslash" "oslash" "oe" "germandbls"
    "onesuperior" "logicalnot" "mu" "trademark" "Eth"
    "onehalf" "plusminus" "Thorn" "onequarter" "divide"
    "brokenbar" "degree" "thorn" "threequarters" "twosuperior"
    "registered" "minus" "eth" "multiply" "threesuperior"
    "copyright" "Aacute" "Acircumflex" "Adieresis" "Agrave"
    "Aring" "Atilde" "Ccedilla" "Eacute" "Ecircumflex"
    "Edieresis" "Egrave" "Iacute" "Icircumflex" "Idieresis"
    "Igrave" "Ntilde" "Oacute" "Ocircumflex" "Odieresis"
    "Ograve" "Otilde" "Scaron" "Uacute" "Ucircumflex"
    "Udieresis" "Ugrave" "Yacute" "Ydieresis" "Zcaron"
    "aacute" "acircumflex" "adieresis" "agrave" "aring"
    "atilde" "ccedilla" "eacute" "ecircumflex" "edieresis"
    "egrave" "iacute" "icircumflex" "idieresis" "igrave"
    "ntilde" "oacute" "ocircumflex" "odieresis" "ograve"
    "otilde" "scaron" "uacute" "ucircumflex" "udieresis"
    "ugrave" "yacute" "ydieresis" "zcaron" "exclamsmall"
    "Hungarumlautsmall" "dollaroldstyle" "dollarsuperior" "ampersandsmall" "Acutesmall"
    "parenleftsuperior" "parenrightsuperior" "twodotenleader" "onedotenleader" "zerooldstyle"
    "oneoldstyle" "twooldstyle" "threeoldstyle" "fouroldstyle" "fiveoldstyle"
    "sixoldstyle" "sevenoldstyle" "eightoldstyle" "nineoldstyle" "commasuperior"
    "threequartersemdash" "periodsuperior" "questionsmall" "asuperior" "bsuperior"
    "centsuperior" "dsuperior" "esuperior" "isuperior" "lsuperior"
    "msuperior" "nsuperior" "osuperior" "rsuperior" "ssuperior"
    "tsuperior" "ff" "ffi" "ffl" "parenleftinferior"
    "parenrightinferior" "Circumflexsmall" "hyphensuperior" "Gravesmall" "Asmall"
    "Bsmall" "Csmall" "Dsmall" "Esmall" "Fsmall"
    "Gsmall" "Hsmall" "Ismall" "Jsmall" "Ksmall"
    "Lsmall" "Msmall" "Nsmall" "Osmall" "Psmall"
    "Qsmall" "Rsmall" "Ssmall" "Tsmall" "Usmall"
    "Vsmall" "Wsmall" "Xsmall" "Ysmall" "Zsmall"
    "colonmonetary" "onefitted" "rupiah" "Tildesmall" "exclamdownsmall"
    "centoldstyle" "Lslashsmall" "Scaronsmall" "Zcaronsmall" "Dieresissmall"
    "Brevesmall" "Caronsmall" "Dotaccentsmall" "Macronsmall" "figuredash"
    "hypheninferior" "Ogoneksmall" "Ringsmall" "Cedillasmall" "questiondownsmall"
    "oneeighth" "threeeighths" "fiveeighths" "seveneighths" "onethird"
    "twothirds" "zerosuperior" "foursuperior" "fivesuperior" "sixsuperior"
    "sevensuperior" "eightsuperior" "ninesuperior" "zeroinferior" "oneinferior"
    "twoinferior" "threeinferior" "fourinferior" "fiveinferior" "sixinferior"
    "seveninferior" "eightinferior" "nineinferior" "centinferior" "dollarinferior"
    "periodinferior" "commainferior" "Agravesmall" "Aacutesmall" "Acircumflexsmall"
    "Atildesmall" "Adieresissmall" "Aringsmall" "AEsmall" "Ccedillasmall"
    "Egravesmall" "Eacutesmall" "Ecircumflexsmall" "Edieresissmall" "Igravesmall"
    "Iacutesmall" "Icircumflexsmall" "Idieresissmall" "Ethsmall" "Ntildesmall"
    "Ogravesmall" "Oacutesmall" "Ocircumflexsmall" "Otildesmall" "Odieresissmall"
    "OEsmall" "Oslashsmall" "Ugravesmall" "Uacutesmall" "Ucircumflexsmall"
    "Udieresissmall" "Yacutesmall" "Thornsmall" "Ydieresissmall"
    "001.000" "001.001" "001.002" "001.003"
    "Black" "Bold" "Book" "Light" "Medium" "Regular" "Roman" "Semibold"))

(defparameter +cff-dict-operators+
  #(("version" . :sid)
    ("Notice" . :sid)
    ("FullName" . :sid)
    ("FamilyName" . :sid)
    ("Weight" . :sid)
    ("FontBBox" . :array)
    ("BlueValues" . :delta)
    ("OtherBlues" . :delta)
    ("FamilyBlues" . :delta)
    ("FamilyOtherBlues" . :delta)
    ("StdHW" . :number)
    ("StdVW" . :number)
    (nil . nil)
    ("UniqueID" . :number)
    ("XUID" . :array)
    ("charset" . :offset)
    ("Encoding" . :offset)
    ("CharStrings" . :offset)
    ("Private" . :szoff)
    ("Subrs" . :offset)
    ("defaultWidthX" . :number)
    ("nominalWidthX" . :number)
    (nil . nil)
    (nil . nil)
    ("vstore" . :offset)
    ("maxstack" . :number)
    ("Copyright" . :sid)
    ("IsFixedPitch" . :boolean)
    ("ItalicAngle" . :number)
    ("UnderlinePosition" . :number)
    ("UnderlineThickness" . :number)
    ("PaintType" . :number)
    ("CharstringType" . :number)
    ("FontMatrix" . :array)
    ("StrokeWidth" . :number)
    ("BlueScale" . :number)
    ("BlueShift" . :number)
    ("BlueFuzz" . :number)
    ("StemSnapH" . :delta)
    ("StemSnapV" . :delta)
    ("ForceBold" . :boolean)
    (nil . nil)
    (nil . nil)
    ("LanguageGroup" . :number)
    ("ExpansionFactor" . :number)
    ("InitialRandomSeed" . :number)
    ("SyntheticBase" . :number)
    ("PostScript" . :sid)
    ("BaseFontName" . :sid)
    ("BaseFontBlend" . :delta)
    (nil . nil)
    (nil . nil)
    (nil . nil)
    (nil . nil)
    (nil . nil)
    (nil . nil)
    ("ROS" . :ros)
    ("CIDFontVersion" . :number)
    ("CIDFontRevision" . :number)
    ("CIDFontType" . :number)
    ("CIDCount" . :number)
    ("UIDBase" . :number)
    ("FDArray" . :offset)
    ("FDSelect" . :offset)
    ("FontName" . :sid)))

(defstruct cff-index
  (count 0 :type fixnum)
  (offsize 0 :type octet)
  (offsets nil :type (or null (simple-array u32 (*))))
  (data nil :type (or null octet-vector)))

(defstruct cff-dict-entry
  (id 0 :type fixnum)
  (key "" :type string)
  (values (make-array 0 :element-type 'double-float) :type (simple-array double-float (*))))

(defstruct cff-dict
  (entries (make-array 0 :adjustable t :fill-pointer 0) :type vector))

(defstruct cff-charsets
  (format 0 :type octet)
  (entries #() :type simple-vector))

(defstruct cff-fdselect
  (format 0 :type octet)
  (entries #() :type simple-vector))

(defstruct cff-font
  (fontname "" :type string)
  (major 1 :type octet)
  (minor 0 :type octet)
  (hdr-size 4 :type octet)
  (offsize 4 :type u16)
  (name nil :type (or null cff-index))
  (topdict nil :type (or null cff-dict))
  (string nil :type (or null cff-index))
  (gsubr nil :type (or null cff-index))
  (charsets nil :type (or null cff-charsets))
  (fdselect nil :type (or null cff-fdselect))
  (cstrings nil :type (or null cff-index))
  (fdarray nil :type (or null simple-vector))
  (private nil :type (or null simple-vector))
  (subrs nil :type (or null simple-vector))
  (gsubr-offset 0 :type fixnum)
  (num-glyphs 0 :type fixnum)
  (num-fds 0 :type fixnum)
  (out-strings (make-array 0 :adjustable t :fill-pointer 0) :type vector)
  (stream (make-octet-vector 0) :type octet-vector)
  (index 0 :type fixnum)
  (cidfont-p nil :type boolean)
  (charset-predefined nil :type (or null keyword)))

(defun cff-is-cidfont-p (cff)
  (declare (type cff-font cff))
  (cff-font-cidfont-p cff))

(defun cff-new-index (count)
  (declare (type fixnum count))
  (if (> count 0)
      (let ((offs (make-array (1+ count) :element-type 'u32 :initial-element 0)))
        (setf (aref offs 0) 1)
        (make-cff-index :count count :offsize 0 :offsets offs :data nil))
      (make-cff-index :count 0 :offsize 0 :offsets nil :data nil)))

(defun cff-read-unsigned (buf pos n)
  (declare (type octet-vector buf) (type fixnum pos n))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i n v)
      (setf v (logior (ash v 8) (aref buf (+ pos i)))))))

(defun cff-read-index-header (buf pos &key (cff2-p nil))
  "Read CFF INDEX header at POS. Returns (values cff-index next-pos)."
  (declare (type octet-vector buf) (type fixnum pos))
  (let ((count (if cff2-p
                   (prog1 (be-u32 buf pos) (incf pos 4))
                   (prog1 (be-u16 buf pos) (incf pos 2)))))
    (if (zerop count)
        (values (make-cff-index :count 0 :offsize 0 :offsets nil :data nil) pos)
        (let ((offsize (aref buf pos)))
          (incf pos)
          (when (or (< offsize 1) (> offsize 4))
            (error 'cff-error :message (format nil "Invalid CFF INDEX offsize ~D" offsize)))
          (let ((offsets (make-array (1+ count) :element-type 'u32 :initial-element 0)))
            (dotimes (i (1+ count))
              (setf (aref offsets i) (cff-read-unsigned buf pos offsize))
              (incf pos offsize))
            (unless (= (aref offsets 0) 1)
              (error 'cff-error :message "Invalid CFF INDEX first offset"))
            (values (make-cff-index :count count :offsize offsize :offsets offsets :data nil)
                    pos))))))

(defun cff-read-index (buf pos &key (cff2-p nil))
  "Read complete CFF INDEX at POS. Returns (values cff-index next-pos)."
  (declare (type octet-vector buf) (type fixnum pos))
  (multiple-value-bind (idx data-pos) (cff-read-index-header buf pos :cff2-p cff2-p)
    (let ((count (cff-index-count idx)))
      (if (zerop count)
          (values idx data-pos)
          (let* ((offs (cff-index-offsets idx))
                 (dlen (- (aref offs count) (aref offs 0)))
                 (data (make-octet-vector dlen)))
            (replace data buf :start2 data-pos :end2 (+ data-pos dlen))
            (setf (cff-index-data idx) data)
            (values idx (+ data-pos dlen)))))))

(defun cff-index-entry-bytes (idx i)
  (declare (type cff-index idx) (type fixnum i))
  (let* ((offs (cff-index-offsets idx))
         (start (1- (aref offs i)))
         (end (1- (aref offs (1+ i))))
         (out (make-octet-vector (- end start))))
    (replace out (cff-index-data idx) :start2 start :end2 end)
    out))

(defun cff-index-size (idx)
  (declare (type cff-index idx))
  (let ((count (cff-index-count idx)))
    (if (> count 0)
        (let* ((datalen (1- (aref (cff-index-offsets idx) count)))
               (offsize (cond
                          ((< datalen #xFF) 1)
                          ((< datalen #xFFFF) 2)
                          ((< datalen #xFFFFFF) 3)
                          (t 4))))
          (setf (cff-index-offsize idx) offsize)
          (+ 3 (* offsize (1+ count)) datalen))
        2)))

(defun cff-pack-index (idx)
  (declare (type cff-index idx))
  (let ((count (cff-index-count idx)))
    (if (< count 1)
        (make-octet-vector 2 0)
        (let* ((len (cff-index-size idx))
               (offsize (cff-index-offsize idx))
               (offs (cff-index-offsets idx))
               (datalen (1- (aref offs count)))
               (dest (make-octet-vector len))
               (p 0))
          (setf (aref dest 0) (ldb (byte 8 8) count)
                (aref dest 1) (ldb (byte 8 0) count)
                (aref dest 2) offsize
                p 3)
          (dotimes (i (1+ count))
            (let ((off (aref offs i)))
              (ecase offsize
                (1 (setf (aref dest p) (ldb (byte 8 0) off))
                   (incf p 1))
                (2 (setf (aref dest p) (ldb (byte 8 8) off)
                         (aref dest (+ p 1)) (ldb (byte 8 0) off))
                   (incf p 2))
                (3 (setf (aref dest p) (ldb (byte 8 16) off)
                         (aref dest (+ p 1)) (ldb (byte 8 8) off)
                         (aref dest (+ p 2)) (ldb (byte 8 0) off))
                   (incf p 3))
                (4 (put-be-u32 dest p off)
                   (incf p 4)))))
          (when (and (> datalen 0) (cff-index-data idx))
            (replace dest (cff-index-data idx) :start1 p :end2 datalen))
          dest))))

(defun cff-new-dict ()
  (make-cff-dict))

(defun cff-find-dict-entry (dict key)
  (declare (type cff-dict dict) (type string key))
  (let ((entries (cff-dict-entries dict)))
    (loop for i fixnum from 0 below (length entries)
          for e = (aref entries i)
          when (string= (cff-dict-entry-key e) key)
            return e)))

(defun cff-dict-known (dict key)
  (declare (type cff-dict dict) (type string key))
  (let ((e (cff-find-dict-entry dict key)))
    (and e (> (length (cff-dict-entry-values e)) 0))))

(defun cff-dict-get (dict key &optional (idx 0))
  (declare (type cff-dict dict) (type string key) (type fixnum idx))
  (let ((e (cff-find-dict-entry dict key)))
    (unless e
      (error 'cff-error :message (format nil "CFF DICT entry '~A' not found" key)))
    (let ((vals (cff-dict-entry-values e)))
      (when (>= idx (length vals))
        (error 'cff-error :message (format nil "CFF DICT index ~D out of range for '~A'" idx key)))
      (aref vals idx))))

(defun cff-dict-add (dict key count)
  (declare (type cff-dict dict) (type string key) (type fixnum count))
  (let ((id (loop for i fixnum from 0 below +cff-last-dict-op+
                  for op = (car (aref +cff-dict-operators+ i))
                  when (and op (string= op key))
                    return i)))
    (unless id
      (error 'cff-error :message (format nil "Unknown CFF DICT operator '~A'" key)))
    (let ((existing (cff-find-dict-entry dict key)))
      (when existing
        (if (= (length (cff-dict-entry-values existing)) count)
            (return-from cff-dict-add dict)
            (progn
              (setf (cff-dict-entry-values existing)
                    (make-array count :element-type 'double-float :initial-element 0.0d0))
              (return-from cff-dict-add dict)))))
    (vector-push-extend
     (make-cff-dict-entry
      :id id
      :key (car (aref +cff-dict-operators+ id))
      :values (make-array count :element-type 'double-float :initial-element 0.0d0))
     (cff-dict-entries dict))
    dict))

(defun cff-dict-set (dict key idx value)
  (declare (type cff-dict dict) (type string key) (type fixnum idx))
  (let ((e (cff-find-dict-entry dict key)))
    (unless e
      (error 'cff-error :message (format nil "CFF DICT entry '~A' not found" key)))
    (let ((vals (cff-dict-entry-values e)))
      (when (>= idx (length vals))
        (error 'cff-error :message (format nil "CFF DICT index ~D out of range for '~A'" idx key)))
      (setf (aref vals idx) (float value 1.0d0)))
    dict))

(defun cff-dict-remove (dict key)
  (declare (type cff-dict dict) (type string key))
  (let ((entries (cff-dict-entries dict)))
    (loop for i fixnum from 0 below (length entries)
          for e = (aref entries i)
          when (string= (cff-dict-entry-key e) key)
            do (setf (cff-dict-entry-values e) (make-array 0 :element-type 'double-float))))
  dict)

(defun cff-read-dict-real (data pos end)
  (declare (type octet-vector data) (type fixnum pos end))
  (unless (and (< pos end) (= (aref data pos) 30))
    (error 'cff-error :message "Invalid CFF real prefix"))
  (incf pos)
  (let ((chars (make-array 32 :element-type 'character :adjustable t :fill-pointer 0))
        (nibble-pos 0)
        (done nil))
    (loop while (and (not done) (< pos end))
          do (let ((nibble (if (oddp nibble-pos)
                               (prog1 (logand (aref data pos) #x0F) (incf pos))
                               (ash (aref data pos) -4))))
               (cond
                 ((<= 0 nibble 9)
                  (vector-push-extend (code-char (+ (char-code #\0) nibble)) chars))
                 ((= nibble #xA) (vector-push-extend #\. chars))
                 ((= nibble #xB) (vector-push-extend #\d chars))
                 ((= nibble #xC)
                  (vector-push-extend #\d chars)
                  (vector-push-extend #\- chars))
                 ((= nibble #xE) (vector-push-extend #\- chars))
                 ((= nibble #xD))
                 ((= nibble #xF)
                  (when (evenp nibble-pos)
                    (incf pos))
                  (setf done t)))
               (incf nibble-pos)))
    (unless done
      (error 'cff-error :message "Unterminated CFF real number"))
    (let* ((str (coerce chars 'string))
           (dpos (position #\d str))
           (s (if dpos str (concatenate 'string str "d0"))))
      (values (float (let ((*read-default-float-format* 'double-float))
                       (read-from-string s))
                     1.0d0)
              pos))))

(defun cff-read-dict-integer (data pos end)
  (declare (type octet-vector data) (type fixnum pos end))
  (let ((b0 (aref data pos)))
    (incf pos)
    (cond
      ((and (= b0 28) (<= (+ pos 2) end))
       (let ((v (be-s16 data pos)))
         (values (float v 1.0d0) (+ pos 2))))
      ((and (= b0 29) (<= (+ pos 4) end))
       (let ((v (be-s32 data pos)))
         (values (float v 1.0d0) (+ pos 4))))
      ((<= 32 b0 246)
       (values (float (- b0 139) 1.0d0) pos))
      ((and (<= 247 b0 250) (< pos end))
       (let ((b1 (aref data pos)))
         (values (float (+ (* (- b0 247) 256) b1 108) 1.0d0) (1+ pos))))
      ((and (<= 251 b0 254) (< pos end))
       (let ((b1 (aref data pos)))
         (values (float (- (- (* (- b0 251) 256)) b1 108) 1.0d0) (1+ pos))))
      (t (error 'cff-error :message (format nil "Invalid CFF DICT integer byte ~D" b0))))))

(defun cff-dict-unpack (data &optional (start 0) (end (length data)))
  (declare (type octet-vector data) (type fixnum start end))
  (let ((dict (cff-new-dict))
        (stack (make-array 64 :element-type 'double-float :initial-element 0.0d0))
        (top 0)
        (pos start))
    (declare (type fixnum top pos))
    (loop while (< pos end)
          for b0 = (aref data pos)
          do (cond
               ((< b0 +cff-last-dict-op1+)
                (let ((id b0))
                  (when (= id 12)
                    (incf pos)
                    (when (>= pos end)
                      (error 'cff-error :message "Truncated 2-byte CFF DICT operator"))
                    (setf id (+ (aref data pos) +cff-last-dict-op1+))
                    (when (>= id +cff-last-dict-op+)
                      (error 'cff-error :message (format nil "Unknown CFF DICT operator 12 ~D" (- id +cff-last-dict-op1+)))))
                  (incf pos)
                  (let* ((spec (aref +cff-dict-operators+ id))
                         (opname (car spec))
                         (argtype (cdr spec)))
                    (unless (and opname argtype)
                      (error 'cff-error :message (format nil "Invalid CFF DICT operator id ~D" id)))
                    (if (member argtype '(:number :boolean :sid :offset))
                        (progn
                          (when (< top 1)
                            (error 'cff-error :message "CFF DICT stack underflow"))
                          (decf top)
                          (let ((vals (make-array 1 :element-type 'double-float
                                                    :initial-element (aref stack top))))
                            (vector-push-extend
                             (make-cff-dict-entry :id id :key opname :values vals)
                             (cff-dict-entries dict))))
                        (when (> top 0)
                          (let ((vals (make-array top :element-type 'double-float)))
                            (dotimes (i top)
                              (setf (aref vals i) (aref stack i)))
                            ;; Matches LuaTeX writecff.c:774-777 exact FontMatrix override.
                            (when (and (> top 3) (string= opname "FontMatrix"))
                              (setf (aref vals 0) 0.001d0
                                    (aref vals 3) 0.001d0))
                            (setf top 0)
                            (vector-push-extend
                             (make-cff-dict-entry :id id :key opname :values vals)
                             (cff-dict-entries dict))))))))
               ((= b0 30)
                (when (>= top 64)
                  (error 'cff-error :message "CFF DICT stack overflow"))
                (multiple-value-bind (val next) (cff-read-dict-real data pos end)
                  (setf (aref stack top) val
                        top (1+ top)
                        pos next)))
               ((or (= b0 255) (<= +cff-last-dict-op1+ b0 27))
                (incf pos))
               (t
                (when (>= top 64)
                  (error 'cff-error :message "CFF DICT stack overflow"))
                (multiple-value-bind (val next) (cff-read-dict-integer data pos end)
                  (setf (aref stack top) val
                        top (1+ top)
                        pos next)))))
    dict))

(defun cff-pack-integer (buf value)
  (declare (type octet-buf buf) (type integer value))
  (cond
    ((<= -107 value 107)
     (buf-push-byte buf (+ value 139)))
    ((<= 108 value 1131)
     (let ((v (+ #xF700 (- value 108))))
       (buf-push-byte buf (ldb (byte 8 8) v))
       (buf-push-byte buf (ldb (byte 8 0) v))))
    ((<= -1131 value -108)
     (let ((v (+ #xFB00 (- (- value) 108))))
       (buf-push-byte buf (ldb (byte 8 8) v))
       (buf-push-byte buf (ldb (byte 8 0) v))))
    ((<= -32768 value 32767)
     (buf-push-byte buf 28)
     (buf-push-byte buf (ldb (byte 8 8) value))
     (buf-push-byte buf (ldb (byte 8 0) value)))
    (t
     (buf-push-byte buf 29)
     (buf-push-u32 buf value))))

(defun format-cff-mantissa-14g (value)
  "Format VALUE in [1.0, 10.0) identically to C sprintf(\"%1.14g\", value)."
  (declare (type double-float value))
  (let* ((s (format nil "~,13F" value))
         (dot (position #\. s)))
    (if dot
        (let ((end (length s)))
          (loop while (and (> end (1+ dot)) (char= (char s (1- end)) #\0))
                do (decf end))
          (when (and (> end 0) (char= (char s (1- end)) #\.))
            (decf end))
          (subseq s 0 end))
        s)))

(defun cff-pack-real (buf value)
  (declare (type octet-buf buf) (type double-float value))
  (buf-push-byte buf 30)
  (when (= value 0.0d0)
    (buf-push-byte buf #x0F)
    (return-from cff-pack-real))
  (let ((nibbles (make-array 32 :element-type 'octet :adjustable t :fill-pointer 0))
        (e 0))
    (when (< value 0.0d0)
      (vector-push-extend #xE nibbles)
      (setf value (- value)))
    (cond
      ((>= value 10.0d0)
       (loop while (>= value 10.0d0)
             do (setf value (/ value 10.0d0))
                (incf e)))
      ((< value 1.0d0)
       (loop while (< value 1.0d0)
             do (setf value (* value 10.0d0))
                (decf e))))
    (let ((mstr (format-cff-mantissa-14g value)))
      (loop for i fixnum from 0 below (min (length mstr) 17)
            for ch = (char mstr i)
            do (cond
                 ((char= ch #\.) (vector-push-extend #xA nibbles))
                 ((char<= #\0 ch #\9)
                  (vector-push-extend (- (char-code ch) (char-code #\0)) nibbles))
                 (t (error 'cff-error :message "Invalid character in CFF real")))))
    (cond
      ((> e 0) (vector-push-extend #xB nibbles))
      ((< e 0)
       (vector-push-extend #xC nibbles)
       (setf e (- e))))
    (unless (zerop e)
      (let ((estr (format nil "~D" e)))
        (loop for i fixnum from 0 below (length estr)
              for ch = (char estr i)
              do (vector-push-extend (- (char-code ch) (char-code #\0)) nibbles))))
    (vector-push-extend #xF nibbles)
    (when (oddp (length nibbles))
      (vector-push-extend #xF nibbles))
    (loop for i fixnum from 0 below (length nibbles) by 2
          do (buf-push-byte buf (logior (ash (aref nibbles i) 4)
                                        (aref nibbles (1+ i)))))))

(defun cff-dict-put-number (buf value offset-p)
  (declare (type octet-buf buf) (type double-float value))
  (if offset-p
      (progn
        (buf-push-byte buf 29)
        (buf-push-u32 buf (truncate value)))
      (let ((nearint (floor (+ value 0.5d0))))
        (if (or (> value #x7FFFFFFF)
                (< value (- #x80000000))
                (> (abs (- value (float nearint 1.0d0))) 1.0d-5))
            (cff-pack-real buf value)
            (cff-pack-integer buf nearint)))))

(defun cff-put-dict-entry (buf entry)
  (declare (type octet-buf buf) (type cff-dict-entry entry))
  (let* ((vals (cff-dict-entry-values entry))
         (count (length vals)))
    (when (> count 0)
      (let* ((id (cff-dict-entry-id entry))
             (argtype (cdr (aref +cff-dict-operators+ id)))
             (offset-p (or (eq argtype :offset) (eq argtype :szoff))))
        (dotimes (i count)
          (cff-dict-put-number buf (aref vals i) offset-p))
        (if (< id +cff-last-dict-op1+)
            (buf-push-byte buf id)
            (progn
              (buf-push-byte buf 12)
              (buf-push-byte buf (- id +cff-last-dict-op1+))))))))

(defun cff-dict-pack (dict)
  (declare (type cff-dict dict))
  (let ((buf (make-octet-buf 128))
        (entries (cff-dict-entries dict)))
    (loop for i fixnum from 0 below (length entries)
          for e = (aref entries i)
          when (string= (cff-dict-entry-key e) "ROS")
            do (cff-put-dict-entry buf e)
               (return))
    (loop for i fixnum from 0 below (length entries)
          for e = (aref entries i)
          unless (string= (cff-dict-entry-key e) "ROS")
            do (cff-put-dict-entry buf e))
    (buf-to-octets buf)))

(defun cff-get-string (cff sid)
  (declare (type cff-font cff) (type integer sid))
  (cond
    ((< sid +cff-stdstr-max+)
     (aref +cff-stdstr+ sid))
    ((cff-font-string cff)
     (let ((strings (cff-font-string cff))
           (idx (- sid +cff-stdstr-max+)))
       (when (and (>= idx 0) (< idx (cff-index-count strings)))
         (octets-to-ascii-string (cff-index-entry-bytes strings idx)))))
    (t nil)))

(defun cff-get-sid (cff str)
  (declare (type (or null cff-font) cff) (type string str))
  (when (and cff (cff-font-string cff))
    (let ((idx (cff-font-string cff)))
      (dotimes (i (cff-index-count idx))
        (let ((s (octets-to-ascii-string (cff-index-entry-bytes idx i))))
          (when (string= s str)
            (return-from cff-get-sid (+ i +cff-stdstr-max+)))))))
  (dotimes (i +cff-stdstr-max+ -1)
    (when (string= (aref +cff-stdstr+ i) str)
      (return i))))

(defun cff-add-string (cff str)
  (declare (type cff-font cff) (type string str))
  (let ((out (cff-font-out-strings cff)))
    (loop for i fixnum from 0 below (length out)
          when (string= (aref out i) str)
            do (return-from cff-add-string (+ i +cff-stdstr-max+)))
    (dotimes (i +cff-stdstr-max+)
      (when (string= (aref +cff-stdstr+ i) str)
        (return-from cff-add-string i)))
    (let ((idx (length out)))
      (vector-push-extend str out)
      (+ idx +cff-stdstr-max+))))

(defun cff-update-string (cff)
  (declare (type cff-font cff))
  (let* ((out (cff-font-out-strings cff))
         (count (length out))
         (idx (cff-new-index count)))
    (when (> count 0)
      (let* ((total (loop for i fixnum from 0 below count sum (length (aref out i))))
             (data (make-octet-vector total))
             (offs (cff-index-offsets idx))
             (pos 0))
        (dotimes (i count)
          (let ((s (aref out i)))
            (setf (aref offs i) (1+ pos))
            (dotimes (j (length s))
              (setf (aref data (+ pos j)) (logand (char-code (char s j)) #xFF)))
            (incf pos (length s))))
        (setf (aref offs count) (1+ pos)
              (cff-index-data idx) data)))
    (setf (cff-font-string cff) idx
          (cff-font-out-strings cff) (make-array 0 :adjustable t :fill-pointer 0))
    idx))

(defun cff-dict-update (dict cff)
  (declare (type cff-dict dict) (type cff-font cff))
  (let ((entries (cff-dict-entries dict)))
    (loop for i fixnum from 0 below (length entries)
          for e = (aref entries i)
          for vals = (cff-dict-entry-values e)
          when (> (length vals) 0)
            do (let ((argtype (cdr (aref +cff-dict-operators+ (cff-dict-entry-id e)))))
                 (cond
                   ((eq argtype :sid)
                    (let ((s (cff-get-string cff (truncate (aref vals 0)))))
                      (when s
                        (setf (aref vals 0) (float (cff-add-string cff s) 1.0d0)))))
                   ((eq argtype :ros)
                    (let ((s0 (cff-get-string cff (truncate (aref vals 0)))))
                      (when s0
                        (setf (aref vals 0) (float (cff-add-string cff s0) 1.0d0))))
                    (let ((s1 (cff-get-string cff (truncate (aref vals 1)))))
                      (when s1
                        (setf (aref vals 1) (float (cff-add-string cff s1) 1.0d0))))))))))

(defun cff-read-charsets (buf pos num-glyphs)
  "Read CFF charset table starting at POS for NUM-GLYPHS (including .notdef)."
  (declare (type octet-vector buf) (type fixnum pos num-glyphs))
  (let ((fmt (aref buf pos))
        (count (1- num-glyphs)))
    (incf pos)
    (ecase fmt
      (0
       (let ((entries (make-array count)))
         (dotimes (i count)
           (setf (aref entries i) (be-u16 buf pos))
           (incf pos 2))
         (values (make-cff-charsets :format 0 :entries entries) pos)))
      (1
       (let ((ranges (make-array 0 :adjustable t :fill-pointer 0)))
         (loop while (> count 0)
               for first = (be-u16 buf pos)
               for n-left = (aref buf (+ pos 2))
               do (incf pos 3)
                  (vector-push-extend (cons first n-left) ranges)
                  (decf count (1+ n-left)))
         (values (make-cff-charsets :format 1 :entries (coerce ranges 'simple-vector)) pos)))
      (2
       (let ((ranges (make-array 0 :adjustable t :fill-pointer 0)))
         (loop while (> count 0)
               for first = (be-u16 buf pos)
               for n-left = (be-u16 buf (+ pos 2))
               do (incf pos 4)
                  (vector-push-extend (cons first n-left) ranges)
                  (decf count (1+ n-left)))
         (values (make-cff-charsets :format 2 :entries (coerce ranges 'simple-vector)) pos))))))

(defun cff-pack-charsets (charset)
  (declare (type (or null cff-charsets) charset))
  (unless charset
    (return-from cff-pack-charsets (make-octet-vector 0)))
  (let* ((fmt (cff-charsets-format charset))
         (entries (cff-charsets-entries charset))
         (n (length entries))
         (buf (make-octet-buf (+ 1 (* n 4)))))
    (buf-push-byte buf fmt)
    (ecase fmt
      (0
       (dotimes (i n)
         (buf-push-u16 buf (aref entries i))))
      (1
       (dotimes (i n)
         (let ((r (aref entries i)))
           (buf-push-u16 buf (car r))
           (buf-push-byte buf (cdr r)))))
      (2
       (dotimes (i n)
         (let ((r (aref entries i)))
           (buf-push-u16 buf (car r))
           (buf-push-u16 buf (cdr r))))))
    (buf-to-octets buf)))

(defun cff-charset-gid-to-sid (charset gid)
  (declare (type cff-charsets charset) (type fixnum gid))
  (when (zerop gid) (return-from cff-charset-gid-to-sid 0))
  (let ((entries (cff-charsets-entries charset)))
    (ecase (cff-charsets-format charset)
      (0 (aref entries (1- gid)))
      ((1 2)
       (let ((cur 1))
         (loop for i fixnum from 0 below (length entries)
               for (first . n-left) = (aref entries i)
               do (when (<= gid (+ cur n-left))
                    (return (+ first (- gid cur))))
                  (incf cur (1+ n-left))
               finally (error 'cff-error :message "GID out of charset range")))))))

(defun cff-read-fdselect (buf pos num-glyphs)
  "Read CFF FDSelect at POS for NUM-GLYPHS."
  (declare (type octet-vector buf) (type fixnum pos num-glyphs))
  (let ((fmt (aref buf pos)))
    (incf pos)
    (ecase fmt
      (0
       (let ((fds (make-array num-glyphs)))
         (dotimes (i num-glyphs)
           (setf (aref fds i) (aref buf pos))
           (incf pos))
         (values (make-cff-fdselect :format 0 :entries fds) pos)))
      (3
       (let* ((nranges (be-u16 buf pos))
              (ranges (make-array nranges)))
         (incf pos 2)
         (dotimes (i nranges)
           (let ((first (be-u16 buf pos))
                 (fd (aref buf (+ pos 2))))
             (incf pos 3)
             (setf (aref ranges i) (cons first fd))))
         (unless (or (zerop nranges) (zerop (car (aref ranges 0))))
           (error 'cff-error :message "FDSelect format 3 first range does not start at 0"))
         (let ((sentinel (be-u16 buf pos)))
           (incf pos 2)
           (unless (= sentinel num-glyphs)
             (error 'cff-error
                    :message (format nil "FDSelect sentinel ~D != num_glyphs ~D" sentinel num-glyphs))))
         (values (make-cff-fdselect :format 3 :entries ranges) pos))))))

(defun cff-pack-fdselect (fdselect num-glyphs)
  (declare (type (or null cff-fdselect) fdselect) (type fixnum num-glyphs))
  (unless fdselect
    (return-from cff-pack-fdselect (make-octet-vector 0)))
  (let* ((fmt (cff-fdselect-format fdselect))
         (entries (cff-fdselect-entries fdselect))
         (n (length entries))
         (buf (make-octet-buf (+ 5 (* n 3)))))
    (buf-push-byte buf fmt)
    (ecase fmt
      (0
       (unless (= n num-glyphs)
         (error 'cff-error :message "FDSelect format 0 length mismatch"))
       (dotimes (i n)
         (buf-push-byte buf (aref entries i))))
      (3
       (buf-push-u16 buf n)
       (dotimes (i n)
         (let ((r (aref entries i)))
           (buf-push-u16 buf (car r))
           (buf-push-byte buf (cdr r))))
       (buf-push-u16 buf num-glyphs)))
    (buf-to-octets buf)))

(defun cff-fdselect-lookup (fdselect gid &optional num-fds)
  (declare (type cff-fdselect fdselect) (type fixnum gid))
  (let* ((entries (cff-fdselect-entries fdselect))
         (fd (ecase (cff-fdselect-format fdselect)
               (0 (aref entries gid))
               (3
                (if (zerop gid)
                    (cdr (aref entries 0))
                    (let ((i 1)
                          (n (length entries)))
                      (loop while (and (< i n) (>= gid (car (aref entries i))))
                            do (incf i))
                      (cdr (aref entries (1- i)))))))))
    (when (and num-fds (>= fd num-fds))
      (error 'cff-error :message (format nil "Invalid Font DICT index ~D" fd)))
    fd))

(defun cff-read-fdarray (cff)
  (declare (type cff-font cff))
  (unless (cff-font-cidfont-p cff)
    (return-from cff-read-fdarray nil))
  (let* ((off (truncate (cff-dict-get (cff-font-topdict cff) "FDArray" 0)))
         (idx (cff-read-index (cff-font-stream cff) off :cff2-p (= (cff-font-major cff) 2)))
         (n (cff-index-count idx))
         (arr (make-array n :initial-element nil)))
    (setf (cff-font-num-fds cff) n)
    (dotimes (i n)
      (let ((bytes (cff-index-entry-bytes idx i)))
        (when (> (length bytes) 0)
          (setf (aref arr i) (cff-dict-unpack bytes 0 (length bytes))))))
    (setf (cff-font-fdarray cff) arr)
    arr))

(defun cff-read-private (cff)
  (declare (type cff-font cff))
  (let ((stream (cff-font-stream cff)))
    (if (cff-font-cidfont-p cff)
        (progn
          (unless (cff-font-fdarray cff)
            (cff-read-fdarray cff))
          (let* ((nfds (cff-font-num-fds cff))
                 (privs (make-array nfds :initial-element nil)))
            (dotimes (i nfds)
              (let ((fd (aref (cff-font-fdarray cff) i)))
                (when (and fd (cff-dict-known fd "Private"))
                  (let ((sz (truncate (cff-dict-get fd "Private" 0)))
                        (off (truncate (cff-dict-get fd "Private" 1))))
                    (when (> sz 0)
                      (setf (aref privs i) (cff-dict-unpack stream off (+ off sz))))))))
            (setf (cff-font-private cff) privs)
            privs))
        (let ((privs (make-array 1 :initial-element nil)))
          (setf (cff-font-num-fds cff) 1)
          (when (cff-dict-known (cff-font-topdict cff) "Private")
            (let ((sz (truncate (cff-dict-get (cff-font-topdict cff) "Private" 0)))
                  (off (truncate (cff-dict-get (cff-font-topdict cff) "Private" 1))))
              (when (> sz 0)
                (setf (aref privs 0) (cff-dict-unpack stream off (+ off sz))))))
          (setf (cff-font-private cff) privs)
          privs))))

(defun cff-read-subrs (cff)
  (declare (type cff-font cff))
  (let ((stream (cff-font-stream cff))
        (cff2-p (= (cff-font-major cff) 2)))
    (when (and (cff-font-cidfont-p cff) (null (cff-font-fdselect cff)))
      (let ((off (truncate (cff-dict-get (cff-font-topdict cff) "FDSelect" 0))))
        (setf (cff-font-fdselect cff)
              (cff-read-fdselect stream off (cff-font-num-glyphs cff)))))
    (when (and (cff-font-cidfont-p cff) (null (cff-font-fdarray cff)))
      (cff-read-fdarray cff))
    (unless (cff-font-private cff)
      (cff-read-private cff))
    (unless (cff-font-gsubr cff)
      (setf (cff-font-gsubr cff)
            (cff-read-index stream (cff-font-gsubr-offset cff) :cff2-p nil)))
    (let* ((nfds (cff-font-num-fds cff))
           (subrs (make-array nfds :initial-element nil)))
      (if (cff-font-cidfont-p cff)
          (dotimes (i nfds)
            (let ((priv (aref (cff-font-private cff) i)))
              (when (and priv (cff-dict-known priv "Subrs"))
                (let ((off (+ (truncate (cff-dict-get (aref (cff-font-fdarray cff) i) "Private" 1))
                              (truncate (cff-dict-get priv "Subrs" 0)))))
                  (setf (aref subrs i) (cff-read-index stream off :cff2-p cff2-p))))))
          (let ((priv (aref (cff-font-private cff) 0)))
            (when (and priv (cff-dict-known priv "Subrs"))
              (let ((off (+ (truncate (cff-dict-get (cff-font-topdict cff) "Private" 1))
                            (truncate (cff-dict-get priv "Subrs" 0)))))
                (setf (aref subrs 0) (cff-read-index stream off :cff2-p cff2-p))))))
      (setf (cff-font-subrs cff) subrs)
      subrs)))

(defun read-cff (buf &optional (font-index 0))
  "Parse CFF 1.0 or CFF2 table header, Name, Top DICT, String INDEX, and CharStrings count."
  (declare (type octet-vector buf) (type fixnum font-index))
  (when (< (length buf) 4)
    (error 'cff-error :message "CFF stream too short"))
  (let* ((major (aref buf 0))
         (minor (aref buf 1))
         (hdr-size (aref buf 2))
         (offsize (if (= major 2) (be-u16 buf 3) (aref buf 3)))
         (pos hdr-size)
         (cff2-p (= major 2)))
    (when (> major 2)
      (error 'cff-error :message (format nil "Unsupported CFF major version ~D" major)))
    (when (and (not cff2-p) (or (< offsize 1) (> offsize 4)))
      (error 'cff-error :message (format nil "Invalid CFF header offsize ~D" offsize)))
    (let ((name-idx nil)
          (fontname "")
          (topdict nil)
          (string-idx nil))
      (if cff2-p
          (setf name-idx (cff-new-index 0))
          (multiple-value-bind (idx next) (cff-read-index buf pos)
            (when (>= font-index (cff-index-count idx))
              (error 'cff-error :message "CFF fontset index out of bounds"))
            (setf name-idx idx
                  fontname (octets-to-ascii-string (cff-index-entry-bytes idx font-index))
                  pos next)))
      (if cff2-p
          (progn
            (setf topdict (cff-dict-unpack buf pos (+ pos offsize)))
            (incf pos offsize))
          (multiple-value-bind (td-idx next) (cff-read-index buf pos)
            (when (>= font-index (cff-index-count td-idx))
              (error 'cff-error :message "CFF Top DICT index out of bounds"))
            (let ((td-bytes (cff-index-entry-bytes td-idx font-index)))
              (setf topdict (cff-dict-unpack td-bytes 0 (length td-bytes))
                    pos next))))
      (when (and (cff-dict-known topdict "CharstringType")
                 (/= (truncate (cff-dict-get topdict "CharstringType" 0)) 2))
        (error 'cff-error :message "Only Type 2 charstrings supported"))
      (when (cff-dict-known topdict "SyntheticBase")
        (error 'cff-error :message "Synthetic CFF fonts not supported"))
      (unless cff2-p
        (multiple-value-bind (s-idx next) (cff-read-index buf pos)
          (setf string-idx s-idx
                pos next)))
      (let* ((gsubr-offset pos)
             (cs-offset (truncate (cff-dict-get topdict "CharStrings" 0)))
             (num-glyphs (if cff2-p (be-u32 buf cs-offset) (be-u16 buf cs-offset)))
             (cidfont-p (cff-dict-known topdict "ROS")))
        (make-cff-font
         :fontname fontname
         :major major
         :minor minor
         :hdr-size hdr-size
         :offsize offsize
         :name name-idx
         :topdict topdict
         :string string-idx
         :gsubr-offset gsubr-offset
         :num-glyphs num-glyphs
         :stream buf
         :index font-index
         :cidfont-p cidfont-p)))))

;; Type 2 charstring interpreter and subroutine inliner (writecff.c:1720-2454)

(defstruct cs2-state
  (status :ok :type keyword)
  (num-stems 0 :type fixnum)
  (phase 0 :type fixnum)
  (nest 0 :type fixnum)
  (have-width nil :type boolean)
  (width 0.0d0 :type double-float)
  (stack-top 0 :type fixnum)
  (stack (make-array +cs-arg-stack-max+ :element-type 'double-float :initial-element 0.0d0)
         :type (simple-array double-float (*)))
  (trn (make-array +cs-trans-array-max+ :element-type 'double-float :initial-element 0.0d0)
       :type (simple-array double-float (*))))

(defun cs2-clear-stack (st dst)
  (declare (type cs2-state st) (type octet-buf dst))
  (let ((stack (cs2-state-stack st)))
    (dotimes (i (cs2-state-stack-top st))
      (let* ((value (aref stack i))
             (ivalue (floor (+ value 0.5d0))))
        (cond
          ((or (>= value #x8000) (<= value (- #x8001)))
           (error 'cff-error :message "Type 2 charstring operand overflow"))
          ((> (abs (- value (float ivalue 1.0d0))) 3.0d-5)
           (let* ((fl (floor value))
                  (frac (truncate (* (- value (float fl 1.0d0)) 65536.0d0))))
             (buf-push-byte dst 255)
             (buf-push-u16 dst (logand fl #xFFFF))
             (buf-push-u16 dst (logand frac #xFFFF))))
          ((<= -107 ivalue 107)
           (buf-push-byte dst (+ ivalue 139)))
          ((<= 108 ivalue 1131)
           (let ((v (+ #xF700 (- ivalue 108))))
             (buf-push-byte dst (ldb (byte 8 8) v))
             (buf-push-byte dst (ldb (byte 8 0) v))))
          ((<= -1131 ivalue -108)
           (let ((v (+ #xFB00 (- (- ivalue) 108))))
             (buf-push-byte dst (ldb (byte 8 8) v))
             (buf-push-byte dst (ldb (byte 8 0) v))))
          ((<= -32768 ivalue 32767)
           (buf-push-byte dst 28)
           (buf-push-u16 dst (logand ivalue #xFFFF)))
          (t (error 'cff-error :message "Unexpected Type 2 operand value"))))))
  (setf (cs2-state-stack-top st) 0))

(defun cs2-subr-bias (count)
  (declare (type fixnum count))
  (cond
    ((< count 1240) 107)
    ((< count 33900) 1131)
    (t 32768)))

(defun cs2-do-operator1 (st dst src pos end &optional warn)
  (declare (type cs2-state st) (type octet-buf dst) (type octet-vector src) (type fixnum pos end))
  (let ((op (aref src pos))
        (top (cs2-state-stack-top st))
        (stack (cs2-state-stack st)))
    (incf pos)
    (case op
      ((1 3 18 23) ; hstem vstem hstemhm vstemhm
       (when (and (zerop (cs2-state-phase st)) (oddp top))
         (setf (cs2-state-have-width st) t
               (cs2-state-width st) (aref stack 0)))
       (incf (cs2-state-num-stems st) (ash top -1))
       (cs2-clear-stack st dst)
       (buf-push-byte dst op)
       (setf (cs2-state-phase st) 1))
      ((19 20) ; hintmask cntrmask
       (when (< (cs2-state-phase st) 2)
         (when (and (zerop (cs2-state-phase st)) (oddp top))
           (setf (cs2-state-have-width st) t
                 (cs2-state-width st) (aref stack 0)))
         (incf (cs2-state-num-stems st) (ash top -1)))
       (cs2-clear-stack st dst)
       (buf-push-byte dst op)
       (when (> (cs2-state-num-stems st) 0)
         (let ((masklen (ash (+ (cs2-state-num-stems st) 7) -3)))
           (if (> (+ pos masklen) end)
               (setf (cs2-state-status st) :parse-error)
               (progn
                 (buf-push-bytes dst src pos (+ pos masklen))
                 (incf pos masklen)))))
       (setf (cs2-state-phase st) 2))
      (21 ; rmoveto
       (when (and (zerop (cs2-state-phase st)) (oddp top))
         (setf (cs2-state-have-width st) t
               (cs2-state-width st) (aref stack 0)))
       (cs2-clear-stack st dst)
       (buf-push-byte dst op)
       (setf (cs2-state-phase st) 2))
      ((4 22) ; vmoveto hmoveto
       (when (and (zerop (cs2-state-phase st)) (evenp top))
         (setf (cs2-state-have-width st) t
               (cs2-state-width st) (aref stack 0)))
       (cs2-clear-stack st dst)
       (buf-push-byte dst op)
       (setf (cs2-state-phase st) 2))
      (14
       (cond
         ((= top 1)
          (setf (cs2-state-have-width st) t
                (cs2-state-width st) (aref stack 0))
          (cs2-clear-stack st dst)
          (buf-push-byte dst op)
          (setf (cs2-state-status st) :char-end))
         ((or (= top 4) (= top 5))
          (when warn (funcall warn "cff" "'seac' character deprecated in type 2 charstring"))
          (setf (cs2-state-status st) :parse-error))
         (t
          (when (> top 0)
            (when warn (funcall warn "cff" "operand stack not empty")))
          (buf-push-byte dst op)
          (setf (cs2-state-status st) :char-end))))
      (15
       (when warn (funcall warn "cff2" "unsupported setvindex operator"))
       (setf (cs2-state-status st) :parse-error))
      (16
       (when warn (funcall warn "cff2" "unsupported blend operator"))
       (setf (cs2-state-status st) :parse-error))
      ((5 6 7 8 24 25 26 27 30 31)
       (if (< (cs2-state-phase st) 2)
           (progn
             (when warn (funcall warn "cff" "broken type 2 charstring"))
             (setf (cs2-state-status st) :parse-error))
           (progn
             (cs2-clear-stack st dst)
             (buf-push-byte dst op))))
      (otherwise
       (when warn
         (funcall warn "cff"
                  (format nil "Type 2 Charstring Parser: unknown charstring operator: 0x~2,'0x" op)))
       (setf (cs2-state-status st) :parse-error)))
    pos))

(defun cs2-do-operator2 (st dst src pos end &optional warn)
  (declare (type cs2-state st) (type octet-buf dst) (type octet-vector src) (type fixnum pos end))
  (incf pos)
  (when (>= pos end)
    (setf (cs2-state-status st) :parse-error)
    (return-from cs2-do-operator2 pos))
  (let ((op (aref src pos))
        (stack (cs2-state-stack st))
        (trn (cs2-state-trn st)))
    (incf pos)
    (macrolet ((need (n)
                 `(when (< (cs2-state-stack-top st) ,n)
                    (setf (cs2-state-status st) :stack-error)
                    (return-from cs2-do-operator2 pos))))
      (case op
        ((34 35 36 37)
         (if (< (cs2-state-phase st) 2)
             (progn
               (when warn (funcall warn "cff" "Type 2 Charstring Parser: broken type 2 charstring"))
               (setf (cs2-state-status st) :parse-error))
             (progn
               (cs2-clear-stack st dst)
               (buf-push-byte dst 12)
               (buf-push-byte dst op))))
        (3
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (setf (aref stack (1- top))
                 (if (and (/= (aref stack top) 0.0d0) (/= (aref stack (1- top)) 0.0d0))
                     1.0d0 0.0d0))))
        (4
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (setf (aref stack (1- top))
                 (if (or (/= (aref stack top) 0.0d0) (/= (aref stack (1- top)) 0.0d0))
                     1.0d0 0.0d0))))
        (5
         (need 1)
         (let ((i (1- (cs2-state-stack-top st))))
           (setf (aref stack i) (if (/= (aref stack i) 0.0d0) 0.0d0 1.0d0))))
        (9
         (need 1)
         (let ((i (1- (cs2-state-stack-top st))))
           (setf (aref stack i) (abs (aref stack i)))))
        (10
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (incf (aref stack (1- top)) (aref stack top))))
        (11
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (decf (aref stack (1- top)) (aref stack top))))
        (12
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (setf (aref stack (1- top)) (/ (aref stack (1- top)) (aref stack top)))))
        (14
         (need 1)
         (let ((i (1- (cs2-state-stack-top st))))
           (setf (aref stack i) (- (aref stack i)))))
        (15
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (setf (aref stack (1- top))
                 (if (= (aref stack top) (aref stack (1- top))) 1.0d0 0.0d0))))
        (18
         (need 1)
         (decf (cs2-state-stack-top st)))
        (20
         (need 2)
         (let ((idx (truncate (aref stack (decf (cs2-state-stack-top st)))))
               (val (aref stack (decf (cs2-state-stack-top st)))))
           (if (or (< idx 0) (>= idx +cs-trans-array-max+))
               (setf (cs2-state-status st) :stack-error)
               (setf (aref trn idx) val))))
        (21
         (need 1)
         (let* ((top (cs2-state-stack-top st))
                (idx (truncate (aref stack (1- top)))))
           (if (or (< idx 0) (>= idx +cs-trans-array-max+))
               (setf (cs2-state-status st) :stack-error)
               (setf (aref stack (1- top)) (aref trn idx)))))
        (22
         (need 4)
         (let ((top (- (cs2-state-stack-top st) 3)))
           (setf (cs2-state-stack-top st) top)
           (when (> (aref stack (+ top 1)) (aref stack (+ top 2)))
             (setf (aref stack (1- top)) (aref stack top)))))
        (23
         (when warn (funcall warn "cff" "Type 2 Charstring Parser: Charstring operator 'random' found."))
         (if (>= (cs2-state-stack-top st) +cs-arg-stack-max+)
             (setf (cs2-state-status st) :stack-error)
             (progn
               (setf (aref stack (cs2-state-stack-top st)) 1.0d0)
               (incf (cs2-state-stack-top st)))))
        (24
         (need 2)
         (let ((top (decf (cs2-state-stack-top st))))
           (setf (aref stack (1- top)) (* (aref stack (1- top)) (aref stack top)))))
        (26
         (need 1)
         (let ((i (1- (cs2-state-stack-top st))))
           (setf (aref stack i) (sqrt (aref stack i)))))
        (27
         (need 1)
         (let ((top (cs2-state-stack-top st)))
           (if (>= top +cs-arg-stack-max+)
               (setf (cs2-state-status st) :stack-error)
               (setf (aref stack top) (aref stack (1- top))
                     (cs2-state-stack-top st) (1+ top)))))
        (28
         (need 2)
         (let ((top (cs2-state-stack-top st)))
           (rotatef (aref stack (- top 2)) (aref stack (- top 1)))))
        (29
         (need 2)
         (let* ((top (cs2-state-stack-top st))
                (idx (truncate (aref stack (1- top)))))
           (if (< idx 0)
               (setf (aref stack (1- top)) (aref stack (- top 2)))
               (progn
                 (need (+ idx 2))
                 (setf (aref stack (1- top)) (aref stack (- top idx 2)))))))
        (30
         (need 2)
         (let ((j (truncate (aref stack (decf (cs2-state-stack-top st)))))
               (n (truncate (aref stack (decf (cs2-state-stack-top st)))))
               (top (cs2-state-stack-top st)))
           (need n)
           (when (> n 0)
             (if (> j 0)
                 (dotimes (step (mod j n))
                   (let ((save (aref stack (1- top))))
                     (loop for i fixnum from (1- top) downto (1+ (- top n))
                           do (setf (aref stack i) (aref stack (1- i))))
                     (setf (aref stack (- top n)) save)))
                 (dotimes (step (mod (- j) n))
                   (let ((save (aref stack (- top n))))
                     (loop for i fixnum from (- top n) below (1- top)
                           do (setf (aref stack i) (aref stack (1+ i))))
                     (setf (aref stack (1- top)) save)))))))
        (otherwise
         (when warn
           (funcall warn "cff"
                    (format nil "Type 2 Charstring Parser: unknown charstring operator: 0x0c~2,'0x" op)))
         (setf (cs2-state-status st) :parse-error))))
    pos))

(defun cs2-exec (st dst src start end gsubr subr cff2-p &optional warn)
  (declare (type cs2-state st) (type octet-buf dst)
           (type octet-vector src) (type fixnum start end))
  (when (> (cs2-state-nest st) +cs-subr-nest-max+)
    (error 'cff-error :message "Type 2 subroutine nested too deeply"))
  (incf (cs2-state-nest st))
  (let ((pos start)
        (stack (cs2-state-stack st)))
    (declare (type fixnum pos))
    (loop while (and (< pos end) (eq (cs2-state-status st) :ok))
          for b0 = (aref src pos)
          do (cond
               ((= b0 255)
                (incf pos)
                (if (> (+ pos 4) end)
                    (setf (cs2-state-status st) :parse-error)
                    (let* ((hi (be-s16 src pos))
                           (lo (be-u16 src (+ pos 2)))
                           (val (+ (float hi 1.0d0) (/ (float lo 1.0d0) 65536.0d0))))
                      (if (>= (cs2-state-stack-top st) +cs-arg-stack-max+)
                          (setf (cs2-state-status st) :stack-error)
                          (progn
                            (setf (aref stack (cs2-state-stack-top st)) val)
                            (incf (cs2-state-stack-top st))
                            (incf pos 4))))))
               ((= b0 11)
                (setf (cs2-state-status st) :subr-return))
               ((or (= b0 29) (= b0 10))
                (if (< (cs2-state-stack-top st) 1)
                    (setf (cs2-state-status st) :stack-error)
                    (let ((idx-obj (if (= b0 29) gsubr subr))
                          (raw-id (truncate (aref stack (decf (cs2-state-stack-top st))))))
                      (unless idx-obj
                        (error 'cff-error :message "Subroutine called but no Subr INDEX present"))
                      (let* ((cnt (cff-index-count idx-obj))
                             (sid (+ raw-id (cs2-subr-bias cnt))))
                        (when (or (< sid 0) (>= sid cnt))
                          (error 'cff-error
                                 :message (format nil "Invalid subroutine index ~D (count ~D)" sid cnt)))
                        (let* ((offs (cff-index-offsets idx-obj))
                               (s-start (1- (aref offs sid)))
                               (s-end (1- (aref offs (1+ sid)))))
                          (cs2-exec st dst (cff-index-data idx-obj) s-start s-end gsubr subr cff2-p warn)))
                      (incf pos))))
               ((= b0 12)
                (setf pos (cs2-do-operator2 st dst src pos end warn)))
               ((and (< b0 32) (/= b0 28))
                (setf pos (cs2-do-operator1 st dst src pos end warn)))
               (t
                (let ((val 0)
                      (ok t))
                  (incf pos)
                  (cond
                    ((= b0 28)
                     (if (> (+ pos 2) end)
                         (setf ok nil)
                         (progn
                           (setf val (be-s16 src pos))
                           (incf pos 2))))
                    ((<= 32 b0 246)
                     (setf val (- b0 139)))
                    ((<= 247 b0 250)
                     (if (>= pos end)
                         (setf ok nil)
                         (progn
                           (setf val (+ (* (- b0 247) 256) (aref src pos) 108))
                           (incf pos))))
                    ((<= 251 b0 254)
                     (if (>= pos end)
                         (setf ok nil)
                         (progn
                           (setf val (- (- (* (- b0 251) 256)) (aref src pos) 108))
                           (incf pos))))
                    (t (setf ok nil)))
                  (cond
                    ((not ok) (setf (cs2-state-status st) :parse-error))
                    ((>= (cs2-state-stack-top st) +cs-arg-stack-max+)
                     (setf (cs2-state-status st) :stack-error))
                    (t
                     (setf (aref stack (cs2-state-stack-top st)) (float val 1.0d0))
                     (incf (cs2-state-stack-top st))))))))
    (cond
      (cff2-p
       (buf-push-byte dst 14))
      ((eq (cs2-state-status st) :subr-return)
       (setf (cs2-state-status st) :ok))
      ((member (cs2-state-status st) '(:parse-error :stack-error))
       (error 'cff-error
              :message (format nil "Type 2 Charstring Parser: parsing charstring failed: (status=~D, stack=~D)"
                               (if (eq (cs2-state-status st) :stack-error) -2 -1)
                               (cs2-state-stack-top st)))))
    (decf (cs2-state-nest st))))

(defun cs-copy-charstring (src gsubr subr
                           &key (default-width 0.0d0) (nominal-width 0.0d0) (cff2-p nil) warn)
  "Expand all callsubr/callgsubr in Type 2 charstring SRC. Returns (values expanded-bytes width)."
  (declare (type octet-vector src))
  (let ((st (make-cs2-state))
        (dst (make-octet-buf (max 64 (* 2 (length src))))))
    (cs2-exec st dst src 0 (length src) gsubr subr cff2-p warn)
    (values (buf-to-octets dst)
            (if (cs2-state-have-width st)
                (+ nominal-width (cs2-state-width st))
                default-width))))

(defun cff-set-name (cff fullname)
  (declare (type cff-font cff) (type string fullname))
  (when (> (length fullname) 127)
    (error 'cff-error :message "CFF FontName length exceeds 127"))
  (let ((idx (cff-new-index 1))
        (bytes (ascii-string-to-octets fullname)))
    (setf (aref (cff-index-offsets idx) 1) (1+ (length bytes))
          (cff-index-data idx) bytes
          (cff-font-name cff) idx)
    idx))

(defun cff-write-fontfile (cff fullname)
  "Pack CFF font structure identically to LuaTeX writecff.c:write_fontfile."
  (declare (type cff-font cff) (type string fullname))
  (let ((topdict (cff-font-topdict cff))
        (nfds (cff-font-num-fds cff))
        (fdarray-dicts (cff-font-fdarray cff))
        (priv-dicts (cff-font-private cff)))
    (cff-dict-remove topdict "UniqueID")
    (cff-dict-remove topdict "XUID")
    (cff-dict-remove topdict "Private")
    (cff-dict-remove topdict "Encoding")
    (cff-dict-remove topdict "vstore")
    (cff-dict-remove topdict "maxstack")
    (unless (cff-dict-known topdict "charset")
      (cff-dict-add topdict "charset" 1))
    (cff-set-name cff fullname)
    (let ((priv-packed (make-array nfds :initial-element (make-octet-vector 0)))
          (fdarray-idx (cff-new-index nfds))
          (topdict-idx (cff-new-index 1)))
      (let ((td-init (cff-dict-pack topdict)))
        (setf (aref (cff-index-offsets topdict-idx) 1) (1+ (length td-init))))
      (let ((fd-off 1))
        (dotimes (i nfds)
          (let* ((pdict (and priv-dicts (aref priv-dicts i)))
                 (pbytes (if pdict (cff-dict-pack pdict) (make-octet-vector 0))))
            (when (and pdict (< (length pbytes) 1))
              (cff-dict-remove (aref fdarray-dicts i) "Private"))
            (setf (aref priv-packed i) pbytes)
            (let ((fdbytes (cff-dict-pack (aref fdarray-dicts i))))
              (incf fd-off (length fdbytes))
              (setf (aref (cff-index-offsets fdarray-idx) (1+ i)) fd-off)))))
      (let* ((name-bytes (cff-pack-index (cff-font-name cff)))
             (topdict-idx-size (cff-index-size topdict-idx))
             (string-bytes (cff-pack-index (cff-font-string cff)))
             (gsubr-bytes (cff-pack-index (cff-font-gsubr cff)))
             (charset-bytes (cff-pack-charsets (cff-font-charsets cff)))
             (fdselect-bytes (cff-pack-fdselect (cff-font-fdselect cff) (cff-font-num-glyphs cff)))
             (cstrings-bytes (cff-pack-index (cff-font-cstrings cff)))
             (fdarray-idx-size (cff-index-size fdarray-idx))
             (priv-total (loop for i fixnum from 0 below nfds sum (length (aref priv-packed i))))
             (total (+ 4
                       (length name-bytes)
                       topdict-idx-size
                       (length string-bytes)
                       (length gsubr-bytes)
                       (length charset-bytes)
                       (length fdselect-bytes)
                       (length cstrings-bytes)
                       fdarray-idx-size
                       priv-total))
             (dest (make-octet-vector total))
             (offset 0))
        ;; Header
        (setf (aref dest 0) 1
              (aref dest 1) (cff-font-minor cff)
              (aref dest 2) 4
              (aref dest 3) 4
              offset 4)
        ;; Name INDEX
        (replace dest name-bytes :start1 offset)
        (incf offset (length name-bytes))
        ;; Top DICT INDEX placeholder
        (let ((topdict-offset offset))
          (incf offset topdict-idx-size)
          ;; String INDEX
          (replace dest string-bytes :start1 offset)
          (incf offset (length string-bytes))
          ;; Global Subrs INDEX
          (replace dest gsubr-bytes :start1 offset)
          (incf offset (length gsubr-bytes))
          ;; charset
          (cff-dict-set topdict "charset" 0 offset)
          (replace dest charset-bytes :start1 offset)
          (incf offset (length charset-bytes))
          ;; FDSelect
          (cff-dict-set topdict "FDSelect" 0 offset)
          (replace dest fdselect-bytes :start1 offset)
          (incf offset (length fdselect-bytes))
          ;; CharStrings
          (cff-dict-set topdict "CharStrings" 0 offset)
          (replace dest cstrings-bytes :start1 offset)
          (incf offset (length cstrings-bytes))
          ;; FDArray placeholder
          (cff-dict-set topdict "FDArray" 0 offset)
          (let ((fdarray-offset offset)
                (fd-data (make-octet-vector (1- (aref (cff-index-offsets fdarray-idx) nfds)))))
            (incf offset fdarray-idx-size)
            (dotimes (i nfds)
              (let* ((pbytes (aref priv-packed i))
                     (psize (length pbytes)))
                (when (> psize 0)
                  (replace dest pbytes :start1 offset)
                  (cff-dict-set (aref fdarray-dicts i) "Private" 0 psize)
                  (cff-dict-set (aref fdarray-dicts i) "Private" 1 offset))
                (let ((fdbytes (cff-dict-pack (aref fdarray-dicts i))))
                  (replace fd-data fdbytes :start1 (1- (aref (cff-index-offsets fdarray-idx) i))))
                (incf offset psize)))
            (setf (cff-index-data fdarray-idx) fd-data)
            (let ((packed-fda (cff-pack-index fdarray-idx)))
              (replace dest packed-fda :start1 fdarray-offset)))
          ;; Top DICT INDEX final write
          (let ((packed-td-data (cff-dict-pack topdict)))
            (setf (cff-index-data topdict-idx) packed-td-data)
            (let ((packed-td (cff-pack-index topdict-idx)))
              (replace dest packed-td :start1 topdict-offset))))
        dest))))

(defun subset-cff (cff used-cids fontname subset-tag
                   &key font-bbox (tex-font 0) (stream-provider 0) glyph-stream-provider warn)
  "Subset a non-CID CFF font to CID-keyed CFF identically to LuaTeX writecff.c:write_cff.
Returns (values cff-bytes cidset-bytes)."
  (declare (type cff-font cff) (type string fontname subset-tag))
  (let ((fullname (format nil "~A+~A" subset-tag fontname))
        (cff2-p (= (cff-font-major cff) 2))
        (provider-active-p (and (> tex-font 0) (= stream-provider 1) glyph-stream-provider)))
    (setf (cff-font-out-strings cff) (make-array 0 :adjustable t :fill-pointer 0))
    (cff-read-private cff)
    (cff-read-subrs cff)
    (let* ((priv0 (and (cff-font-private cff) (aref (cff-font-private cff) 0)))
           (default-width (if (and priv0 (cff-dict-known priv0 "defaultWidthX"))
                              (cff-dict-get priv0 "defaultWidthX" 0)
                              0.0d0))
           (nominal-width (if (and priv0 (cff-dict-known priv0 "nominalWidthX"))
                              (cff-dict-get priv0 "nominalWidthX" 0)
                              0.0d0))
           (sorted-cids (sort (remove-duplicates (cons 0 (copy-list used-cids))) #'<))
           (used-set (make-hash-table :test #'eql))
           (last-cid (reduce #'max sorted-cids :initial-value 0))
           (num-glyphs (length sorted-cids)))
      (dolist (c sorted-cids) (setf (gethash c used-set) t))
      (setf (cff-font-fdselect cff)
            (make-cff-fdselect :format 3 :entries (vector (cons 0 0))))
      (let ((cs-entries (make-array (1- num-glyphs))))
        (loop for c in (remove 0 sorted-cids)
              for i from 0
              do (setf (aref cs-entries i) c))
        (setf (cff-font-charsets cff) (make-cff-charsets :format 0 :entries cs-entries)))
      (when cff2-p
        (cff-dict-add (cff-font-topdict cff) "charset" 1))
      (cff-dict-add (cff-font-topdict cff) "CIDCount" 1)
      (cff-dict-set (cff-font-topdict cff) "CIDCount" 0 (1+ last-cid))
      (when cff2-p
        (cff-dict-add (cff-font-topdict cff) "FullName" 1)
        (cff-dict-set (cff-font-topdict cff) "FullName" 0 (cff-add-string cff fontname))
        (when font-bbox
          (cff-dict-add (cff-font-topdict cff) "FontBBox" 4)
          (dotimes (k 4)
            (cff-dict-set (cff-font-topdict cff) "FontBBox" k (elt font-bbox k)))))
      (let ((fd0 (cff-new-dict)))
        (cff-dict-add fd0 "FontName" 1)
        (cff-dict-set fd0 "FontName" 0 (cff-add-string cff fullname))
        (cff-dict-add fd0 "Private" 2)
        (setf (cff-font-fdarray cff) (vector fd0)
              (cff-font-num-fds cff) 1))
      (cff-dict-add (cff-font-topdict cff) "FDArray" 1)
      (cff-dict-add (cff-font-topdict cff) "FDSelect" 1)
      (cff-dict-remove (cff-font-topdict cff) "UniqueID")
      (cff-dict-remove (cff-font-topdict cff) "XUID")
      (cff-dict-remove (cff-font-topdict cff) "Private")
      (cff-dict-remove (cff-font-topdict cff) "Encoding")
      (let ((cs-off (truncate (cff-dict-get (cff-font-topdict cff) "CharStrings" 0)))
            (stream (cff-font-stream cff)))
        (multiple-value-bind (cs-hdr data-base) (cff-read-index-header stream cs-off :cff2-p cff2-p)
          (let ((cs-count (cff-index-count cs-hdr))
                (cs-offs (cff-index-offsets cs-hdr))
                (cs-buf (make-octet-buf 4096))
                (new-offs (make-array 0 :adjustable t :fill-pointer 0))
                (subr0 (and (cff-font-subrs cff) (aref (cff-font-subrs cff) 0)))
                (gid 0))
            (when (< cs-count 2)
              (error 'cff-error :message "No valid charstring data found"))
            (dotimes (code cs-count)
              (when (gethash code used-set)
                (if provider-active-p
                    (let ((provided (or (funcall glyph-stream-provider tex-font code 1)
                                        (make-octet-vector 0))))
                      (if (> (length provided) 0)
                          (progn
                            (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
                            (buf-push-bytes cs-buf provided))
                          (vector-push-extend (if (zerop gid) 1 0) new-offs)))
                    (let* ((s-start (+ data-base (1- (aref cs-offs code))))
                           (s-len (- (aref cs-offs (1+ code)) (aref cs-offs code)))
                           (raw (make-octet-vector s-len)))
                      (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
                      (replace raw stream :start2 s-start :end2 (+ s-start s-len))
                      (let ((expanded (cs-copy-charstring raw (cff-font-gsubr cff) subr0
                                                          :default-width default-width
                                                          :nominal-width nominal-width
                                                          :cff2-p cff2-p
                                                          :warn warn)))
                        (buf-push-bytes cs-buf expanded))))
                (incf gid)))
            (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
            (let ((new-cs (cff-new-index gid)))
              (dotimes (i (1+ gid))
                (setf (aref (cff-index-offsets new-cs) i) (aref new-offs i)))
              (setf (cff-index-data new-cs) (buf-to-octets cs-buf)
                    (cff-font-num-glyphs cff) gid
                    (cff-font-cstrings cff) new-cs)))))
      (setf (cff-font-gsubr cff) (cff-new-index 0))
      (when (cff-font-subrs cff)
        (setf (aref (cff-font-subrs cff) 0) nil))
      (when priv0
        (cff-dict-remove priv0 "Subrs"))
      (cff-dict-update (cff-font-topdict cff) cff)
      (cff-add-string cff "Adobe")
      (cff-add-string cff "Identity")
      (when (and (not cff2-p) priv0)
        (cff-dict-update priv0 cff))
      (cff-update-string cff)
      (cff-dict-add (cff-font-topdict cff) "ROS" 3)
      (cff-dict-set (cff-font-topdict cff) "ROS" 0 (cff-get-sid cff "Adobe"))
      (cff-dict-set (cff-font-topdict cff) "ROS" 1 (cff-get-sid cff "Identity"))
      (cff-dict-set (cff-font-topdict cff) "ROS" 2 0.0d0)
      ;; Note: LuaTeX write_cff (writecff.c:2844) does NOT set bit 0 (.notdef) in CIDSet.
      (values (cff-write-fontfile cff fullname)
              (build-cidset-from-cids sorted-cids :include-notdef-p nil)))))

(defun subset-cid-cff (cff used-cids fontname subset-tag
                       &key (tex-font 0) (stream-provider 0) glyph-stream-provider warn)
  "Subset an already CID-keyed CFF font identically to LuaTeX writecff.c:write_cid_cff.
Returns (values cff-bytes cidset-bytes)."
  (declare (type cff-font cff) (type string fontname subset-tag))
  (unless (cff-is-cidfont-p cff)
    (error 'cff-error :message "Font is not CID-keyed CFF"))
  (let* ((fullname (format nil "~A+~A" subset-tag fontname))
         (cff2-p (= (cff-font-major cff) 2))
         (provider-active-p (and (> tex-font 0) (= stream-provider 1) glyph-stream-provider))
         (sorted-cids (sort (remove-duplicates (cons 0 (copy-list used-cids))) #'<))
         (last-cid (reduce #'max sorted-cids :initial-value 0)))
    (when (and (not cff2-p) (>= last-cid (cff-font-num-glyphs cff)))
      (error 'cff-error :message (format nil "CID ~D out of glyph range ~D" last-cid (cff-font-num-glyphs cff))))
    (cff-read-subrs cff)
    (let ((cs-off (truncate (cff-dict-get (cff-font-topdict cff) "CharStrings" 0)))
          (stream (cff-font-stream cff)))
      (multiple-value-bind (cs-hdr data-base) (cff-read-index-header stream cs-off :cff2-p cff2-p)
        (let ((cs-offs (cff-index-offsets cs-hdr))
              (cs-buf (make-octet-buf 4096))
              (new-offs (make-array 0 :adjustable t :fill-pointer 0))
              (cs-entries (make-array 0 :adjustable t :fill-pointer 0))
              (fd-ranges (make-array 0 :adjustable t :fill-pointer 0))
              (prev-fd -1)
              (gid 0))
          (dolist (cid sorted-cids)
            (let* ((gid-org cid)
                   (fdsel (cff-fdselect-lookup (cff-font-fdselect cff) gid-org (cff-font-num-fds cff))))
              (if provider-active-p
                  (let ((provided (or (funcall glyph-stream-provider tex-font gid-org 1)
                                      (make-octet-vector 0))))
                    (if (> (length provided) 0)
                        (progn
                          (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
                          (buf-push-bytes cs-buf provided))
                        (vector-push-extend (if (zerop gid) 1 0) new-offs)))
                  (let* ((s-start (+ data-base (1- (aref cs-offs gid-org))))
                         (s-len (- (aref cs-offs (1+ gid-org)) (aref cs-offs gid-org)))
                         (raw (make-octet-vector s-len)))
                    (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
                    (replace raw stream :start2 s-start :end2 (+ s-start s-len))
                    (let ((expanded (cs-copy-charstring raw
                                                        (cff-font-gsubr cff)
                                                        (aref (cff-font-subrs cff) fdsel)
                                                        :cff2-p cff2-p
                                                        :warn warn)))
                      (buf-push-bytes cs-buf expanded))))
              (when (and (> cid 0) (> gid-org 0))
                (vector-push-extend cid cs-entries))
              (when (/= fdsel prev-fd)
                (vector-push-extend (cons gid fdsel) fd-ranges)
                (setf prev-fd fdsel))
              (incf gid)))
          (vector-push-extend (1+ (octet-buf-length cs-buf)) new-offs)
          (let ((new-cs (cff-new-index gid)))
            (dotimes (i (1+ gid))
              (setf (aref (cff-index-offsets new-cs) i) (aref new-offs i)))
            (setf (cff-index-data new-cs) (buf-to-octets cs-buf)
                  (cff-font-num-glyphs cff) gid
                  (cff-font-cstrings cff) new-cs
                  (cff-font-charsets cff) (make-cff-charsets :format 0
                                                             :entries (coerce cs-entries 'simple-vector))
                  (cff-font-fdselect cff) (make-cff-fdselect :format 3
                                                             :entries (coerce fd-ranges 'simple-vector)))))))
    (setf (cff-font-gsubr cff) (cff-new-index 0))
    (dotimes (i (cff-font-num-fds cff))
      (when (cff-font-subrs cff)
        (setf (aref (cff-font-subrs cff) i) nil))
      (when (and (cff-font-private cff) (aref (cff-font-private cff) i))
        (cff-dict-remove (aref (cff-font-private cff) i) "Subrs")))
    (values (cff-write-fontfile cff fullname)
            (build-cidset-from-cids sorted-cids :include-notdef-p t))))

(defun subset-cff-from-sfnt (sfnt-bytes used-cids fontname subset-tag
                             &key (subset-p t) (ttc-index 0)
                               (tex-font 0) (stream-provider 0) glyph-stream-provider warn)
  "Open SFNT/OTC, extract head/hhea/PCLT/post metrics, and subset CFF/CFF2 as writetype0.c.
Returns (values cff-bytes cidset-bytes sfnt-metrics-plist)."
  (declare (type octet-vector sfnt-bytes))
  (let ((sfont (sfnt-open sfnt-bytes)))
    (if (eq (sfnt-font-type sfont) :ttc)
        (sfnt-read-table-directory sfont (ttc-read-offset sfont ttc-index))
        (sfnt-read-table-directory sfont 0))
    (let* ((head (when (sfnt-find-table sfont "head") (tt-read-head sfont)))
           (upem (if head (tt-head-units-per-em head) 1000))
           (hhea (when (sfnt-find-table sfont "hhea") (tt-read-hhea sfont)))
           (pclt (tt-read-pclt sfont))
           (post (tt-read-post sfont))
           (metrics (list :upem upem
                          :bbox (when head
                                  (list (ttf-funit (tt-head-x-min head) upem)
                                        (ttf-funit (tt-head-y-min head) upem)
                                        (ttf-funit (tt-head-x-max head) upem)
                                        (ttf-funit (tt-head-y-max head) upem)))
                          :ascent (when hhea (ttf-funit (tt-hhea-ascender hhea) upem))
                          :descent (when hhea (ttf-funit (tt-hhea-descender hhea) upem))
                          :x-height (when pclt (ttf-funit (tt-pclt-x-height pclt) upem))
                          :cap-height (when pclt (ttf-funit (tt-pclt-cap-height pclt) upem))
                          :italic-angle (when post (tt-post-italic-angle-int post))))
           (cff-tag (if (sfnt-find-table sfont "CFF2") "CFF2" "CFF "))
           (raw-cff (sfnt-table-bytes sfont cff-tag)))
      (if (not subset-p)
          (values raw-cff nil metrics)
          (let ((cff (read-cff raw-cff 0)))
            (multiple-value-bind (sub-bytes cidset-bytes)
                (if (cff-is-cidfont-p cff)
                    (subset-cid-cff cff used-cids fontname subset-tag
                                    :tex-font tex-font
                                    :stream-provider stream-provider
                                    :glyph-stream-provider glyph-stream-provider
                                    :warn warn)
                    (subset-cff cff used-cids fontname subset-tag
                                :font-bbox (getf metrics :bbox)
                                :tex-font tex-font
                                :stream-provider stream-provider
                                :glyph-stream-provider glyph-stream-provider
                                :warn warn))
              (values sub-bytes cidset-bytes metrics)))))))
