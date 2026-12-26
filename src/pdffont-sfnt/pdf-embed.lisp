(in-package #:lisptex.pdffont-sfnt)

(defun divide-scaled (s m dd)
  "Exact LuaTeX utils.c:divide_scaled(s, m, dd)."
  (declare (type integer s m) (type fixnum dd))
  (let ((sign 1))
    (when (< s 0) (setf sign (- sign) s (- s)))
    (when (< m 0) (setf sign (- sign) m (- m)))
    (when (zerop m)
      (error 'sfnt-error :message "divide-scaled: division by zero"))
    (multiple-value-bind (q r) (truncate s m)
      (dotimes (i dd)
        (let ((r10 (* 10 r)))
          (multiple-value-bind (dq nr) (truncate r10 m)
            (setf q (+ (* 10 q) dq)
                  r nr))))
      (when (>= (* 2 r) m)
        (incf q))
      (* sign q))))

(defun divide-scaled-n (sd md n)
  "Exact LuaTeX utils.c:divide_scaled_n(sd, md, n)."
  (let* ((dd (* (/ (float sd 1.0d0) (float md 1.0d0)) (float n 1.0d0))))
    (cond
      ((> dd 0.0d0) (floor (+ dd 0.5d0)))
      ((< dd 0.0d0) (- (floor (+ (- dd) 0.5d0))))
      (t 0))))

(defun digest-to-subset-tag (digest)
  (declare (type octet-vector digest))
  (let ((a (make-array 6 :element-type 'fixnum :initial-element 0))
        (tag (make-string 6)))
    (setf (aref a 0) (loop for i fixnum from 0 below 13 sum (aref digest i)))
    (loop for i fixnum from 1 below 6
          do (setf (aref a i)
                   (+ (- (aref a (1- i)) (aref digest (1- i)))
                      (aref digest (mod (+ i 12) 16)))))
    (dotimes (i 6 tag)
      (setf (char tag i) (code-char (+ (mod (aref a i) 26) (char-code #\A)))))))

(defun make-cid-subset-tag (glyph-id-width-pairs fontname &key used-tags)
  "Compute 6-letter subset tag identically to LuaTeX utils.c:make_subset_tag for CID fonts.
GLYPH-ID-WIDTH-PAIRS is a list of (cid . wd) where wd = divide-scaled-n(char_width, font_size, 10000.0).
The second value is the round in which the tag was found; LuaTeX warns from round 3 on."
  (declare (type string fontname))
  (let ((sorted (sort (copy-list glyph-id-width-pairs) #'< :key #'car)))
    (loop for j fixnum from 0 below 100
          do (let ((buf (make-octet-buf 256)))
               (dolist (pair sorted)
                 (let ((id (logand (car pair) #xFFFFFFFF))
                       (wd (logand (cdr pair) #xFFFFFFFF)))
                   (buf-push-ascii buf (format nil "~5,'0D~5,'0D " id wd))))
               (buf-push-ascii buf fontname)
               ;; Little-endian 32-bit collision counter j (matches x86_64 C sizeof(int))
               (buf-push-byte buf (ldb (byte 8 0) j))
               (buf-push-byte buf (ldb (byte 8 8) j))
               (buf-push-byte buf (ldb (byte 8 16) j))
               (buf-push-byte buf (ldb (byte 8 24) j))
               (let ((tag (digest-to-subset-tag (md5-octets (buf-to-octets buf)))))
                 (unless (and used-tags (gethash tag used-tags))
                   (when used-tags (setf (gethash tag used-tags) t))
                   (return (values tag (1+ j))))))
          finally (error 'sfnt-error :message "Subset tag collision limit exceeded"))))

(defun make-simple-subset-tag (glyph-names fontname &key used-tags)
  "Compute 6-letter subset tag identically to LuaTeX utils.c:make_subset_tag for glyph-name sets."
  (declare (type string fontname))
  (let ((sorted (sort (copy-list glyph-names) #'string<)))
    (loop for j fixnum from 0 below 100
          do (let ((buf (make-octet-buf 256)))
               (dolist (g sorted)
                 (buf-push-ascii buf g)
                 (buf-push-byte buf (char-code #\Space)))
               (buf-push-ascii buf fontname)
               (buf-push-byte buf (ldb (byte 8 0) j))
               (buf-push-byte buf (ldb (byte 8 8) j))
               (buf-push-byte buf (ldb (byte 8 16) j))
               (buf-push-byte buf (ldb (byte 8 24) j))
               (let ((tag (digest-to-subset-tag (md5-octets (buf-to-octets buf)))))
                 (unless (and used-tags (gethash tag used-tags))
                   (when used-tags (setf (gethash tag used-tags) t))
                   (return tag))))
          finally (error 'sfnt-error :message "Subset tag collision limit exceeded"))))

(defstruct font-descriptor-metrics
  (ascent 0 :type fixnum)
  (ascent-set-p t :type boolean)
  (cap-height 0 :type fixnum)
  (cap-height-set-p t :type boolean)
  (descent 0 :type fixnum)
  (descent-set-p t :type boolean)
  (italic-angle 0 :type fixnum)
  (italic-angle-set-p t :type boolean)
  (stem-v 0 :type fixnum)
  (stem-v-set-p t :type boolean)
  (x-height 0 :type fixnum)
  (x-height-set-p t :type boolean)
  (bbox-llx 0 :type fixnum)
  (bbox-lly 0 :type fixnum)
  (bbox-urx 0 :type fixnum)
  (bbox-ury 0 :type fixnum))

(defun preset-font-metrics (&key (font-size 655360)
                                 (char-h-height 0)
                                 (char-cap-h-height 0)
                                 (char-y-depth 0)
                                 (char-dot-width 0)
                                 (x-height 0)
                                 (quad 655360))
  "Compute default FontDescriptor metrics identically to LuaTeX writefont.c:preset_fontmetrics."
  (let* ((ascent (divide-scaled char-h-height font-size 3))
         (cap-height (divide-scaled char-cap-h-height font-size 3))
         (raw-descent (- (divide-scaled char-y-depth font-size 3)))
         (descent (if (< raw-descent 0) raw-descent 0))
         (stem-v (divide-scaled (truncate char-dot-width 3) font-size 3))
         (xh (divide-scaled x-height font-size 3))
         (bbox3 (divide-scaled quad font-size 3))
         (bbox4 (max cap-height ascent)))
    (make-font-descriptor-metrics
     :ascent ascent
     :cap-height cap-height
     :descent descent
     :italic-angle 0
     :stem-v stem-v
     :x-height xh
     :bbox-llx 0
     :bbox-lly descent
     :bbox-urx bbox3
     :bbox-ury bbox4)))

(defun apply-sfnt-metrics (metrics sfnt-plist &key stem-v)
  "Apply SFNT head/hhea/PCLT/post/OS2 metrics onto FONT-DESCRIPTOR-METRICS."
  (declare (type font-descriptor-metrics metrics))
  (let ((bbox (getf sfnt-plist :bbox))
        (ascent (getf sfnt-plist :ascent))
        (descent (getf sfnt-plist :descent))
        (xh (getf sfnt-plist :x-height))
        (ch (getf sfnt-plist :cap-height))
        (ia (getf sfnt-plist :italic-angle)))
    (when bbox
      (setf (font-descriptor-metrics-bbox-llx metrics) (first bbox)
            (font-descriptor-metrics-bbox-lly metrics) (second bbox)
            (font-descriptor-metrics-bbox-urx metrics) (third bbox)
            (font-descriptor-metrics-bbox-ury metrics) (fourth bbox)))
    (when ascent
      (setf (font-descriptor-metrics-ascent metrics) ascent
            (font-descriptor-metrics-ascent-set-p metrics) t))
    (when descent
      (setf (font-descriptor-metrics-descent metrics) descent
            (font-descriptor-metrics-descent-set-p metrics) t))
    (when xh
      (setf (font-descriptor-metrics-x-height metrics) xh
            (font-descriptor-metrics-x-height-set-p metrics) t))
    (when ch
      (setf (font-descriptor-metrics-cap-height metrics) ch
            (font-descriptor-metrics-cap-height-set-p metrics) t))
    (when ia
      (setf (font-descriptor-metrics-italic-angle metrics) ia
            (font-descriptor-metrics-italic-angle-set-p metrics) t))
    (when stem-v
      (setf (font-descriptor-metrics-stem-v metrics) stem-v
            (font-descriptor-metrics-stem-v-set-p metrics) t)))
  metrics)

(defun fix-font-metrics (metrics)
  "Normalize FontBBox rectangle identically to LuaTeX writefont.c:fix_fontmetrics."
  (declare (type font-descriptor-metrics metrics))
  (cond
    ((< (font-descriptor-metrics-bbox-urx metrics) (font-descriptor-metrics-bbox-llx metrics))
     (rotatef (font-descriptor-metrics-bbox-llx metrics)
              (font-descriptor-metrics-bbox-urx metrics)))
    ((= (font-descriptor-metrics-bbox-urx metrics) (font-descriptor-metrics-bbox-llx metrics))
     (setf (font-descriptor-metrics-bbox-urx metrics)
           (1+ (font-descriptor-metrics-bbox-llx metrics)))))
  (cond
    ((< (font-descriptor-metrics-bbox-ury metrics) (font-descriptor-metrics-bbox-lly metrics))
     (rotatef (font-descriptor-metrics-bbox-lly metrics)
              (font-descriptor-metrics-bbox-ury metrics)))
    ((= (font-descriptor-metrics-bbox-ury metrics) (font-descriptor-metrics-bbox-lly metrics))
     (setf (font-descriptor-metrics-bbox-ury metrics)
           (1+ (font-descriptor-metrics-bbox-lly metrics)))))
  (unless (font-descriptor-metrics-ascent-set-p metrics)
    (setf (font-descriptor-metrics-ascent metrics) (font-descriptor-metrics-bbox-ury metrics)
          (font-descriptor-metrics-ascent-set-p metrics) t))
  (unless (font-descriptor-metrics-descent-set-p metrics)
    (setf (font-descriptor-metrics-descent metrics) (font-descriptor-metrics-bbox-lly metrics)
          (font-descriptor-metrics-descent-set-p metrics) t))
  (unless (font-descriptor-metrics-cap-height-set-p metrics)
    (setf (font-descriptor-metrics-cap-height metrics) (font-descriptor-metrics-bbox-ury metrics)
          (font-descriptor-metrics-cap-height-set-p metrics) t))
  metrics)

(defun format-cid-charwidth (w &key (format :opentype) (units-per-em 1000))
  "Format CID width W identically to LuaTeX pdfglyph.c:pdf_print_cid_charwidth."
  (declare (type integer w) (type fixnum units-per-em))
  (if (and (eq format :opentype) (/= units-per-em 1000))
      (format nil "~,1F" (/ (* (float w 1.0d0) (float units-per-em 1.0d0)) 10000.0d0))
      (let* ((neg (< w 0))
             (aw (abs w))
             (q (truncate aw 10))
             (r (rem aw 10)))
        (if (zerop r)
            (format nil "~:[~;-~]~D" neg q)
            (format nil "~:[~;-~]~D.~D" neg q r)))))

(defun cid-width-to-pdf-object (w &key (format :opentype) (units-per-em 1000))
  (if (and (eq format :opentype) (/= units-per-em 1000))
      (pdf-real (/ (* (float w 1.0d0) (float units-per-em 1.0d0)) 10000.0d0) :digits 1)
      (if (zerop (rem w 10))
          (pdf-int (truncate w 10))
          (pdf-real (/ (float w 1.0d0) 10.0d0) :digits 1))))

(defun build-cid-widths-array (glyph-id-width-pairs &key (format :opentype) (units-per-em 1000))
  "Build PDF /W array object identically to LuaTeX writefont.c:write_cid_charwidth_array."
  (let ((sorted (sort (copy-list glyph-id-width-pairs) #'< :key #'car)))
    (when (null sorted)
      (return-from build-cid-widths-array (make-pdf-array nil)))
    (let ((top-elems nil)
          (cur-start (car (first sorted)))
          (prev-id (car (first sorted)))
          (cur-run nil))
      (dolist (pair sorted)
        (let ((cid (car pair))
              (wd (cdr pair)))
          (when (> cid (1+ prev-id))
            (push (pdf-int cur-start) top-elems)
            (push (make-pdf-array (nreverse cur-run)) top-elems)
            (setf cur-start cid
                  cur-run nil))
          (push (cid-width-to-pdf-object wd :format format :units-per-em units-per-em) cur-run)
          (setf prev-id cid)))
      (push (pdf-int cur-start) top-elems)
      (push (make-pdf-array (nreverse cur-run)) top-elems)
      (make-pdf-array (nreverse top-elems)))))

(defun build-cidset-octets (cids &key (include-notdef-p t))
  (build-cidset-from-cids cids :include-notdef-p include-notdef-p))

(defun build-font-descriptor-dict (fontname metrics &key subset-tag (flags 4)
                                                         fontfile-key fontfile-objnum
                                                         cidset-objnum)
  "Build PDF /FontDescriptor dictionary identically to LuaTeX writefont.c:write_fontdescriptor."
  (fix-font-metrics metrics)
  (let* ((full-name (if subset-tag
                        (format nil "~A+~A" subset-tag fontname)
                        fontname))
         (entries
           (list (cons "Type" (pdf-name "FontDescriptor"))
                 (cons "FontName" (pdf-name full-name))
                 (cons "Flags" (pdf-int flags))
                 (cons "FontBBox" (pdf-array (pdf-int (font-descriptor-metrics-bbox-llx metrics))
                                             (pdf-int (font-descriptor-metrics-bbox-lly metrics))
                                             (pdf-int (font-descriptor-metrics-bbox-urx metrics))
                                             (pdf-int (font-descriptor-metrics-bbox-ury metrics)))))))
    (when (font-descriptor-metrics-ascent-set-p metrics)
      (setf entries (append entries (list (cons "Ascent" (pdf-int (font-descriptor-metrics-ascent metrics)))))))
    (when (font-descriptor-metrics-cap-height-set-p metrics)
      (setf entries (append entries (list (cons "CapHeight" (pdf-int (font-descriptor-metrics-cap-height metrics)))))))
    (when (font-descriptor-metrics-descent-set-p metrics)
      (setf entries (append entries (list (cons "Descent" (pdf-int (font-descriptor-metrics-descent metrics)))))))
    (when (font-descriptor-metrics-italic-angle-set-p metrics)
      (setf entries (append entries (list (cons "ItalicAngle" (pdf-int (font-descriptor-metrics-italic-angle metrics)))))))
    (when (font-descriptor-metrics-stem-v-set-p metrics)
      (setf entries (append entries (list (cons "StemV" (pdf-int (font-descriptor-metrics-stem-v metrics)))))))
    (when (font-descriptor-metrics-x-height-set-p metrics)
      (setf entries (append entries (list (cons "XHeight" (pdf-int (font-descriptor-metrics-x-height metrics)))))))
    (when (and fontfile-key fontfile-objnum)
      (setf entries (append entries (list (cons fontfile-key (pdf-ref fontfile-objnum 0))))))
    (when cidset-objnum
      (setf entries (append entries (list (cons "CIDSet" (pdf-ref cidset-objnum 0))))))
    (make-pdf-dict entries)))

(defstruct cid-glyph-entry
  (cid 0 :type u16)
  (width 0 :type integer)
  (tounicode nil :type (or null string))
  (char-code 0 :type integer))

(defstruct cid-font-spec
  (font-bytes nil :type (or null octet-vector))
  (font-path nil :type (or null string pathname))
  (format :opentype :type keyword)
  (ps-name "" :type string)
  (subset-p t :type boolean)
  (subset-tag nil :type (or null string))
  (ttc-index 0 :type fixnum)
  (font-size 655360 :type integer)
  (units-per-em 1000 :type fixnum)
  (tounicode-p t :type boolean)
  (used-glyphs nil :type list)
  (flags 4 :type fixnum)
  (cid-registry "Adobe" :type string)
  (cid-ordering "Identity" :type string)
  (cid-supplement 0 :type fixnum)
  (vertical-p nil :type boolean)
  (omit-cidset-p nil :type boolean)
  (char-h-height 0 :type integer)
  (char-cap-h-height 0 :type integer)
  (char-y-depth 0 :type integer)
  (char-dot-width 0 :type integer)
  (x-height 0 :type integer)
  (quad 655360 :type integer)
  (used-tags nil :type (or null hash-table)))

(defstruct embedded-cid-font
  (type0-objnum 0 :type fixnum)
  (cidfont-objnum 0 :type fixnum)
  (descriptor-objnum 0 :type fixnum)
  (widths-objnum 0 :type fixnum)
  (fontfile-objnum 0 :type fixnum)
  (cidset-objnum nil :type (or null fixnum))
  (tounicode-objnum 0 :type fixnum)
  (subset-tag nil :type (or null string))
  (font-bytes (make-octet-vector 0) :type octet-vector)
  (cidset-bytes nil :type (or null octet-vector))
  (tounicode-bytes (make-octet-vector 0) :type octet-vector))

(defun embed-cid-sfnt-font (writer spec &key type0-objnum)
  "Embed a CID-keyed TrueType or OpenType CFF font into PDF-WRITER identically to LuaTeX."
  (declare (type cid-font-spec spec))
  (let* ((raw-bytes (or (cid-font-spec-font-bytes spec)
                        (and (cid-font-spec-font-path spec)
                             (read-file-octets (cid-font-spec-font-path spec)))
                        (error 'sfnt-error :message "No font-bytes or font-path provided")))
         (format (cid-font-spec-format spec))
         (ps-name (cid-font-spec-ps-name spec))
         (subset-p (cid-font-spec-subset-p spec))
         (font-size (cid-font-spec-font-size spec))
         (upem (cid-font-spec-units-per-em spec))
         (t0-num (or type0-objnum (pdf-new-objnum writer)))
         (by-cid (make-hash-table :test #'eql))
         (id-wd-pairs nil)
         (tounicode-entries nil)
         (used-cids nil))
    (dolist (g (cid-font-spec-used-glyphs spec))
      (let ((cid (cid-glyph-entry-cid g)))
        (unless (gethash cid by-cid)
          (setf (gethash cid by-cid) t)
          (let ((wd (divide-scaled-n (cid-glyph-entry-width g) font-size 10000.0d0)))
            (push (cons cid wd) id-wd-pairs)
            (push cid used-cids)
            (if (cid-font-spec-tounicode-p spec)
                (when (cid-glyph-entry-tounicode g)
                  (push (cons cid (cid-glyph-entry-tounicode g)) tounicode-entries))
                (push (cons cid (cid-glyph-entry-char-code g)) tounicode-entries))))))
    (let* ((subset-tag (when subset-p
                         (or (cid-font-spec-subset-tag spec)
                             (make-cid-subset-tag id-wd-pairs ps-name
                                                  :used-tags (cid-font-spec-used-tags spec)))))
           (widths-arr (build-cid-widths-array id-wd-pairs :format format :units-per-em upem))
           (widths-num (pdf-ref-num (pdf-write-indirect-object writer widths-arr)))
           (fd-num (pdf-new-objnum writer))
           (metrics (preset-font-metrics
                     :font-size font-size
                     :char-h-height (cid-font-spec-char-h-height spec)
                     :char-cap-h-height (cid-font-spec-char-cap-h-height spec)
                     :char-y-depth (cid-font-spec-char-y-depth spec)
                     :char-dot-width (cid-font-spec-char-dot-width spec)
                     :x-height (cid-font-spec-x-height spec)
                     :quad (cid-font-spec-quad spec)))
           (embedded-bytes nil)
           (cidset-bytes nil)
           (effective-format format))
      ;; Auto-detect TrueType vs CFF outlines when :opentype is given for a TTF-outlined OTF
      (when (and (eq effective-format :opentype)
                 (>= (length raw-bytes) 4)
                 (/= (be-u32 raw-bytes 0) +sfnt-postscript+)
                 (/= (be-u32 raw-bytes 0) +sfnt-ttc+))
        (setf effective-format :truetype))
      (ecase effective-format
        (:truetype
         (multiple-value-bind (res cs sv)
             (subset-truetype-cid raw-bytes used-cids
                                  :subset-p subset-p
                                  :ttc-index (cid-font-spec-ttc-index spec))
           (if (eq res :cff-in-ttc)
               (progn
                 (setf effective-format :opentype)
                 (multiple-value-bind (cff-b ccs smetrics)
                     (subset-cff-from-sfnt raw-bytes used-cids ps-name (or subset-tag "")
                                           :subset-p subset-p
                                           :ttc-index (cid-font-spec-ttc-index spec))
                   (setf embedded-bytes cff-b
                         cidset-bytes ccs)
                   (apply-sfnt-metrics metrics smetrics)))
               (progn
                 (setf embedded-bytes res
                       cidset-bytes cs)
                 (when sv
                   (apply-sfnt-metrics metrics nil :stem-v sv))))))
        (:opentype
         (multiple-value-bind (cff-b ccs smetrics)
             (subset-cff-from-sfnt raw-bytes used-cids ps-name (or subset-tag "")
                                   :subset-p subset-p
                                   :ttc-index (cid-font-spec-ttc-index spec))
           (setf embedded-bytes cff-b
                 cidset-bytes ccs)
           (apply-sfnt-metrics metrics smetrics))))
      (let* ((emit-cidset-p (and subset-p
                                 cidset-bytes
                                 (not (cid-font-spec-omit-cidset-p spec))
                                 (= (pdf-writer-major-version writer) 1)))
             (cidset-num (when emit-cidset-p
                           (pdf-ref-num (pdf-write-stream-object writer (pdf-stream (make-pdf-dict nil) cidset-bytes)))))
             (ff-dict (if (eq effective-format :opentype)
                          (make-pdf-dict (list (cons "Subtype" (pdf-name "CIDFontType0C"))))
                          (make-pdf-dict nil)))
             (ff-num (pdf-ref-num (pdf-write-stream-object writer (pdf-stream ff-dict embedded-bytes))))
             (ff-key (if (eq effective-format :opentype) "FontFile3" "FontFile2"))
             (fd-dict (build-font-descriptor-dict ps-name metrics
                                                  :subset-tag subset-tag
                                                  :flags (cid-font-spec-flags spec)
                                                  :fontfile-key ff-key
                                                  :fontfile-objnum ff-num
                                                  :cidset-objnum cidset-num)))
        (pdf-write-indirect-object writer fd-dict :objnum fd-num)
        (let* ((tu-bytes (generate-cid-tounicode-cmap (nreverse tounicode-entries)
                                                      :font-name ps-name
                                                      :subset-tag subset-tag))
               (tu-num (pdf-ref-num (pdf-write-stream-object writer (pdf-stream (make-pdf-dict nil) tu-bytes))))
               (base-font (if subset-tag
                              (format nil "~A+~A" subset-tag ps-name)
                              ps-name))
               (cidfont-num (pdf-new-objnum writer))
               (type0-dict
                 (make-pdf-dict
                  (list (cons "Type" (pdf-name "Font"))
                        (cons "Subtype" (pdf-name "Type0"))
                        (cons "Encoding" (pdf-name (if (cid-font-spec-vertical-p spec)
                                                       "Identity-V" "Identity-H")))
                        (cons "BaseFont" (pdf-name base-font))
                        (cons "DescendantFonts" (pdf-array (pdf-ref cidfont-num 0)))
                        (cons "ToUnicode" (pdf-ref tu-num 0)))))
               (cid-sys-info
                 (make-pdf-dict
                  (list (cons "Registry" (pdf-string (cid-font-spec-cid-registry spec)))
                        (cons "Ordering" (pdf-string (cid-font-spec-cid-ordering spec)))
                        (cons "Supplement" (pdf-int (cid-font-spec-cid-supplement spec))))))
               (cidfont-entries
                 (append
                  (list (cons "Type" (pdf-name "Font"))
                        (cons "Subtype" (pdf-name (if (eq effective-format :opentype)
                                                      "CIDFontType0" "CIDFontType2"))))
                  (when (eq effective-format :truetype)
                    (list (cons "CIDToGIDMap" (pdf-name "Identity"))))
                  (list (cons "BaseFont" (pdf-name base-font))
                        (cons "FontDescriptor" (pdf-ref fd-num 0))
                        (cons "W" (pdf-ref widths-num 0))
                        (cons "CIDSystemInfo" cid-sys-info)))))
          (pdf-write-indirect-object writer type0-dict :objnum t0-num)
          (pdf-write-indirect-object writer (make-pdf-dict cidfont-entries) :objnum cidfont-num)
          (make-embedded-cid-font
           :type0-objnum t0-num
           :cidfont-objnum cidfont-num
           :descriptor-objnum fd-num
           :widths-objnum widths-num
           :fontfile-objnum ff-num
           :cidset-objnum cidset-num
           :tounicode-objnum tu-num
           :subset-tag subset-tag
           :font-bytes embedded-bytes
           :cidset-bytes cidset-bytes
           :tounicode-bytes tu-bytes))))))
