(in-package :lisptex.pdffont-t1)

(defparameter +metric-keys+
  '((:ascent "Ascent" "Ascender")
      (:cap-height "CapHeight" "CapHeight")
      (:descent "Descent" "Descender")
      (:italic-angle "ItalicAngle" "ItalicAngle")
      (:stem-v "StemV" "StdVW")
    (:x-height "XHeight" "XHeight")))

(defstruct (descriptor (:constructor %make-descriptor))
  "GLYPHS holds glyph names, CODES the character codes to look up in the font's own
encoding, and CIDS maps glyph ids to widths for wide fonts."
  (font-name "" :type string)
  (map-entry nil :type map-entry)
  (subset-tag nil :type (or null string))
  (embedded-p nil :type boolean)
  (all-glyphs-p nil :type boolean)
  (metrics (make-hash-table) :type hash-table)
  (glyphs (make-name-set) :type hash-table)
  (codes (make-hash-table) :type hash-table)
  (cids (make-hash-table) :type hash-table)
  (builtin-names nil :type (or null simple-vector)))

(defun make-descriptor (map-entry &key full-name all-glyphs)
  (%make-descriptor :map-entry map-entry
                    :all-glyphs-p all-glyphs
                    :font-name (or (map-entry-ps-name map-entry)
                                   full-name
                                   (map-entry-tfm-name map-entry)
                                   "")))

(defun descriptor-metric (descriptor key)
  (values (gethash key (descriptor-metrics descriptor) 0)))

(defun (setf descriptor-metric) (value descriptor key)
  (setf (gethash key (descriptor-metrics descriptor)) value))

(defun divide-scaled (s m digits)
  "S/M rounded to DIGITS decimals and returned as an integer count of the last decimal."
  (declare (type (signed-byte 32) s m) (type (integer 0 9) digits))
  (when (zerop m) (fail "arithmetic" "divided by zero"))
  (when (>= (abs m) (floor (1- (ash 1 31)) 10)) (fail "arithmetic" "number too big"))
  (multiple-value-bind (quotient remainder) (floor (* (abs s) (expt 10 digits)) (abs m))
    (when (>= (* 2 remainder) (abs m)) (incf quotient))
    (if (eq (minusp s) (minusp m)) quotient (- quotient))))

(defun preset-metrics (descriptor size &key (h-height 0) (cap-h-height 0) (y-depth 0)
                                         (period-width 0) (x-height 0) (quad 0))
  "Fallback metrics from the TeX font: the heights of h and H, the depth of y, the width of
the period, and the x-height and quad parameters, all in scaled points at SIZE."
  (flet ((per-mille (value) (divide-scaled value size 3)))
    (let ((ascent (per-mille h-height))
          (cap-height (per-mille cap-h-height))
          (descent (min 0 (- (per-mille y-depth)))))
      (loop for (key value)
              on (list :italic-angle 0
                       :ascent ascent
                       :cap-height cap-height
                       :descent descent
                       :stem-v (per-mille (truncate period-width 3))
                       :x-height (per-mille x-height)
                       :left 0
                       :bottom descent
                       :right (per-mille quad)
                       :top (max cap-height ascent))
            by #'cddr
            do (setf (descriptor-metric descriptor key) value))))
  descriptor)

(defun fix-metrics (descriptor)
  (flet ((order (low high)
           (let ((a (descriptor-metric descriptor low))
                 (b (descriptor-metric descriptor high)))
             (setf (descriptor-metric descriptor low) (min a b)
                   (descriptor-metric descriptor high) (if (= a b) (1+ a) (max a b)))))
         (default (key source)
           (unless (nth-value 1 (gethash key (descriptor-metrics descriptor)))
             (setf (descriptor-metric descriptor key) (descriptor-metric descriptor source)))))
    (order :left :right)
    (order :bottom :top)
    (default :ascent :top)
    (default :descent :bottom)
    (default :cap-height :top)))

(defun mark-encoded-glyphs (descriptor encoding codes)
  "Mark the glyphs ENCODING assigns to CODES, as mark_reenc_glyphs does."
  (when (map-entry-subsetted-p (descriptor-map-entry descriptor))
    (dolist (code codes)
      (let ((name (svref (encoding-glyph-names encoding) code)))
        (unless (string= name +notdef+)
          (setf (gethash name (descriptor-glyphs descriptor)) t)))))
  descriptor)

(defun mark-builtin-codes (descriptor codes)
  "Mark CODES for lookup in the font's own encoding once the font file is read."
  (dolist (code codes descriptor)
    (setf (gethash code (descriptor-codes descriptor)) t)))

(defun mark-cids (descriptor cids)
  "Mark glyphs of a wide font; CIDS is an alist from glyph id to width in 1/10000 em."
  (loop for (id . width) in cids
        unless (gethash id (descriptor-cids descriptor))
          do (setf (gethash id (descriptor-cids descriptor)) width))
  descriptor)

(defun glyph-list (descriptor)
  (sorted-keys (descriptor-glyphs descriptor) #'string<))

(defun cid-list (descriptor)
  (sorted-keys (descriptor-cids descriptor) #'<))

(defun make-tag-registry () (make-name-set))

(defun digest-tag (digest)
  (let ((sum (reduce #'+ digest :end 13))
        (tag (make-string 6)))
    (dotimes (i 6 tag)
      (when (plusp i)
        (setf sum (+ (- sum (aref digest (1- i))) (aref digest (mod (+ i 12) 16)))))
      (setf (char tag i) (code-char (+ 65 (mod sum 26)))))))

(defun tag-seed (descriptor)
  (if (map-entry-cid-keyed-p (descriptor-map-entry descriptor))
      (format nil "~{~5,'0d~5,'0d ~}"
              (loop for id in (cid-list descriptor)
                    collect id
                    collect (ldb (byte 32 0) (gethash id (descriptor-cids descriptor)))))
      (format nil "~{~a ~}" (glyph-list descriptor))))

(defun make-subset-tag (descriptor registry)
  "Give DESCRIPTOR a tag unused in REGISTRY, unless it already has one."
  (or (descriptor-subset-tag descriptor)
      (loop with seed = (text-octets (concatenate 'string (tag-seed descriptor)
                                                  (descriptor-font-name descriptor)))
            for attempt from 0 below 100
            for tag = (digest-tag (pdf:md5-octets
                                   (concatenate 'octets seed (list attempt 0 0 0))))
            unless (gethash tag registry)
              do (setf (gethash tag registry) t)
                 (return (setf (descriptor-subset-tag descriptor) tag))
            finally (fail "fonts" "no unused subset tag for '~a'"
                          (descriptor-font-name descriptor)))))

(defun descriptor-base-font (descriptor)
  (format nil "~@[~a+~]~a" (descriptor-subset-tag descriptor) (descriptor-font-name descriptor)))

(defun standard-font-flags (index)
  (cond ((member index '(8 13)) 4)
        (t (logior 32
                   (cond ((< index 4) 3) ((< index 8) 0) (t 2))
                   (if (member index '(2 3 6 7 11 12)) 64 0)
                   (if (member index '(1 3 5 7 10 12)) (ash 1 18) 0)))))

(defun descriptor-flags (descriptor)
  (let ((entry (descriptor-map-entry descriptor)))
    (cond ((map-entry-flags entry))
          ((descriptor-embedded-p descriptor) 4)
          (t
           (let ((flags (if (map-entry-standard-p entry)
                            (standard-font-flags (standard-font-index (map-entry-ps-name entry)))
                            #x22)))
             (complain "map file"
                       "No flags specified for non-embedded font '~a' (~a), I'm using ~d, fix your map entry"
                       (or (map-entry-ps-name entry) "No name given")
                       (map-entry-tfm-name entry) flags)
             flags)))))

(defun charset-string (descriptor)
  (pdf:pdf-string (text-octets (format nil "~{ /~a~}" (glyph-list descriptor)))))

(defun descriptor-dict (descriptor &key font-file omit-charset (major-version 1))
  "The /FontDescriptor dictionary; FONT-FILE is the reference to the embedded program."
  (fix-metrics descriptor)
  (let* ((entry (descriptor-map-entry descriptor))
         (embedded (descriptor-embedded-p descriptor))
         (dict (pdf:pdf-dict
                "Type" (pdf:pdf-name "FontDescriptor")
                "FontName" (pdf:pdf-name (descriptor-base-font descriptor))
                "Flags" (pdf:pdf-int (descriptor-flags descriptor))
                "FontBBox" (pdf:make-pdf-array
                            (loop for key in '(:left :bottom :right :top)
                                  collect (pdf:pdf-int (descriptor-metric descriptor key)))))))
    (loop for (key name) in +metric-keys+
          for (value set) = (multiple-value-list (gethash key (descriptor-metrics descriptor)))
          when set do (pdf:pdf-dict-set dict name (pdf:pdf-int value)))
    (when embedded
      (when (and (map-entry-subsetted-p entry)
                 (eq (map-entry-format entry) :type1)
                 (not (map-entry-cid-keyed-p entry))
                 (not omit-charset)
                 (= major-version 1))
        (pdf:pdf-dict-set dict "CharSet" (charset-string descriptor)))
      (when font-file (pdf:pdf-dict-set dict
                                           (ecase (map-entry-format entry)
                                             (:type1 "FontFile")
                                             (:truetype "FontFile2")
                                             (:opentype "FontFile3"))
                                           font-file)))
    dict))
