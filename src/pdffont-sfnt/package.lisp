(defpackage #:lisptex.pdffont-sfnt
  (:use #:cl)
  (:import-from #:lisptex.pdfobj
                #:md5-octets
                #:pdf-int
                #:pdf-real
                #:pdf-name
                #:pdf-string
                #:pdf-array
                #:make-pdf-array
                #:pdf-dict
                #:make-pdf-dict
                #:pdf-dict-set
                #:pdf-stream
                #:pdf-ref
                #:pdf-ref-num
                #:pdf-new-objnum
                #:pdf-write-indirect-object
                #:pdf-write-stream-object
                #:pdf-writer-major-version)
  (:export
   #:sfnt-error
   #:sfnt-parse-error #:sfnt-missing-table
   #:cff-error
   #:tounicode-error

   #:octet
   #:octet-vector
   #:make-octet-vector
   #:read-file-octets

   #:read-simple-truetype #:subset-simple-truetype #:copy-simple-truetype #:read-simple-opentype
   #:simple-file-metrics #:simple-file-name
   #:+sfnt-truetype+
   #:+sfnt-mac-true+
   #:+sfnt-postscript+
   #:+sfnt-ttc+
   #:sfnt-table
   #:sfnt-table-tag
   #:sfnt-table-checksum
   #:sfnt-table-offset
   #:sfnt-table-length
   #:sfnt-table-data
   #:sfnt-table-required-p
   #:sfnt-font
   #:sfnt-font-type
   #:sfnt-font-version
   #:sfnt-font-tables
   #:sfnt-font-buffer
   #:sfnt-open
   #:ttc-count
   #:ttc-read-offset
   #:sfnt-read-table-directory
   #:sfnt-find-table
   #:sfnt-find-table-pos
   #:sfnt-find-table-len
   #:sfnt-table-bytes
   #:sfnt-set-table
   #:sfnt-require-table
   #:sfnt-calc-checksum
   #:sfnt-calc-head-checksum-adjustment
   #:sfnt-serialize
   #:sfnt-build-from-tables

   #:tt-head
   #:make-tt-head
   #:tt-head-version
   #:tt-head-font-revision
   #:tt-head-checksum-adjustment
   #:tt-head-magic-number
   #:tt-head-flags
   #:tt-head-units-per-em
   #:tt-head-created
   #:tt-head-modified
   #:tt-head-x-min
   #:tt-head-y-min
   #:tt-head-x-max
   #:tt-head-y-max
   #:tt-head-mac-style
   #:tt-head-lowest-rec-ppem
   #:tt-head-font-direction-hint
   #:tt-head-index-to-loc-format
   #:tt-head-glyph-data-format
   #:tt-read-head
   #:tt-pack-head

   #:tt-hhea
   #:make-tt-hhea
   #:tt-hhea-version
   #:tt-hhea-ascender
   #:tt-hhea-descender
   #:tt-hhea-line-gap
   #:tt-hhea-advance-width-max
   #:tt-hhea-min-left-side-bearing
   #:tt-hhea-min-right-side-bearing
   #:tt-hhea-x-max-extent
   #:tt-hhea-caret-slope-rise
   #:tt-hhea-caret-slope-run
   #:tt-hhea-reserved
   #:tt-hhea-metric-data-format
   #:tt-hhea-number-of-hmetrics
   #:tt-read-hhea
   #:tt-pack-hhea

   #:tt-vhea
   #:make-tt-vhea
   #:tt-vhea-version
   #:tt-vhea-vert-typo-ascender
   #:tt-vhea-vert-typo-descender
   #:tt-vhea-vert-typo-line-gap
   #:tt-vhea-advance-height-max
   #:tt-vhea-min-top-side-bearing
   #:tt-vhea-min-bottom-side-bearing
   #:tt-vhea-y-max-extent
   #:tt-vhea-caret-slope-rise
   #:tt-vhea-caret-slope-run
   #:tt-vhea-caret-offset
   #:tt-vhea-reserved
   #:tt-vhea-num-of-long-ver-metrics
   #:tt-read-vhea
   #:tt-pack-vhea

   #:tt-maxp
   #:make-tt-maxp
   #:tt-maxp-version
   #:tt-maxp-num-glyphs
   #:tt-maxp-max-points
   #:tt-maxp-max-contours
   #:tt-maxp-max-component-points
   #:tt-maxp-max-component-contours
   #:tt-maxp-max-zones
   #:tt-maxp-max-twilight-points
   #:tt-maxp-max-storage
   #:tt-maxp-max-function-defs
   #:tt-maxp-max-instruction-defs
   #:tt-maxp-max-stack-elements
   #:tt-maxp-max-size-of-instructions
   #:tt-maxp-max-component-elements
   #:tt-maxp-max-component-depth
   #:tt-read-maxp
   #:tt-pack-maxp

   #:tt-os2
   #:tt-os2-version
   #:tt-os2-us-weight-class
   #:tt-os2-s-typo-ascender
   #:tt-os2-s-typo-descender
   #:tt-os2-sx-height
   #:tt-os2-s-cap-height
   #:tt-read-os2

   #:tt-post
   #:tt-post-format
   #:tt-post-italic-angle
   #:tt-post-italic-angle-int
   #:tt-post-glyph-names
   #:tt-read-post

   #:tt-pclt
   #:tt-pclt-x-height
   #:tt-pclt-cap-height
   #:tt-read-pclt

   #:tt-vorg
   #:tt-vorg-default-vert-origin-y
   #:tt-vorg-metrics
   #:tt-read-vorg

   #:tt-long-metric
   #:make-tt-long-metric
   #:tt-long-metric-advance
   #:tt-long-metric-side-bearing
   #:tt-read-long-metrics
   #:tt-read-loca
   #:tt-get-name
   #:tt-get-ps-fontname
   #:tt-read-cmap-format4
   #:ttf-funit

   #:+arg-1-and-2-are-words+
   #:+args-are-xy-values+
   #:+round-xy-to-grid+
   #:+we-have-a-scale+
   #:+more-components+
   #:+we-have-an-x-and-y-scale+
   #:+we-have-a-two-by-two+
   #:+we-have-instructions+
   #:+use-my-metrics+
   #:tt-glyph-desc
   #:tt-glyph-desc-gid
   #:tt-glyph-desc-ogid
   #:tt-glyph-desc-advw
   #:tt-glyph-desc-lsb
   #:tt-glyph-desc-llx
   #:tt-glyph-desc-lly
   #:tt-glyph-desc-urx
   #:tt-glyph-desc-ury
   #:tt-glyphs
   #:tt-glyphs-num-glyphs
   #:tt-glyphs-last-gid
   #:tt-glyphs-emsize
   #:tt-glyphs-dw
   #:tt-glyphs-gd
   #:tt-build-init
   #:tt-add-glyph
   #:tt-find-glyph
   #:tt-get-index
   #:tt-build-tables
   #:subset-truetype-cid
   #:subset-truetype-simple

   #:+cff-stdstr+
   #:cff-index
   #:cff-index-count
   #:cff-index-offsize
   #:cff-index-offsets
   #:cff-index-data
   #:cff-new-index
   #:cff-index-size
   #:cff-pack-index
   #:cff-read-index
   #:cff-read-index-header
   #:cff-index-entry-bytes
   #:cff-dict
   #:cff-dict-entries
   #:cff-dict-entry
   #:cff-dict-entry-id
   #:cff-dict-entry-key
   #:cff-dict-entry-values
   #:cff-new-dict
   #:cff-dict-known
   #:cff-dict-get
   #:cff-dict-set
   #:cff-dict-add
   #:cff-dict-remove
   #:cff-dict-unpack
   #:cff-dict-pack
   #:cff-charsets
   #:cff-charsets-format
   #:cff-charsets-entries
   #:cff-read-charsets
   #:cff-pack-charsets
   #:cff-charset-gid-to-sid
   #:cff-fdselect
   #:cff-fdselect-format
   #:cff-fdselect-entries
   #:cff-read-fdselect
   #:cff-pack-fdselect
   #:cff-fdselect-lookup
   #:cff-font
   #:cff-font-p
   #:cff-font-major
   #:cff-font-minor
   #:cff-font-fontname
   #:cff-font-topdict
   #:cff-font-string
   #:cff-font-gsubr
   #:cff-font-charsets
   #:cff-font-fdselect
   #:cff-font-cstrings
   #:cff-font-fdarray
   #:cff-font-private
   #:cff-font-subrs
   #:cff-font-num-glyphs
   #:cff-font-num-fds
   #:cff-is-cidfont-p
   #:read-cff
   #:cff-get-string
   #:cff-get-sid
   #:cff-add-string
   #:cff-update-string
   #:cff-read-fdarray
   #:cff-read-private
   #:cff-read-subrs
   #:cs-copy-charstring
   #:subset-cff
   #:subset-cid-cff
   #:subset-cff-from-sfnt

   #:utf16be-hex
   #:parse-glyph-unicode
   #:generate-cid-tounicode-cmap
   #:generate-simple-tounicode-cmap

   #:divide-scaled
   #:divide-scaled-n
   #:make-cid-subset-tag
   #:make-simple-subset-tag
   #:font-descriptor-metrics
   #:make-font-descriptor-metrics
   #:font-descriptor-metrics-ascent
   #:font-descriptor-metrics-cap-height
   #:font-descriptor-metrics-descent
   #:font-descriptor-metrics-italic-angle
   #:font-descriptor-metrics-stem-v
   #:font-descriptor-metrics-x-height
   #:font-descriptor-metrics-bbox-llx
   #:font-descriptor-metrics-bbox-lly
   #:font-descriptor-metrics-bbox-urx
   #:font-descriptor-metrics-bbox-ury
   #:preset-font-metrics
   #:apply-sfnt-metrics
   #:fix-font-metrics
   #:format-cid-charwidth
   #:build-cid-widths-array
   #:build-cidset-octets
   #:build-font-descriptor-dict
   #:cid-glyph-entry
   #:make-cid-glyph-entry
   #:cid-glyph-entry-cid
   #:cid-glyph-entry-width
   #:cid-glyph-entry-tounicode
   #:cid-glyph-entry-char-code
   #:cid-font-spec
   #:make-cid-font-spec
   #:embedded-cid-font
   #:embedded-cid-font-type0-objnum
   #:embedded-cid-font-cidfont-objnum
   #:embedded-cid-font-descriptor-objnum
   #:embedded-cid-font-widths-objnum
   #:embedded-cid-font-fontfile-objnum
   #:embedded-cid-font-cidset-objnum
   #:embedded-cid-font-tounicode-objnum
   #:embedded-cid-font-subset-tag
   #:embedded-cid-font-font-bytes
   #:embedded-cid-font-cidset-bytes
   #:embedded-cid-font-tounicode-bytes
   #:embed-cid-sfnt-font))

(in-package #:lisptex.pdffont-sfnt)

(deftype octet () '(unsigned-byte 8))
(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype u16 () '(unsigned-byte 16))
(deftype s16 () '(signed-byte 16))
(deftype u32 () '(unsigned-byte 32))
(deftype s32 () '(signed-byte 32))

(define-condition sfnt-error (error)
  ((message :initarg :message :reader sfnt-error-message :initform "SFNT error"))
  (:report (lambda (c s) (write-string (sfnt-error-message c) s))))

(define-condition sfnt-parse-error (sfnt-error) ())
(define-condition sfnt-missing-table (sfnt-parse-error) ()
  (:documentation "sfnt_locate_table found no such table; LuaTeX reports it under `ttf'."))
(define-condition cff-error (sfnt-error) ())
(define-condition tounicode-error (sfnt-error) ())

(declaim (inline make-octet-vector u16->s16 u32->s32
                 be-u16 be-s16 be-u32 be-s32
                 put-be-u16 put-be-s16 put-be-u32 put-be-s32
                 u32-add))

(defun make-octet-vector (size &optional (initial-element 0))
  (declare (type fixnum size) (type octet initial-element))
  (make-array size :element-type 'octet :initial-element initial-element))

(defun read-file-octets (path)
  (with-open-file (in path :direction :input :element-type 'octet)
    (let ((buf (make-octet-vector (file-length in))))
      (read-sequence buf in)
      buf)))

(defun u16->s16 (v)
  (declare (type u16 v))
  (if (>= v #x8000) (- v #x10000) v))

(defun u32->s32 (v)
  (declare (type u32 v))
  (if (>= v #x80000000) (- v #x100000000) v))

(defun u32-add (a b)
  (declare (type u32 a b))
  (logand (+ a b) #xFFFFFFFF))

(defun be-u16 (buf pos)
  (declare (type octet-vector buf) (type fixnum pos))
  (logior (ash (aref buf pos) 8)
          (aref buf (1+ pos))))

(defun be-s16 (buf pos)
  (declare (type octet-vector buf) (type fixnum pos))
  (u16->s16 (be-u16 buf pos)))

(defun be-u32 (buf pos)
  (declare (type octet-vector buf) (type fixnum pos))
  (logior (ash (aref buf pos) 24)
          (ash (aref buf (+ pos 1)) 16)
          (ash (aref buf (+ pos 2)) 8)
          (aref buf (+ pos 3))))

(defun be-s32 (buf pos)
  (declare (type octet-vector buf) (type fixnum pos))
  (u32->s32 (be-u32 buf pos)))

(defun put-be-u16 (buf pos val)
  (declare (type octet-vector buf) (type fixnum pos) (type integer val))
  (let ((v (logand val #xFFFF)))
    (setf (aref buf pos) (ldb (byte 8 8) v)
          (aref buf (+ pos 1)) (ldb (byte 8 0) v))
    (+ pos 2)))

(defun put-be-s16 (buf pos val)
  (declare (type octet-vector buf) (type fixnum pos) (type integer val))
  (put-be-u16 buf pos (logand val #xFFFF)))

(defun put-be-u32 (buf pos val)
  (declare (type octet-vector buf) (type fixnum pos) (type integer val))
  (let ((v (logand val #xFFFFFFFF)))
    (setf (aref buf pos) (ldb (byte 8 24) v)
          (aref buf (+ pos 1)) (ldb (byte 8 16) v)
          (aref buf (+ pos 2)) (ldb (byte 8 8) v)
          (aref buf (+ pos 3)) (ldb (byte 8 0) v))
    (+ pos 4)))

(defun put-be-s32 (buf pos val)
  (declare (type octet-vector buf) (type fixnum pos) (type integer val))
  (put-be-u32 buf pos (logand val #xFFFFFFFF)))

(defstruct (octet-buf (:constructor %make-octet-buf))
  (data (make-octet-vector 256) :type octet-vector)
  (length 0 :type fixnum))

(defun make-octet-buf (&optional (capacity 256))
  (declare (type fixnum capacity))
  (%make-octet-buf :data (make-octet-vector (max 16 capacity)) :length 0))

(defun buf-ensure (buf extra)
  (declare (type octet-buf buf) (type fixnum extra))
  (let* ((len (octet-buf-length buf))
         (need (+ len extra))
         (data (octet-buf-data buf))
         (cap (length data)))
    (when (> need cap)
      (let* ((new-cap (max need (* 2 cap)))
             (new-data (make-octet-vector new-cap)))
        (replace new-data data :end1 len :end2 len)
        (setf (octet-buf-data buf) new-data)))))

(defun buf-push-byte (buf b)
  (declare (type octet-buf buf) (type integer b))
  (buf-ensure buf 1)
  (let ((pos (octet-buf-length buf)))
    (setf (aref (octet-buf-data buf) pos) (logand b #xFF)
          (octet-buf-length buf) (1+ pos))))

(defun buf-push-u16 (buf v)
  (declare (type octet-buf buf) (type integer v))
  (buf-ensure buf 2)
  (let ((pos (octet-buf-length buf)))
    (put-be-u16 (octet-buf-data buf) pos v)
    (setf (octet-buf-length buf) (+ pos 2))))

(defun buf-push-s16 (buf v)
  (declare (type octet-buf buf) (type integer v))
  (buf-push-u16 buf (logand v #xFFFF)))

(defun buf-push-u32 (buf v)
  (declare (type octet-buf buf) (type integer v))
  (buf-ensure buf 4)
  (let ((pos (octet-buf-length buf)))
    (put-be-u32 (octet-buf-data buf) pos v)
    (setf (octet-buf-length buf) (+ pos 4))))

(defun buf-push-bytes (buf vec &optional (start 0) (end (length vec)))
  (declare (type octet-buf buf) (type octet-vector vec) (type fixnum start end))
  (let ((count (- end start)))
    (when (> count 0)
      (buf-ensure buf count)
      (let ((pos (octet-buf-length buf)))
        (replace (octet-buf-data buf) vec :start1 pos :start2 start :end2 end)
        (setf (octet-buf-length buf) (+ pos count))))))

(defun buf-push-ascii (buf string)
  (declare (type octet-buf buf) (type string string))
  (let ((len (length string)))
    (buf-ensure buf len)
    (let ((data (octet-buf-data buf))
          (pos (octet-buf-length buf)))
      (dotimes (i len)
        (setf (aref data (+ pos i)) (logand (char-code (char string i)) #xFF)))
      (setf (octet-buf-length buf) (+ pos len)))))

(defun buf-push-zeros (buf count)
  (declare (type octet-buf buf) (type fixnum count))
  (when (> count 0)
    (buf-ensure buf count)
    (let ((data (octet-buf-data buf))
          (pos (octet-buf-length buf)))
      (dotimes (i count)
        (setf (aref data (+ pos i)) 0))
      (setf (octet-buf-length buf) (+ pos count)))))

(defun buf-to-octets (buf)
  (declare (type octet-buf buf))
  (let* ((len (octet-buf-length buf))
         (out (make-octet-vector len)))
    (replace out (octet-buf-data buf) :end1 len :end2 len)
    out))

(defun ascii-string-to-octets (string)
  (declare (type string string))
  (let* ((len (length string))
         (out (make-octet-vector len)))
    (dotimes (i len out)
      (setf (aref out i) (logand (char-code (char string i)) #xFF)))))

(defun octets-to-ascii-string (vec &optional (start 0) (end (length vec)))
  (declare (type octet-vector vec) (type fixnum start end))
  (let* ((len (- end start))
         (s (make-string len)))
    (dotimes (i len s)
      (setf (char s i) (code-char (aref vec (+ start i)))))))
