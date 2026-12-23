(in-package #:lisptex.pdffont-sfnt.tests)

(defun list->octets (bytes)
  (let ((vec (make-octet-vector (length bytes))))
    (loop for b in bytes
          for i from 0
          do (setf (aref vec i) b))
    vec))

(def-generator sfnt-tag-gen ()
  (generator
   (map (lambda (c0 c1 c2 c3)
          (coerce (list (code-char c0) (code-char c1) (code-char c2) (code-char c3)) 'string))
        (integer 65 90)
        (integer 65 90)
        (integer 65 90)
        (integer 65 90))))

(def-generator sfnt-table-spec-gen ()
  (generator
   (tuple (sfnt-tag-gen)
          (map #'list->octets (list (integer 0 255) :min-length 1 :max-length 64)))))

(def-generator sfnt-dir-spec-gen ()
  (generator
   (list (sfnt-table-spec-gen) :min-length 1 :max-length 8)))

(def-generator cff-index-entries-gen ()
  (generator
   (list (map #'list->octets (list (integer 0 255) :min-length 0 :max-length 32))
         :min-length 0 :max-length 12)))

(def-generator cff-int-gen ()
  (generator
   (or (integer -107 107)
       (integer 108 1131)
       (integer -1131 -108)
       (integer -32768 32767)
       (integer -1000000 1000000))))

(def-generator cff-real-gen ()
  (generator
   (map (lambda (sign mant exp)
          (* (if (zerop sign) 1.0d0 -1.0d0)
             (float mant 1.0d0)
             (expt 10.0d0 exp)))
        (integer 0 1)
        (integer 1 99999)
        (integer -5 2))))

(def-generator cff-charset-sids-gen ()
  (generator
   (list (integer 1 500) :min-length 1 :max-length 30)))

(def-generator cff-fdselect-fds-gen ()
  (generator
   (list (integer 0 5) :min-length 1 :max-length 40)))

(def-generator tounicode-cid-entry-gen ()
  (generator
   (tuple (integer 1 2000)
          (or (integer 32 126)
              (integer #x00A0 #x02FF)
              (integer #x2000 #x26FF)
              (integer #x10000 #x1F64F)))))

(def-generator tounicode-cid-map-gen ()
  (generator
   (list (tounicode-cid-entry-gen) :min-length 1 :max-length 40)))

(def-generator simple-glyph-spec-gen ()
  (generator
   (map (lambda (advw lsb x1 y1 x2 y2)
          (list :simple advw lsb
                (min x1 x2) (min y1 y2)
                (max x1 x2) (max y1 y2)))
        (integer 200 1000)
        (integer -100 200)
        (integer 0 400)
        (integer -200 200)
        (integer 401 900)
        (integer 201 800))))

(def-generator synthetic-ttf-spec-gen ()
  (generator
   (map (lambda (base-glyphs comp-specs used-indices)
          (list base-glyphs comp-specs used-indices))
        (list (simple-glyph-spec-gen) :min-length 4 :max-length 10)
        (list (tuple (integer 1 3) (integer 1 3) (integer 200 1000) (integer -50 100))
              :min-length 1 :max-length 5)
        (list (integer 1 14) :min-length 1 :max-length 8))))

(defun build-simple-glyf-record (llx lly urx ury)
  "Build a minimal valid 1-contour, 4-point TrueType simple glyph."
  (let* ((buf (make-octet-vector 34)))
    (setf (aref buf 0) 0 (aref buf 1) 1)
    (labels ((put16 (pos val)
               (let ((v (logand val #xFFFF)))
                 (setf (aref buf pos) (ldb (byte 8 8) v)
                       (aref buf (1+ pos)) (ldb (byte 8 0) v)))))
      (put16 2 llx)
      (put16 4 lly)
      (put16 6 urx)
      (put16 8 ury)
      (put16 10 3)
      (put16 12 0)
      (setf (aref buf 14) #x01
            (aref buf 15) #x01
            (aref buf 16) #x01
            (aref buf 17) #x01)
      (put16 18 llx)
      (put16 20 (- urx llx))
      (put16 22 0)
      (put16 24 (- llx urx))
      (put16 26 lly)
      (put16 28 0)
      (put16 30 (- ury lly))
      (put16 32 0))
    buf))

(defun build-composite-glyf-record (components &key (llx 0) (lly 0) (urx 600) (ury 700))
  "Build a valid TrueType composite glyph referencing COMPONENTS = ((gid dx dy) ...)."
  (let* ((n (length components))
         (len (+ 10 (* n 8)))
         (buf (make-octet-vector len))
         (pos 0))
    (labels ((put16 (val)
               (let ((v (logand val #xFFFF)))
                 (setf (aref buf pos) (ldb (byte 8 8) v)
                       (aref buf (1+ pos)) (ldb (byte 8 0) v))
                 (incf pos 2))))
      (put16 -1)
      (put16 llx)
      (put16 lly)
      (put16 urx)
      (put16 ury)
      (loop for (cgid dx dy) in components
            for idx from 0
            for flags = (logior +arg-1-and-2-are-words+
                                +args-are-xy-values+
                                (if (< idx (1- n)) +more-components+ 0))
            do (put16 flags)
               (put16 cgid)
               (put16 dx)
               (put16 dy)))
    buf))

(defun build-synthetic-ttf (glyph-entries &key (ps-name "SynthTest") (weight-class 400) (upem 1000))
  "Build a valid TrueType font octet-vector from GLYPH-ENTRIES = ((advw lsb glyf-bytes) ...)."
  (let* ((num-glyphs (length glyph-entries))
         (glyf-total 0)
         (offsets (make-array (1+ num-glyphs) :element-type '(unsigned-byte 32) :initial-element 0)))
    (loop for (nil nil gbytes) in glyph-entries
          for i from 0
          for gl = (length gbytes)
          for pad = (if (zerop (mod gl 4)) 0 (- 4 (mod gl 4)))
          do (setf (aref offsets i) glyf-total)
             (incf glyf-total (+ gl pad))
          finally (setf (aref offsets num-glyphs) glyf-total))
    (let* ((glyf (make-octet-vector glyf-total))
           (long-loca-p (>= glyf-total #x20000))
           (loca (make-octet-vector (* (1+ num-glyphs) (if long-loca-p 4 2))))
           (hmtx (make-octet-vector (* num-glyphs 4))))
      (loop for (advw lsb gbytes) in glyph-entries
            for i from 0
            for off = (aref offsets i)
            do (replace glyf gbytes :start1 off)
               (let ((hp (* i 4)))
                 (setf (aref hmtx hp) (ldb (byte 8 8) advw)
                       (aref hmtx (+ hp 1)) (ldb (byte 8 0) advw)
                       (aref hmtx (+ hp 2)) (ldb (byte 8 8) (logand lsb #xFFFF))
                       (aref hmtx (+ hp 3)) (ldb (byte 8 0) (logand lsb #xFFFF)))))
      (loop for i from 0 to num-glyphs
            for off = (aref offsets i)
            do (if long-loca-p
                   (let ((lp (* i 4)))
                     (setf (aref loca lp) (ldb (byte 8 24) off)
                           (aref loca (+ lp 1)) (ldb (byte 8 16) off)
                           (aref loca (+ lp 2)) (ldb (byte 8 8) off)
                           (aref loca (+ lp 3)) (ldb (byte 8 0) off)))
                   (let ((lp (* i 2))
                         (h (ash off -1)))
                     (setf (aref loca lp) (ldb (byte 8 8) h)
                           (aref loca (+ lp 1)) (ldb (byte 8 0) h)))))
      (let* ((head (tt-pack-head
                    (make-tt-head :version #x00010000
                                  :font-revision #x00010000
                                  :checksum-adjustment 0
                                  :magic-number #x5F0F3CF5
                                  :flags 0
                                  :units-per-em upem
                                  :x-min -100 :y-min -200 :x-max 1000 :y-max 800
                                  :lowest-rec-ppem 8
                                  :font-direction-hint 2
                                  :index-to-loc-format (if long-loca-p 1 0)
                                  :glyph-data-format 0)))
             (hhea (tt-pack-hhea
                    (make-tt-hhea :version #x00010000
                                  :ascender 800 :descender -200 :line-gap 0
                                  :advance-width-max 1000
                                  :caret-slope-rise 1
                                  :number-of-hmetrics num-glyphs)))
             (maxp (tt-pack-maxp
                    (make-tt-maxp :version #x00010000
                                  :num-glyphs num-glyphs
                                  :max-points 16 :max-contours 4
                                  :max-component-points 32 :max-component-contours 8
                                  :max-zones 2 :max-component-elements 4 :max-component-depth 4)))
             (os2 (let ((b (make-octet-vector 86)))
                    (setf (aref b 0) 0 (aref b 1) 1
                          (aref b 4) (ldb (byte 8 8) weight-class)
                          (aref b 5) (ldb (byte 8 0) weight-class)
                          (aref b 68) (ldb (byte 8 8) 800) (aref b 69) (ldb (byte 8 0) 800)
                          (aref b 70) (ldb (byte 8 8) (logand -200 #xFFFF))
                          (aref b 71) (ldb (byte 8 0) (logand -200 #xFFFF)))
                    b))
             (name (let* ((nlen (length ps-name))
                          (b (make-octet-vector (+ 6 12 nlen))))
                     (setf (aref b 0) 0 (aref b 1) 0
                           (aref b 2) 0 (aref b 3) 1
                           (aref b 4) 0 (aref b 5) 18
                           (aref b 6) 0 (aref b 7) 1
                           (aref b 8) 0 (aref b 9) 0
                           (aref b 10) 0 (aref b 11) 0
                           (aref b 12) 0 (aref b 13) 6
                           (aref b 14) (ldb (byte 8 8) nlen) (aref b 15) (ldb (byte 8 0) nlen)
                           (aref b 16) 0 (aref b 17) 0)
                     (loop for i from 0 below nlen
                           do (setf (aref b (+ 18 i)) (char-code (char ps-name i))))
                     b))
             (post (let ((b (make-octet-vector 32)))
                     (setf (aref b 0) 0 (aref b 1) 3 (aref b 2) 0 (aref b 3) 0)
                     b)))
        (sfnt-build-from-tables
         (list (cons "OS/2" os2)
               (cons "glyf" glyf)
               (cons "head" head)
               (cons "hhea" hhea)
               (cons "hmtx" hmtx)
               (cons "loca" loca)
               (cons "maxp" maxp)
               (cons "name" name)
               (cons "post" post))
         :version +sfnt-truetype+
         :fix-head-checksum t)))))
