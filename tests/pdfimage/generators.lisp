(in-package #:lisptex.pdfimage.tests)

(defun make-octet-vec (list)
  (let ((v (make-array (length list) :element-type '(unsigned-byte 8))))
    (loop for b in list
          for i from 0
          do (setf (aref v i) (logand #xFF b)))
    v))

(defun ascii-bytes (str)
  (let ((v (make-array (length str) :element-type '(unsigned-byte 8))))
    (dotimes (i (length str))
      (setf (aref v i) (logand #xFF (char-code (char str i)))))
    v))

(defun concat-octets (&rest vectors)
  (let* ((total (reduce #'+ vectors :key #'length))
         (out (make-array total :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (v vectors)
      (replace out v :start1 pos)
      (incf pos (length v)))
    out))

(defun u16-be-bytes (n)
  (make-octet-vec (list (ldb (byte 8 8) n) (ldb (byte 8 0) n))))

(defun u32-be-bytes (n)
  (make-octet-vec (list (ldb (byte 8 24) n)
                        (ldb (byte 8 16) n)
                        (ldb (byte 8 8) n)
                        (ldb (byte 8 0) n))))

(defun u64-be-bytes (n)
  (concat-octets (u32-be-bytes (ash n -32))
                 (u32-be-bytes (logand n #xFFFFFFFF))))

(defun u16-le-bytes (n)
  (make-octet-vec (list (ldb (byte 8 0) n) (ldb (byte 8 8) n))))

(defun u32-le-bytes (n)
  (make-octet-vec (list (ldb (byte 8 0) n)
                        (ldb (byte 8 8) n)
                        (ldb (byte 8 16) n)
                        (ldb (byte 8 24) n))))

(defparameter *png-crc-table*
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256)
      (let ((c n))
        (dotimes (k 8)
          (if (logbitp 0 c)
              (setf c (logxor #xEDB88320 (ash c -1)))
              (setf c (ash c -1))))
        (setf (aref tbl n) c)))
    tbl))

(defun png-crc32 (bytes)
  (let ((c #xFFFFFFFF))
    (dotimes (i (length bytes))
      (setf c (logxor (aref *png-crc-table* (logand #xFF (logxor c (aref bytes i))))
                      (ash c -8))))
    (logxor c #xFFFFFFFF)))

(defun make-png-chunk (type-str data)
  (let* ((type-bytes (ascii-bytes type-str))
         (crc-input (concat-octets type-bytes data))
         (crc (png-crc32 crc-input)))
    (concat-octets (u32-be-bytes (length data))
                   type-bytes
                   data
                   (u32-be-bytes crc))))

(defun png-paeth-predictor (a b c)
  (let* ((p (- (+ a b) c))
         (pa (abs (- p a)))
         (pb (abs (- p b)))
         (pc (abs (- p c))))
    (cond ((and (<= pa pb) (<= pa pc)) a)
          ((<= pb pc) b)
          (t c))))

(defun png-channels-for-color-type (color-type)
  (ecase color-type
    (0 1)
    (2 3)
    (3 1)
    (4 2)
    (6 4)))

(defun pack-png-row (row-samples color-type bit-depth)
  (let* ((channels (png-channels-for-color-type color-type))
         (width (/ (length row-samples) channels))
         (rowbytes (ceiling (* width channels bit-depth) 8))
         (out (make-array rowbytes :element-type '(unsigned-byte 8) :initial-element 0)))
    (cond
      ((< bit-depth 8)
       (let ((spp (/ 8 bit-depth))
             (mask (1- (ash 1 bit-depth))))
         (dotimes (i (length row-samples))
           (multiple-value-bind (byte-idx sub-idx) (floor i spp)
             (let ((shift (* (- spp 1 sub-idx) bit-depth)))
               (setf (aref out byte-idx)
                     (logior (aref out byte-idx)
                             (ash (logand mask (aref row-samples i)) shift))))))))
      ((= bit-depth 8)
       (dotimes (i (length row-samples))
         (setf (aref out i) (logand #xFF (aref row-samples i)))))
      ((= bit-depth 16)
       (dotimes (i (length row-samples))
         (let ((v (logand #xFFFF (aref row-samples i))))
           (setf (aref out (* i 2)) (ash v -8)
                 (aref out (1+ (* i 2))) (logand #xFF v))))))
    out))

(defun filter-png-scanlines (rows color-type bit-depth filter-modes)
  (let* ((channels (png-channels-for-color-type color-type))
         (bpp (max 1 (ceiling (* channels bit-depth) 8)))
         (out-chunks nil)
         (prev-row nil))
    (loop for row in rows
          for idx from 0
          for ftype = (nth (mod idx (max 1 (length filter-modes))) filter-modes)
          do (let* ((rlen (length row))
                    (filtered (make-array (1+ rlen) :element-type '(unsigned-byte 8))))
               (setf (aref filtered 0) ftype)
               (dotimes (x rlen)
                 (let* ((raw (aref row x))
                        (a (if (>= x bpp) (aref row (- x bpp)) 0))
                        (b (if prev-row (aref prev-row x) 0))
                        (c (if (and prev-row (>= x bpp)) (aref prev-row (- x bpp)) 0))
                        (pred (ecase ftype
                                (0 0)
                                (1 a)
                                (2 b)
                                (3 (ash (+ a b) -1))
                                (4 (png-paeth-predictor a b c)))))
                   (setf (aref filtered (1+ x)) (logand #xFF (- raw pred)))))
               (push filtered out-chunks)
               (setf prev-row row)))
    (apply #'concat-octets (nreverse out-chunks))))

(defparameter *adam7-passes*
  '((0 0 8 8)
    (4 0 8 8)
    (0 4 4 8)
    (2 0 4 4)
    (0 2 2 4)
    (1 0 2 2)
    (0 1 1 2)))

(defun build-png-idat-payload (width height color-type bit-depth interlace pixels filter-modes)
  (let ((channels (png-channels-for-color-type color-type)))
    (if (zerop interlace)
        (let ((rows (loop for y below height
                          for row-vec = (make-array (* width channels))
                          do (dotimes (x width)
                               (dotimes (ch channels)
                                 (setf (aref row-vec (+ (* x channels) ch))
                                       (aref pixels (+ (* (+ (* y width) x) channels) ch)))))
                          collect (pack-png-row row-vec color-type bit-depth))))
          (zlib-compress (filter-png-scanlines rows color-type bit-depth filter-modes) :level 6))
        (let ((pass-bytes nil))
          (dolist (pass *adam7-passes*)
            (destructuring-bind (x0 y0 dx dy) pass
              (let ((pw (if (< x0 width) (1+ (floor (- width 1 x0) dx)) 0))
                    (ph (if (< y0 height) (1+ (floor (- height 1 y0) dy)) 0)))
                (when (and (> pw 0) (> ph 0))
                  (let ((rows (loop for py below ph
                                    for sy = (+ y0 (* py dy))
                                    for row-vec = (make-array (* pw channels))
                                    do (dotimes (px pw)
                                         (let ((sx (+ x0 (* px dx))))
                                           (dotimes (ch channels)
                                             (setf (aref row-vec (+ (* px channels) ch))
                                                   (aref pixels (+ (* (+ (* sy width) sx) channels) ch))))))
                                    collect (pack-png-row row-vec color-type bit-depth))))
                    (push (filter-png-scanlines rows color-type bit-depth filter-modes) pass-bytes))))))
          (zlib-compress (apply #'concat-octets (nreverse pass-bytes)) :level 6)))))

(defun split-idat-chunks (compressed n-splits)
  (let* ((len (length compressed))
         (splits (max 1 (min n-splits (max 1 len))))
         (chunks nil)
         (pos 0))
    (dotimes (i splits)
      (let ((end (if (= i (1- splits))
                     len
                     (min len (+ pos (max 1 (floor len splits)))))))
        (push (make-png-chunk "IDAT" (subseq compressed pos end)) chunks)
        (setf pos end)))
    (nreverse chunks)))

(defun serialize-png-spec (spec)
  (destructuring-bind (&key width height color-type bit-depth (interlace 0)
                            (filter-modes '(0)) (idat-splits 1)
                            palette pixels phys gama trns extra-chunks)
      spec
    (let* ((sig (make-octet-vec '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A)))
           (ihdr-data (concat-octets (u32-be-bytes width)
                                     (u32-be-bytes height)
                                     (make-octet-vec (list bit-depth color-type 0 0 interlace))))
           (chunks (list (make-png-chunk "IHDR" ihdr-data))))
      (when gama
        (push (make-png-chunk "gAMA" (u32-be-bytes gama)) chunks))
      (when (member :srgb extra-chunks)
        (push (make-png-chunk "sRGB" (make-octet-vec '(0))) chunks))
      (when (member :chrm extra-chunks)
        (push (make-png-chunk "cHRM"
                              (apply #'concat-octets
                                     (mapcar #'u32-be-bytes
                                             '(31270 32900 64000 33000 30000 60000 15000 6000))))
              chunks))
      (when (member :sbit extra-chunks)
        (let ((sbit-bytes (ecase color-type
                            (0 (list bit-depth))
                            (2 (list bit-depth bit-depth bit-depth))
                            (3 (list 8 8 8))
                            (4 (list bit-depth bit-depth))
                            (6 (list bit-depth bit-depth bit-depth bit-depth)))))
          (push (make-png-chunk "sBIT" (make-octet-vec sbit-bytes)) chunks)))
      (when (= color-type 3)
        (push (make-png-chunk "PLTE" palette) chunks))
      (when trns
        (push (make-png-chunk "tRNS" trns) chunks))
      (when (member :bkgd extra-chunks)
        (let ((bkgd-bytes (ecase color-type
                            ((0 4) (u16-be-bytes 0))
                            ((2 6) (concat-octets (u16-be-bytes 0) (u16-be-bytes 0) (u16-be-bytes 0)))
                            (3 (make-octet-vec '(0))))))
          (push (make-png-chunk "bKGD" bkgd-bytes) chunks)))
      (when phys
        (destructuring-bind (xppm yppm unit) phys
          (push (make-png-chunk "pHYs"
                                (concat-octets (u32-be-bytes xppm)
                                               (u32-be-bytes yppm)
                                               (make-octet-vec (list unit))))
                chunks)))
      (let ((idat-payload (build-png-idat-payload width height color-type bit-depth
                                                  interlace pixels filter-modes)))
        (dolist (c (split-idat-chunks idat-payload idat-splits))
          (push c chunks)))
      (push (make-png-chunk "IEND" (make-octet-vec nil)) chunks)
      (apply #'concat-octets sig (nreverse chunks)))))

(defun make-deterministic-png-spec (&key (width 4) (height 3) (color-type 2) (bit-depth 8)
                                         (interlace 0) (filter-modes '(0 1 2 3 4))
                                         (idat-splits 1) phys gama trns extra-chunks
                                         (seed 17))
  (let* ((channels (png-channels-for-color-type color-type))
         (max-val (1- (ash 1 bit-depth)))
         (num-palette (when (= color-type 3) (min (ash 1 bit-depth) 16)))
         (palette (when (= color-type 3)
                    (let ((p (make-array (* 3 num-palette) :element-type '(unsigned-byte 8))))
                      (dotimes (i num-palette)
                        (setf (aref p (* 3 i)) (mod (+ (* i 37) seed) 256)
                              (aref p (+ (* 3 i) 1)) (mod (+ (* i 73) (* seed 3)) 256)
                              (aref p (+ (* 3 i) 2)) (mod (+ (* i 113) (* seed 7)) 256)))
                      p)))
         (pixels (make-array (* width height channels)))
         (effective-max (if (= color-type 3) (1- num-palette) max-val)))
    (dotimes (y height)
      (dotimes (x width)
        (dotimes (ch channels)
          (let ((idx (+ (* (+ (* y width) x) channels) ch)))
            (setf (aref pixels idx)
                  (if (zerop effective-max)
                      0
                      (mod (+ (* x 29) (* y 53) (* ch 97) seed (* idx 13))
                           (1+ effective-max))))))))
    (let ((trns-bytes
            (cond
              ((null trns) nil)
              ((typep trns '(simple-array (unsigned-byte 8) (*))) trns)
              (t (ecase color-type
                   (0 (u16-be-bytes (aref pixels 0)))
                   (2 (concat-octets (u16-be-bytes (aref pixels 0))
                                     (u16-be-bytes (aref pixels 1))
                                     (u16-be-bytes (aref pixels 2))))
                   (3 (let* ((n (max 1 (min num-palette 4)))
                             (tv (make-array n :element-type '(unsigned-byte 8))))
                        (dotimes (i n)
                          (setf (aref tv i) (if (zerop i) 0 (mod (* i 64) 256))))
                        tv))
                   ((4 6) nil))))))
      (list :width width
            :height height
            :color-type color-type
            :bit-depth bit-depth
            :interlace interlace
            :filter-modes filter-modes
            :idat-splits idat-splits
            :palette palette
            :pixels pixels
            :phys phys
            :gama gama
            :trns trns-bytes
            :extra-chunks extra-chunks))))

(def-generator png-spec-gen ()
  (generator
   (map (lambda (parts)
          (destructuring-bind (w h ct-bd interlace fmodes splits phys-choice gama-choice trns-flag extra seed)
              parts
            (destructuring-bind (ct bd) ct-bd
              (let ((phys (case phys-choice
                            (0 nil)
                            (1 '(2835 2835 1))
                            (2 '(11811 5906 1))
                            (3 '(100 100 0))))
                    (gama (case gama-choice
                            (0 nil)
                            (1 100000)
                            (2 45455)))
                    (use-trns (and (= trns-flag 1) (member ct '(0 2 3)))))
                (make-deterministic-png-spec
                 :width w :height h :color-type ct :bit-depth bd
                 :interlace interlace
                 :filter-modes (if (null fmodes) '(0) fmodes)
                 :idat-splits splits
                 :phys phys
                 :gama gama
                 :trns use-trns
                 :extra-chunks extra
                 :seed seed)))))
        (tuple (integer 1 12)
               (integer 1 12)
               (or (tuple 0 (or 1 2 4 8 16))
                   (tuple 2 (or 8 16))
                   (tuple 3 (or 1 2 4 8))
                   (tuple 4 (or 8 16))
                   (tuple 6 (or 8 16)))
               (or 0 1)
               (list (integer 0 4) :min-length 1 :max-length 4)
               (integer 1 3)
               (integer 0 3)
               (integer 0 2)
               (integer 0 1)
               (or nil '(:srgb) '(:chrm) '(:sbit) '(:bkgd))
               (integer 0 255)))))

(defun make-jpeg-segment (marker payload)
  (concat-octets (make-octet-vec (list #xFF marker))
                 (u16-be-bytes (+ 2 (length payload)))
                 payload))

(defun make-exif-payload (&key (big-endian t) (orientation 1) (mode :standard)
                               (xnum 300) (xden 1) (ynum 300) (yden 1) (unit 2))
  (let ((u16 (if big-endian #'u16-be-bytes #'u16-le-bytes))
        (u32 (if big-endian #'u32-be-bytes #'u32-le-bytes))
        (entries nil)
        (extra-data nil))
    (let* ((n-entries (ecase mode
                        (:standard 4)
                        (:ms 4)
                        (:orientation-only 1)))
           (next-off (+ 8 2 (* n-entries 12) 4)))
      (labels ((add-short (tag val)
                 (push (concat-octets (funcall u16 tag) (funcall u16 3)
                                      (funcall u32 1)
                                      (funcall u16 val) (funcall u16 0))
                       entries))
               (add-long (tag val)
                 (push (concat-octets (funcall u16 tag) (funcall u16 4)
                                      (funcall u32 1)
                                      (funcall u32 val))
                       entries))
               (add-rational (tag num den)
                 (push (concat-octets (funcall u16 tag) (funcall u16 5)
                                      (funcall u32 1)
                                      (funcall u32 next-off))
                       entries)
                 (push (concat-octets (funcall u32 num) (funcall u32 den)) extra-data)
                 (incf next-off 8)))
        (add-short 274 orientation)
        (ecase mode
          (:standard
           (add-rational 282 xnum xden)
           (add-rational 283 ynum yden)
           (add-short 296 unit))
          (:ms
           (add-short #x5110 unit)
           (add-long #x5111 xnum)
           (add-long #x5112 ynum))
          (:orientation-only nil))))
    (apply #'concat-octets
           (ascii-bytes "Exif")
           (make-octet-vec '(0 0))
           (ascii-bytes (if big-endian "MM" "II"))
           (funcall u16 42)
           (funcall u32 8)
           (funcall u16 (length entries))
           (append (nreverse entries)
                   (list (funcall u32 0))
                   (nreverse extra-data)))))

(defun serialize-jpeg-spec (spec)
  (destructuring-bind (&key (sof-marker #xC0) (width 16) (height 12)
                            (precision 8) (components 3)
                            jfif exif adobe comment)
      spec
    (let ((parts (list (make-octet-vec '(#xFF #xD8)))))
      (when jfif
        (destructuring-bind (units xres yres) jfif
          (push (make-jpeg-segment
                 #xE0
                 (concat-octets (ascii-bytes "JFIF")
                                (make-octet-vec (list 0 1 1 units))
                                (u16-be-bytes xres)
                                (u16-be-bytes yres)
                                (make-octet-vec '(0 0))))
                parts)))
      (when exif
        (push (make-jpeg-segment #xE1 (apply #'make-exif-payload exif)) parts))
      (when adobe
        (destructuring-bind (version flags0 flags1 transform) adobe
          (push (make-jpeg-segment
                 #xEE
                 (concat-octets (ascii-bytes "Adobe")
                                (u16-be-bytes version)
                                (u16-be-bytes flags0)
                                (u16-be-bytes flags1)
                                (make-octet-vec (list transform))))
                parts)))
      (when comment
        (push (make-jpeg-segment #xFE (ascii-bytes comment)) parts))
      (let ((dqt (make-array 65 :element-type '(unsigned-byte 8) :initial-element 16)))
        (setf (aref dqt 0) 0)
        (push (make-jpeg-segment #xDB dqt) parts))
      (let ((sof-comps (loop for cid from 1 to components
                             collect (make-octet-vec (list cid #x11 0)))))
        (push (make-jpeg-segment
               sof-marker
               (apply #'concat-octets
                      (make-octet-vec (list precision))
                      (u16-be-bytes height)
                      (u16-be-bytes width)
                      (make-octet-vec (list components))
                      sof-comps))
              parts))
      (let ((sos-comps (loop for cid from 1 to components
                             collect (make-octet-vec (list cid 0)))))
        (push (make-jpeg-segment
               #xDA
               (apply #'concat-octets
                      (make-octet-vec (list components))
                      (append sos-comps (list (make-octet-vec '(0 63 0))))))
              parts))
      (push (make-octet-vec '(#x00 #x00 #xFF #xD9)) parts)
      (apply #'concat-octets (nreverse parts)))))

(def-generator jpeg-spec-gen ()
  (generator
   (map (lambda (parts)
          (destructuring-bind (sof w h comps jfif exif adobe) parts
            (list :sof-marker sof
                  :width w
                  :height h
                  :precision 8
                  :components comps
                  :jfif jfif
                  :exif exif
                  :adobe adobe)))
        (tuple (or #xC0 #xC1 #xC2)
               (integer 1 2048)
               (integer 1 2048)
               (or 1 3 4)
               (or nil
                   (tuple 1 (integer 72 600) (integer 72 600))
                   (tuple 2 (integer 28 240) (integer 28 240))
                   (tuple 0 (integer 1 100) (integer 1 100)))
               (or nil
                   '(:big-endian t :orientation 1 :mode :standard
                     :xnum 300 :xden 1 :ynum 150 :yden 1 :unit 2)
                   '(:big-endian nil :orientation 6 :mode :standard
                     :xnum 100 :xden 1 :ynum 200 :yden 1 :unit 3)
                   '(:big-endian nil :orientation 3 :mode :ms
                     :xnum 11811 :ynum 11811 :unit 1)
                   '(:big-endian t :orientation 8 :mode :orientation-only))
               (or nil
                   '(100 0 0 0)
                   '(100 0 0 1)
                   '(100 0 0 2))))))

(defun make-jp2-box (type-str payload &key extended)
  (let ((type-bytes (ascii-bytes type-str)))
    (if extended
        (concat-octets (u32-be-bytes 1)
                       type-bytes
                       (u64-be-bytes (+ 16 (length payload)))
                       payload)
        (concat-octets (u32-be-bytes (+ 8 (length payload)))
                       type-bytes
                       payload))))

(defun serialize-jp2-spec (spec)
  (destructuring-bind (&key (width 64) (height 48) (nc 3) (bpc 8)
                            resc resd extended-jp2h)
      spec
    (let* ((sig-box (make-jp2-box "jP  " (make-octet-vec '(#x0D #x0A #x87 #x0A))))
           (ftyp-box (make-jp2-box "ftyp"
                                   (concat-octets (ascii-bytes "jp2 ")
                                                  (u32-be-bytes 0)
                                                  (ascii-bytes "jp2 "))))
           (ihdr-payload (concat-octets (u32-be-bytes height)
                                        (u32-be-bytes width)
                                        (u16-be-bytes nc)
                                        (make-octet-vec (list (1- bpc) 7 0 0))))
           (ihdr-box (make-jp2-box "ihdr" ihdr-payload))
           (res-subboxes nil))
      (when resc
        (destructuring-bind (vr-n vr-d hr-n hr-d vr-e hr-e) resc
          (push (make-jp2-box "resc"
                              (concat-octets (u16-be-bytes vr-n) (u16-be-bytes vr-d)
                                             (u16-be-bytes hr-n) (u16-be-bytes hr-d)
                                             (make-octet-vec (list vr-e hr-e))))
                res-subboxes)))
      (when resd
        (destructuring-bind (vr-n vr-d hr-n hr-d vr-e hr-e) resd
          (push (make-jp2-box "resd"
                              (concat-octets (u16-be-bytes vr-n) (u16-be-bytes vr-d)
                                             (u16-be-bytes hr-n) (u16-be-bytes hr-d)
                                             (make-octet-vec (list vr-e hr-e))))
                res-subboxes)))
      (let* ((jp2h-children (if res-subboxes
                                (concat-octets ihdr-box
                                               (make-jp2-box "res "
                                                             (apply #'concat-octets (nreverse res-subboxes))))
                                ihdr-box))
             (jp2h-box (make-jp2-box "jp2h" jp2h-children :extended extended-jp2h))
             (jp2c-box (concat-octets (u32-be-bytes 0)
                                      (ascii-bytes "jp2c")
                                      (make-octet-vec '(#xFF #x4F #xFF #xD9)))))
        (concat-octets sig-box ftyp-box jp2h-box jp2c-box)))))

(def-generator jp2-spec-gen ()
  (generator
   (map (lambda (parts)
          (destructuring-bind (w h nc bpc resc resd ext) parts
            (list :width w :height h :nc nc :bpc bpc
                  :resc resc :resd resd :extended-jp2h ext)))
        (tuple (integer 1 2000)
               (integer 1 2000)
               (or 1 3 4)
               (or 8 12 16)
               (or nil '(2835 1 2835 1 0 0) '(11811 1 5906 1 0 0))
               (or nil '(3937 1 3937 1 0 0) '(7874 1 3937 1 0 0))
               (or nil t)))))

(defun make-jbig2-segment (segnum segtype page refs data &key (page-assoc-4 nil))
  (let* ((flags (logior (logand segtype #x3F)
                        (if page-assoc-4 #x40 0)))
         (rcount (length refs))
         (ref-header (make-octet-vec (list (ash rcount 5))))
         (segwidth (cond ((<= segnum 256) 1)
                         ((<= segnum 65536) 2)
                         (t 4)))
         (ref-bytes (apply #'concat-octets
                           (mapcar (lambda (r)
                                     (ecase segwidth
                                       (1 (make-octet-vec (list r)))
                                       (2 (u16-be-bytes r))
                                       (4 (u32-be-bytes r))))
                                   refs)))
         (page-bytes (if page-assoc-4
                         (u32-be-bytes page)
                         (make-octet-vec (list page))))
         (hdr (concat-octets (u32-be-bytes segnum)
                             (make-octet-vec (list flags))
                             ref-header
                             ref-bytes
                             page-bytes
                             (u32-be-bytes (length data)))))
    (values hdr data)))

(defun make-jbig2-page-info-data (width height xres yres &key (striped nil))
  (concat-octets (u32-be-bytes width)
                 (u32-be-bytes height)
                 (u32-be-bytes xres)
                 (u32-be-bytes yres)
                 (make-octet-vec '(0))
                 (u16-be-bytes (if striped #x8000 0))))

(defun serialize-jbig2-spec (spec)
  (destructuring-bind (&key (sequential t) (pages '((16 12 2835 2835 nil)))
                            (has-globals nil) (chained-globals t) (page-assoc-4 nil))
      spec
    (let ((id (make-octet-vec '(#x97 #x4A #x42 #x32 #x0D #x0A #x1A #x0A)))
          (file-flags (if sequential 1 0))
          (hdrs nil)
          (datas nil)
          (segnum 0))
      (labels ((emit-seg (segtype page refs data)
                 (multiple-value-bind (h d)
                     (make-jbig2-segment segnum segtype page refs data :page-assoc-4 page-assoc-4)
                   (push h hdrs)
                   (push d datas)
                   (let ((s segnum))
                     (incf segnum)
                     s))))
        (let ((g0 nil) (g1 nil))
          (when has-globals
            (setf g0 (emit-seg 0 0 nil (make-octet-vec '(#x00 #x01 #x02 #x03))))
            (if chained-globals
                (setf g1 (emit-seg 0 0 (list g0) (make-octet-vec '(#x04 #x05))))
                (setf g1 g0))
            ;; Unreferenced page 0 global segment (should NOT be emitted in JBIG2Globals)
            (emit-seg 0 0 nil (make-octet-vec '(#xAA #xBB #xCC))))
          (loop for pspec in pages
                for pnum from 1
                do (destructuring-bind (w h xres yres striped-h) pspec
                     (emit-seg 48 pnum nil
                               (make-jbig2-page-info-data w (if striped-h #xFFFFFFFF h)
                                                          xres yres :striped (not (null striped-h))))
                     (emit-seg 38 pnum (if has-globals (list g1) nil)
                               (make-octet-vec '(#x10 #x20 #x30)))
                     (when striped-h
                       (emit-seg 50 pnum nil (u32-be-bytes striped-h)))
                     (emit-seg 49 pnum nil (make-octet-vec nil))))
          (emit-seg 51 0 nil (make-octet-vec nil))))
      (setf hdrs (nreverse hdrs)
            datas (nreverse datas))
      (let ((file-hdr (concat-octets id
                                     (make-octet-vec (list file-flags))
                                     (u32-be-bytes (length pages)))))
        (if sequential
            (apply #'concat-octets
                   file-hdr
                   (loop for h in hdrs
                         for d in datas
                         collect h
                         collect d))
            (apply #'concat-octets
                   file-hdr
                   (append hdrs datas)))))))

(def-generator jbig2-spec-gen ()
  (generator
   (map (lambda (parts)
          (destructuring-bind (seq has-globals page-assoc-4 pages) parts
            (list :sequential seq
                  :has-globals has-globals
                  :page-assoc-4 page-assoc-4
                  :pages pages)))
        (tuple (or t nil)
               (or t nil)
               (or nil t)
               (list (tuple (integer 8 256)
                            (integer 8 256)
                            (or 0 2835 11811)
                            (or 0 2835 5906)
                            (or nil (integer 16 128)))
                     :min-length 1 :max-length 3)))))

(defun build-source-pdf-from-spec (spec)
  (destructuring-bind (&key (major 1) (minor 5) (compress-level 6)
                            (pages '((:media (0 0 200 100) :rotate 0 :array-contents nil :group nil)))
                            (inherit-resources nil) (inherit-mediabox nil)
                            (shared-xobject nil) (include-info t))
      spec
    (let* ((w (make-pdf-writer :major-version major
                               :minor-version minor
                               :compress-level compress-level
                               :obj-compress-level 0
                               :id-seed "epdf-src"))
           (pages-num (pdf-new-objnum w))
           (shared-xobj-num (when shared-xobject (pdf-new-objnum w)))
           (shared-res-num (when inherit-resources (pdf-new-objnum w)))
           (page-nums (loop repeat (length pages) collect (pdf-new-objnum w)))
           (cat-num (pdf-new-objnum w))
           (info-num (when include-info (pdf-new-objnum w))))
      (when shared-xobj-num
        (let ((xdict (make-pdf-dict (list (cons "Type" (pdf-name "XObject"))
                                          (cons "Subtype" (pdf-name "Form"))
                                          (cons "FormType" (pdf-int 1))
                                          (cons "BBox" (pdf-array (pdf-int 0) (pdf-int 0)
                                                                  (pdf-int 10) (pdf-int 10)))))))
          (pdf-write-stream-object w (pdf-stream xdict (ascii-bytes "0 0 10 10 re f"))
                                   :objnum shared-xobj-num)))
      (let ((base-res-dict
              (make-pdf-dict
               (append (list (cons "ProcSet" (pdf-array (pdf-name "PDF"))))
                       (when shared-xobj-num
                         (list (cons "XObject"
                                     (make-pdf-dict (list (cons "Fm0" (pdf-ref shared-xobj-num 0)))))))))))
        (when shared-res-num
          (pdf-write-indirect-object w base-res-dict :objnum shared-res-num))
        (loop for pspec in pages
              for pnum in page-nums
              for idx from 1
              do (destructuring-bind (&key (media '(0 0 200 100)) crop bleed trim art
                                           (rotate 0) (array-contents nil) (group nil))
                     pspec
                   (let ((pdict (make-pdf-dict (list (cons "Type" (pdf-name "Page"))
                                                     (cons "Parent" (pdf-ref pages-num 0))))))
                     (unless inherit-mediabox
                       (pdf-dict-set pdict "MediaBox"
                                     (make-pdf-array (mapcar #'pdf-real media))))
                     (when crop
                       (pdf-dict-set pdict "CropBox"
                                     (make-pdf-array (mapcar #'pdf-real crop))))
                     (when bleed
                       (pdf-dict-set pdict "BleedBox"
                                     (make-pdf-array (mapcar #'pdf-real bleed))))
                     (when trim
                       (pdf-dict-set pdict "TrimBox"
                                     (make-pdf-array (mapcar #'pdf-real trim))))
                     (when art
                       (pdf-dict-set pdict "ArtBox"
                                     (make-pdf-array (mapcar #'pdf-real art))))
                     (when (not (zerop rotate))
                       (pdf-dict-set pdict "Rotate" (pdf-int rotate)))
                     (when group
                       (pdf-dict-set pdict "Group"
                                     (make-pdf-dict (list (cons "Type" (pdf-name "Group"))
                                                          (cons "S" (pdf-name "Transparency"))
                                                          (cons "CS" (pdf-name "DeviceRGB"))))))
                     (unless inherit-resources
                       (pdf-dict-set pdict "Resources" base-res-dict))
                     (if array-contents
                         (let ((c1 (pdf-new-objnum w))
                               (c2 (pdf-new-objnum w)))
                           (pdf-write-stream-object
                            w (pdf-stream (make-pdf-dict nil)
                                          (ascii-bytes (format nil "q 0 0 ~D 10 re f" (* idx 10))))
                            :objnum c1)
                           (pdf-write-stream-object
                            w (pdf-stream (make-pdf-dict nil)
                                          (ascii-bytes "Q"))
                            :objnum c2)
                           (pdf-dict-set pdict "Contents"
                                         (pdf-array (pdf-ref c1 0) (pdf-ref c2 0))))
                         (let ((c1 (pdf-new-objnum w)))
                           (pdf-write-stream-object
                            w (pdf-stream (make-pdf-dict nil)
                                          (ascii-bytes (format nil "q 0 0 ~D 10 re f Q" (* idx 10))))
                            :objnum c1)
                           (pdf-dict-set pdict "Contents" (pdf-ref c1 0))))
                     (pdf-write-indirect-object w pdict :objnum pnum))))
        (let ((pages-dict (make-pdf-dict
                           (list (cons "Type" (pdf-name "Pages"))
                                 (cons "Kids" (make-pdf-array (mapcar (lambda (n) (pdf-ref n 0))
                                                                      page-nums)))
                                 (cons "Count" (pdf-int (length page-nums)))))))
          (when inherit-mediabox
            (pdf-dict-set pages-dict "MediaBox"
                          (pdf-array (pdf-int 0) (pdf-int 0) (pdf-int 200) (pdf-int 100))))
          (when shared-res-num
            (pdf-dict-set pages-dict "Resources" (pdf-ref shared-res-num 0)))
          (pdf-write-indirect-object w pages-dict :objnum pages-num))
        (pdf-write-indirect-object
         w (make-pdf-dict (list (cons "Type" (pdf-name "Catalog"))
                                (cons "Pages" (pdf-ref pages-num 0))))
         :objnum cat-num)
        (pdf-set-root w (pdf-ref cat-num 0))
        (when info-num
          (pdf-write-indirect-object
           w (make-pdf-dict (list (cons "Producer" (pdf-string "lisptex-test-src"))
                                  (cons "Title" (pdf-string "Sample PDF"))))
           :objnum info-num)
          (pdf-set-info w (pdf-ref info-num 0)))
        (pdf-finish w)))))

(def-generator epdf-spec-gen ()
  (generator
   (map (lambda (parts)
          (destructuring-bind (minor clvl inherit-res inherit-mb shared-x info pages) parts
            (list :major 1
                  :minor minor
                  :compress-level clvl
                  :inherit-resources inherit-res
                  :inherit-mediabox inherit-mb
                  :shared-xobject shared-x
                  :include-info info
                  :pages (mapcar (lambda (p)
                                   (destructuring-bind (w h crop-p rot arr-c grp) p
                                     (list :media (list 0 0 w h)
                                           :crop (when crop-p (list 5 5 (- w 5) (- h 5)))
                                           :rotate rot
                                           :array-contents arr-c
                                           :group grp)))
                                 pages))))
        (tuple (or 4 5 7)
               (or 0 6)
               (or nil t)
               (or nil t)
               (or nil t)
               (or nil t)
               (list (tuple (map (lambda (x) (+ 40 x)) (integer 0 360))
                            (map (lambda (x) (+ 40 x)) (integer 0 360))
                            (or nil t)
                            (or 0 90 180 270 -90)
                            (or nil t)
                            (or nil t))
                     :min-length 1 :max-length 3)))))
