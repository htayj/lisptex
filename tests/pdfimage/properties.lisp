(in-package #:lisptex.pdfimage.tests)

(define-test pdfimage-suite)

(defun scratch-path (control &rest arguments)
  "The name, formatted from CONTROL, of a file in the directory TMPDIR names."
  (format nil "~A~?" (uiop:native-namestring (uiop:temporary-directory)) control arguments))

(defun write-octets-to-file (path octets)
  (with-open-file (out path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
    (write-sequence octets out))
  path)

(defun run-qpdf-check (pdf-octets)
  (let* ((tmp (scratch-path "lisptex-pdfimage-qpdf-~D-~D.pdf"
                            (get-universal-time)
                            (random 1000000000))))
    (unwind-protect
         (progn
           (write-octets-to-file tmp pdf-octets)
           (multiple-value-bind (stdout stderr exit-code)
               (uiop:run-program (list "qpdf" "--check" tmp)
                                 :output :string
                                 :error-output :string
                                 :ignore-error-status t)
             (values (zerop exit-code) exit-code stdout stderr)))
      (ignore-errors (delete-file tmp)))))

(defun wrap-images-in-pdf (images &key (context (make-image-context))
                                       (major 1) (minor 7)
                                       (compress-level 6)
                                       (obj-compress-level 0))
  (let* ((writer (make-pdf-writer :major-version major
                                  :minor-version minor
                                  :compress-level compress-level
                                  :obj-compress-level obj-compress-level
                                  :id-seed "lisptex-pdfimage-test"))
         (xobj-entries nil)
         (objnums nil))
    (loop for img in images
          for idx from 1
          do (let ((objnum (write-image context writer img)))
               (push objnum objnums)
               (push (cons (format nil "Im~D" idx) (pdf-ref objnum 0)) xobj-entries)))
    (flush-pending-images context writer)
    (let* ((pages-num (pdf-new-objnum writer))
           (page-num (pdf-new-objnum writer))
           (contents-num (pdf-new-objnum writer))
           (cat-num (pdf-new-objnum writer))
           (content-str (with-output-to-string (s)
                          (loop for idx from 1 to (length images)
                                do (format s "q 100 0 0 100 0 0 cm /Im~D Do Q~%" idx)))))
      (pdf-write-stream-object writer
                               (pdf-stream (make-pdf-dict nil) (ascii-bytes content-str))
                               :objnum contents-num)
      (pdf-write-indirect-object
       writer
       (make-pdf-dict
        (list (cons "Type" (pdf-name "Page"))
              (cons "Parent" (pdf-ref pages-num 0))
              (cons "MediaBox" (pdf-array (pdf-int 0) (pdf-int 0) (pdf-int 612) (pdf-int 792)))
              (cons "Resources" (make-pdf-dict (list (cons "XObject" (make-pdf-dict (nreverse xobj-entries))))))
              (cons "Contents" (pdf-ref contents-num 0))))
       :objnum page-num)
      (pdf-write-indirect-object
       writer
       (make-pdf-dict (list (cons "Type" (pdf-name "Pages"))
                            (cons "Kids" (pdf-array (pdf-ref page-num 0)))
                            (cons "Count" (pdf-int 1))))
       :objnum pages-num)
      (pdf-write-indirect-object
       writer
       (make-pdf-dict (list (cons "Type" (pdf-name "Catalog"))
                            (cons "Pages" (pdf-ref pages-num 0))))
       :objnum cat-num)
      (pdf-set-root writer (pdf-ref cat-num 0))
      (values (pdf-finish writer) (nreverse objnums)))))

(defun extract-first-xobject (doc &key (decode-stream t))
  (let* ((root (parsed-pdf-resolve doc (pdf-dict-get (parsed-pdf-trailer doc) "Root")))
         (pages (parsed-pdf-resolve doc (pdf-dict-get root "Pages")))
         (page (parsed-pdf-resolve doc (aref (pdf-array-elements (pdf-dict-get pages "Kids")) 0)))
         (res (parsed-pdf-resolve doc (pdf-dict-get page "Resources")))
         (xobjs (parsed-pdf-resolve doc (pdf-dict-get res "XObject")))
         (first-ref (cdr (first (pdf-dict-entries xobjs)))))
    (values (parsed-pdf-resolve doc first-ref :decode-stream decode-stream)
            (if (pdf-ref-p first-ref) (pdf-ref-num first-ref) nil))))

(defun run-luatex-include-image (image-path &key (page 1) (pagebox nil)
                                                 (minor 7) (compress-level 6)
                                                 (imagehicolor 0)
                                                 (imageapplygamma 0)
                                                 (gamma 1000)
                                                 (imagegamma 2200)
                                                 (imageresolution 0)
                                                 (attr nil)
                                                 (extra-tex ""))
  (let* ((seed (random 1000000000))
         (dir (scratch-path "lisptex-img-oracle-~D" seed))
         (tex-path (format nil "~A/main.tex" dir))
         (lua-path (format nil "~A/scan.lua" dir))
         (pdf-path (format nil "~A/main.pdf" dir))
         (info-path (format nil "~A/info.txt" dir)))
    (ensure-directories-exist (format nil "~A/" dir))
    (unwind-protect
         (progn
           (with-open-file (out lua-path :direction :output :if-exists :supersede)
             (format out "local im = img.scan{filename=~S, page=~D~@[, pagebox=~S~]}~%"
                     image-path page pagebox)
             (format out "local f = io.open(~S, 'w')~%" info-path)
             (format out "f:write(string.format('xsize=%d ysize=%d xres=%d yres=%d orientation=%d rotation=%d pages=%d width=%d height=%d colordepth=%d', im.xsize or 0, im.ysize or 0, im.xres or 0, im.yres or 0, im.orientation or 0, im.rotation or 0, im.pages or 0, im.width or 0, im.height or 0, im.colordepth or 0))~%")
             (format out "f:close()~%"))
           (with-open-file (out tex-path :direction :output :if-exists :supersede)
             (format out "\\pdfvariable minorversion ~D~%" minor)
             (format out "\\pdfvariable compresslevel ~D~%" compress-level)
             (format out "\\pdfvariable objcompresslevel 0~%")
             (format out "\\pdfvariable imagehicolor ~D~%" imagehicolor)
             (format out "\\pdfvariable imageapplygamma ~D~%" imageapplygamma)
             (format out "\\pdfvariable gamma ~D~%" gamma)
             (format out "\\pdfvariable imagegamma ~D~%" imagegamma)
             (format out "\\pdfvariable imageresolution ~D~%" imageresolution)
             (format out "~A~%" extra-tex)
             (format out "\\directlua{dofile(~S)}~%" lua-path)
             (format out "\\saveimageresource ~@[attr {~A} ~]page ~D ~@[~A ~]{~A}~%"
                     attr page (when pagebox (format nil "~Abox" pagebox)) image-path)
             (format out "\\shipout\\hbox{\\useimageresource\\lastsavedimageresourceindex}~%")
             (format out "\\end~%"))
           (multiple-value-bind (stdout stderr code)
               (uiop:run-program
                (list "luatex" "--interaction=nonstopmode"
                      (format nil "--output-directory=~A" dir)
                      tex-path)
                :output :string :error-output :string :ignore-error-status t)
             (unless (zerop code)
               (error "luatex failed (~D): ~A~%~A" code stdout stderr))
             (let ((pdf-bytes (with-open-file (in pdf-path :direction :input :element-type '(unsigned-byte 8))
                                (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
                                  (read-sequence buf in)
                                  buf)))
                   (info-str (with-open-file (in info-path :direction :input)
                               (read-line in nil ""))))
               (values (parse-pdf pdf-bytes) info-str))))
      (uiop:delete-directory-tree (pathname (format nil "~A/" dir))
                                  :validate t :if-does-not-exist :ignore))))

(defun opt-pdf-equal (a b &key (real-tolerance 0.0d0))
  (cond
    ((and (null a) (null b)) t)
    ((and a b) (pdf-equal a b :real-tolerance real-tolerance))
    (t nil)))

(defun compare-image-xobjects (ours-doc ref-doc &key (check-raw-stream nil)
                                                     (tolerance 0))
  (let* ((ours (extract-first-xobject ours-doc :decode-stream (not check-raw-stream)))
         (ref (extract-first-xobject ref-doc :decode-stream (not check-raw-stream)))
         (odict (pdf-stream-dict ours))
         (rdict (pdf-stream-dict ref)))
    (and (pdf-stream-p ours)
         (pdf-stream-p ref)
         (opt-pdf-equal (pdf-dict-get odict "Type") (pdf-dict-get rdict "Type"))
         (opt-pdf-equal (pdf-dict-get odict "Subtype") (pdf-dict-get rdict "Subtype"))
         (opt-pdf-equal (pdf-dict-get odict "Width") (pdf-dict-get rdict "Width"))
         (opt-pdf-equal (pdf-dict-get odict "Height") (pdf-dict-get rdict "Height"))
         (opt-pdf-equal (pdf-dict-get odict "BitsPerComponent") (pdf-dict-get rdict "BitsPerComponent"))
         (opt-pdf-equal (pdf-dict-get odict "Decode") (pdf-dict-get rdict "Decode"))
         (opt-pdf-equal (pdf-dict-get odict "DecodeParms") (pdf-dict-get rdict "DecodeParms"))
         ;; Compare ColorSpace (resolving Indexed palette stream if array)
         (let ((ocs (pdf-dict-get odict "ColorSpace"))
               (rcs (pdf-dict-get rdict "ColorSpace")))
           (cond
             ((and (pdf-array-p ocs) (pdf-array-p rcs))
              (let ((oel (pdf-array-elements ocs))
                    (rel (pdf-array-elements rcs)))
                (and (= (length oel) (length rel) 4)
                     (pdf-equal (aref oel 0) (aref rel 0))
                     (pdf-equal (aref oel 1) (aref rel 1))
                     (pdf-equal (aref oel 2) (aref rel 2))
                     (let ((opal (parsed-pdf-resolve ours-doc (aref oel 3) :decode-stream t))
                           (rpal (parsed-pdf-resolve ref-doc (aref rel 3) :decode-stream t)))
                       (and (pdf-stream-p opal)
                            (pdf-stream-p rpal)
                            (equalp (pdf-stream-data opal) (pdf-stream-data rpal)))))))
             (t (opt-pdf-equal ocs rcs))))
         ;; Compare SMask if present
         (let ((osm-ref (pdf-dict-get odict "SMask"))
               (rsm-ref (pdf-dict-get rdict "SMask")))
           (cond
             ((and (null osm-ref) (null rsm-ref)) t)
             ((and osm-ref rsm-ref)
              (let ((osm (parsed-pdf-resolve ours-doc osm-ref :decode-stream t))
                    (rsm (parsed-pdf-resolve ref-doc rsm-ref :decode-stream t)))
                (and (pdf-stream-p osm)
                     (pdf-stream-p rsm)
                     (pdf-equal (pdf-dict-get (pdf-stream-dict osm) "Width")
                                (pdf-dict-get (pdf-stream-dict rsm) "Width"))
                     (pdf-equal (pdf-dict-get (pdf-stream-dict osm) "Height")
                                (pdf-dict-get (pdf-stream-dict rsm) "Height"))
                     (pdf-equal (pdf-dict-get (pdf-stream-dict osm) "BitsPerComponent")
                                (pdf-dict-get (pdf-stream-dict rsm) "BitsPerComponent"))
                     (pdf-equal (pdf-dict-get (pdf-stream-dict osm) "ColorSpace")
                                (pdf-dict-get (pdf-stream-dict rsm) "ColorSpace"))
                     (equalp (pdf-stream-data osm) (pdf-stream-data rsm)))))
             (t nil)))
         ;; Compare main stream bytes (masking ignored trailing row padding bits for sub-8-bit images)
         (let* ((odata (pdf-stream-data ours))
                (rdata (pdf-stream-data ref))
                (bpc-obj (pdf-dict-get odict "BitsPerComponent"))
                (bpc (if (pdf-int-p bpc-obj) (pdf-int-value bpc-obj) 8))
                (w-obj (pdf-dict-get odict "Width"))
                (w (if (pdf-int-p w-obj) (pdf-int-value w-obj) 0))
                (h-obj (pdf-dict-get odict "Height"))
                (h (if (pdf-int-p h-obj) (pdf-int-value h-obj) 0)))
           (and (= (length odata) (length rdata))
                (if (and (not check-raw-stream) (< bpc 8) (> w 0) (> h 0))
                    (let* ((rb (ceiling (* w bpc) 8))
                           (rem-bits (mod (* w bpc) 8))
                           (last-mask (if (zerop rem-bits)
                                          #xFF
                                          (logand #xFF (ash #xFF (- 8 rem-bits))))))
                      (and (= (length odata) (* h rb))
                           (loop for y below h
                                 always
                                 (loop for x below rb
                                       for idx = (+ (* y rb) x)
                                       for mask = (if (= x (1- rb)) last-mask #xFF)
                                       always (= (logand (aref odata idx) mask)
                                                 (logand (aref rdata idx) mask))))))
                    (if (zerop tolerance)
                        (equalp odata rdata)
                        (loop for i below (length odata)
                              always (<= (abs (- (aref odata i) (aref rdata i))) tolerance)))))))))

;;; 1. Scaling, Placement, and img Library State Properties

(define-test (pdfimage-suite scaling-and-img-state)
  (let ((*num-trials* 150))
    (true
     (check-it
      (generator (tuple (integer 65536 10000000)
                        (integer 65536 10000000)
                        (integer 0 500000)
                        (or +null-flag+ (integer 65536 10000000))
                        (or +null-flag+ (integer 65536 10000000))
                        (or +null-flag+ (integer 0 500000))))
      (lambda (tuple)
        (destructuring-bind (nwd nht ndp rwd rht rdp) tuple
          (let* ((nat (make-scaled-whd :wd nwd :ht nht :dp ndp))
                 (req (make-scaled-whd :wd rwd :ht rht :dp rdp))
                 (res (tex-scale nat req)))
            (cond
              ((and (not (running-dimension-p rwd))
                    (not (running-dimension-p rht))
                    (not (running-dimension-p rdp)))
               (and (= (scaled-whd-wd res) rwd)
                    (= (scaled-whd-ht res) rht)
                    (= (scaled-whd-dp res) rdp)))
              ((and (running-dimension-p rwd)
                    (running-dimension-p rht)
                    (running-dimension-p rdp))
               (and (= (scaled-whd-wd res) nwd)
                    (= (scaled-whd-ht res) nht)
                    (= (scaled-whd-dp res) ndp)))
              ((and (running-dimension-p rwd)
                    (running-dimension-p rht)
                    (not (running-dimension-p rdp)))
               (and (= (scaled-whd-wd res) nwd)
                    (= (scaled-whd-dp res) rdp)
                    (= (+ (scaled-whd-ht res) (scaled-whd-dp res)) (+ nht ndp))))
              ((and (not (running-dimension-p rwd))
                    (running-dimension-p rht)
                    (running-dimension-p rdp))
               (and (= (scaled-whd-wd res) rwd)
                    (= (scaled-whd-ht res) (ext-xn-over-d rwd nht nwd))
                    (= (scaled-whd-dp res) (ext-xn-over-d rwd ndp nwd))))
              (t t))))))))
  ;; img state, copy-image with scale, read-only enforcement
  (let* ((ctx (make-image-context))
         (im (new-image ctx :width 655360 :transform 1 :page 2 :pagebox :crop :attr "/Interpolate true")))
    (is = 655360 (image-get-field im :width))
    (is eq nil (image-get-field im :height))
    (is = 1 (image-get-field im :transform))
    (is = 2 (image-get-field im :page))
    (is eq :crop (image-get-field im :pagebox))
    (is string= "/Interpolate true" (image-get-field im :attr))
    (let ((im2 (copy-image im 2.0d0)))
      (is = 1310720 (image-get-field im2 :width))
      (is eq (image-dict-of im) (image-dict-of im2)))
    ;; Simulate scanned state -> dict fields become read-only
    (setf (image-dict-state (image-dict-of im)) :filescanned)
    (fail (image-set-field im :filename "other.png") 'image-error)
    (fail (image-set-field im :page 3) 'image-error)
    (fail (image-set-field im :attr "/Foo 1") 'image-error)
    ;; Image-level dimensions/transform remain writable
    (image-set-field im :height 327680)
    (is = 327680 (image-get-field im :height)))
  ;; Placement CTM check for bitmap and PDF across transforms
  (let* ((d (new-image-dict)))
    (setf (image-dict-image-type d) :png
          (image-dict-xsize d) 100
          (image-dict-ysize d) 50
          (image-dict-rotation d) 0)
    (let ((cm (compute-image-placement d (make-scaled-whd :wd +one-hundred-bp+ :ht (* 2 +one-hundred-bp+) :dp 0)
                                       0 0 0)))
      (is = 6 (length cm))
      (true (< (abs (- (aref cm 0) 100.0d0)) 1.0d-4))
      (true (< (abs (- (aref cm 3) 200.0d0)) 1.0d-4)))))

;;; 2. PNG Properties & Direct-Copy Rules

(define-test (pdfimage-suite png-round-trip-property)
  (let ((*num-trials* 60)
        (qpdf-checked 0))
    (true
     (check-it
      (generator (png-spec-gen))
      (lambda (spec)
        (let* ((png-bytes (serialize-png-spec spec))
               (tmp (scratch-path "lisptex-png-prop-~D.png" (random 1000000000))))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp png-bytes)
                 (let* ((ctx (make-image-context :pdf-major-version 1 :pdf-minor-version 7
                                                 :image-hicolor 1))
                        (im (new-image ctx :filename tmp)))
                   (scan-image ctx im)
                   (let* ((d (image-dict-of im))
                          (ct (getf spec :color-type))
                          (bd (getf spec :bit-depth))
                          (w (getf spec :width))
                          (h (getf spec :height))
                          (phys (getf spec :phys))
                          (exp-xres (if (and phys (= (third phys) 1))
                                        (floor (+ (* 0.0254d0 (first phys)) 0.5d0))
                                        0))
                          (exp-yres (if (and phys (= (third phys) 1))
                                        (floor (+ (* 0.0254d0 (second phys)) 0.5d0))
                                        0))
                          (exp-direct (and (zerop (getf spec :interlace))
                                           (member ct '(0 2))
                                           (null (getf spec :trns))
                                           (null (getf spec :extra-chunks))
                                           (or (null (getf spec :gama))
                                               (= (getf spec :gama) 100000)))))
                     (multiple-value-bind (pdf-bytes objnums)
                         (wrap-images-in-pdf (list im) :context ctx :minor 7 :compress-level 6)
                       (let* ((doc (parse-pdf pdf-bytes))
                              (xobj (parsed-pdf-get-object doc (first objnums) :decode-stream nil))
                              (xdict (pdf-stream-dict xobj))
                              (has-dp (not (null (pdf-dict-get xdict "DecodeParms"))))
                              (qpdf-ok (if (< qpdf-checked 15)
                                           (progn (incf qpdf-checked)
                                                  (run-qpdf-check pdf-bytes))
                                           t)))
                         (and (eq (image-dict-image-type d) :png)
                              (= (image-dict-xsize d) w)
                              (= (image-dict-ysize d) h)
                              (= (image-dict-color-depth d) bd)
                              (= (image-dict-xres d) exp-xres)
                              (= (image-dict-yres d) exp-yres)
                              (eq (not (null exp-direct)) has-dp)
                              (not (parsed-pdf-recovered-p doc))
                              qpdf-ok))))))
            (ignore-errors (delete-file tmp)))))))))

;;; 3. PNG Oracle Tests Against Reference LuaTeX

(define-test (pdfimage-suite png-luatex-oracle)
  (let ((cases
          (list
           ;; Direct copy fast-path cases
           (list :name "gray-1-direct" :spec (make-deterministic-png-spec :width 7 :height 5 :color-type 0 :bit-depth 1) :direct t)
           (list :name "gray-2-direct" :spec (make-deterministic-png-spec :width 6 :height 4 :color-type 0 :bit-depth 2) :direct t)
           (list :name "gray-4-direct" :spec (make-deterministic-png-spec :width 5 :height 5 :color-type 0 :bit-depth 4) :direct t)
           (list :name "gray-8-direct" :spec (make-deterministic-png-spec :width 8 :height 6 :color-type 0 :bit-depth 8 :gama 100000) :direct t)
           (list :name "rgb-8-direct-multi-idat" :spec (make-deterministic-png-spec :width 9 :height 7 :color-type 2 :bit-depth 8 :idat-splits 3) :direct t)
           (list :name "rgb-16-direct-hicolor" :spec (make-deterministic-png-spec :width 4 :height 4 :color-type 2 :bit-depth 16) :hicolor 1 :direct t)
           ;; Re-encode cases (metadata chunks, interlaced, palette, alpha, tRNS, 16-bit strip, gamma)
           (list :name "rgb-8-srgb-reencode" :spec (make-deterministic-png-spec :width 6 :height 5 :color-type 2 :bit-depth 8 :extra-chunks '(:srgb)))
           (list :name "rgb-8-adam7" :spec (make-deterministic-png-spec :width 11 :height 9 :color-type 2 :bit-depth 8 :interlace 1))
           (list :name "gray-4-adam7" :spec (make-deterministic-png-spec :width 10 :height 7 :color-type 0 :bit-depth 4 :interlace 1))
           (list :name "palette-8" :spec (make-deterministic-png-spec :width 6 :height 5 :color-type 3 :bit-depth 8))
           (list :name "palette-4" :spec (make-deterministic-png-spec :width 7 :height 4 :color-type 3 :bit-depth 4))
           (list :name "palette-1" :spec (make-deterministic-png-spec :width 9 :height 3 :color-type 3 :bit-depth 1))
           (list :name "palette-trns" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 3 :bit-depth 8 :trns t))
           (list :name "gray-alpha-8" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 4 :bit-depth 8))
           (list :name "gray-alpha-16-strip" :spec (make-deterministic-png-spec :width 4 :height 3 :color-type 4 :bit-depth 16) :hicolor 0)
           (list :name "gray-alpha-16-hicolor" :spec (make-deterministic-png-spec :width 4 :height 3 :color-type 4 :bit-depth 16) :hicolor 1)
           (list :name "rgb-alpha-8" :spec (make-deterministic-png-spec :width 6 :height 5 :color-type 6 :bit-depth 8))
           (list :name "rgb-alpha-8-adam7" :spec (make-deterministic-png-spec :width 9 :height 7 :color-type 6 :bit-depth 8 :interlace 1))
           (list :name "rgb-alpha-16-hicolor" :spec (make-deterministic-png-spec :width 4 :height 4 :color-type 6 :bit-depth 16) :hicolor 1)
           (list :name "rgb-16-strip" :spec (make-deterministic-png-spec :width 4 :height 4 :color-type 2 :bit-depth 16) :hicolor 0)
           (list :name "gray-8-trns" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 0 :bit-depth 8 :trns t))
           (list :name "gray-4-trns" :spec (make-deterministic-png-spec :width 7 :height 4 :color-type 0 :bit-depth 4 :trns t))
           (list :name "rgb-8-trns" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 2 :bit-depth 8 :trns t))
           (list :name "rgb-16-trns-hicolor" :spec (make-deterministic-png-spec :width 4 :height 3 :color-type 2 :bit-depth 16 :trns t) :hicolor 1)
           (list :name "rgb-8-gamma" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 2 :bit-depth 8 :gama 45455) :apply-gamma 1 :tolerance 1)
           (list :name "rgb-8-gamma-default" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 2 :bit-depth 8) :apply-gamma 1 :tolerance 1)
           (list :name "palette-8-gamma" :spec (make-deterministic-png-spec :width 5 :height 4 :color-type 3 :bit-depth 8 :gama 45455) :apply-gamma 1 :tolerance 1)
           (list :name "rgba-pdf13-strip" :spec (make-deterministic-png-spec :width 4 :height 3 :color-type 6 :bit-depth 8) :minor 3)
           (list :name "rgb-8-attr" :spec (make-deterministic-png-spec :width 4 :height 4 :color-type 2 :bit-depth 8) :direct t :attr "/Interpolate true"))))
    (dolist (c cases)
      (destructuring-bind (&key name spec (hicolor 0) (apply-gamma 0) (minor 7) (direct nil) (tolerance 0) (attr nil))
          c
        (let* ((png-bytes (serialize-png-spec spec))
               (tmp (scratch-path "lisptex-png-oracle-~A-~D.png" name (random 1000000000))))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp png-bytes)
                 (let* ((ctx (make-image-context :pdf-major-version 1
                                                 :pdf-minor-version minor
                                                 :image-hicolor hicolor
                                                 :image-apply-gamma apply-gamma
                                                 :gamma 1000
                                                 :image-gamma 2200))
                        (im (new-image ctx :filename tmp :attr attr)))
                   (scan-image ctx im)
                   (multiple-value-bind (ours-bytes)
                       (wrap-images-in-pdf (list im) :context ctx :minor minor :compress-level 6)
                     (let ((ours-doc (parse-pdf ours-bytes))
                           (ref-doc (run-luatex-include-image tmp
                                                              :minor minor
                                                              :compress-level 6
                                                              :imagehicolor hicolor
                                                              :imageapplygamma apply-gamma
                                                              :gamma 1000
                                                              :imagegamma 2200
                                                              :attr attr)))
                       (true (compare-image-xobjects ours-doc ref-doc
                                                     :check-raw-stream direct
                                                     :tolerance tolerance)
                             "PNG oracle mismatch on case ~A" name)
                       (when attr
                         (let ((od (pdf-stream-dict (extract-first-xobject ours-doc :decode-stream nil)))
                               (rd (pdf-stream-dict (extract-first-xobject ref-doc :decode-stream nil))))
                           (true (opt-pdf-equal (pdf-dict-get od "Interpolate")
                                                (pdf-dict-get rd "Interpolate")))))))))
            (ignore-errors (delete-file tmp))))))))

;;; 4. JPEG Marker Scanning Properties & Oracle

(define-test (pdfimage-suite jpeg-property-and-oracle)
  (let ((*num-trials* 80))
    (true
     (check-it
      (generator (jpeg-spec-gen))
      (lambda (spec)
        (let* ((jpg-bytes (serialize-jpeg-spec spec))
               (tmp (scratch-path "lisptex-jpg-prop-~D.jpg" (random 1000000000))))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp jpg-bytes)
                 (let* ((ctx (make-image-context))
                        (im (new-image ctx :filename tmp)))
                   (scan-image ctx im)
                   (let* ((d (image-dict-of im))
                          (jinfo (image-dict-format-data d))
                          (adobe (getf spec :adobe)))
                     (multiple-value-bind (pdf-bytes objnums)
                         (wrap-images-in-pdf (list im) :context ctx)
                       (let* ((doc (parse-pdf pdf-bytes))
                              (xobj (parsed-pdf-get-object doc (first objnums) :decode-stream nil))
                              (xdict (pdf-stream-dict xobj))
                              (comps (getf spec :components)))
                         (and (eq (image-dict-image-type d) :jpg)
                              (= (image-dict-xsize d) (getf spec :width))
                              (= (image-dict-ysize d) (getf spec :height))
                              (= (image-dict-color-depth d) 8)
                              (= (jpeg-info-color-space jinfo) comps)
                              (eq (jpeg-info-adobe-marker-p jinfo) (not (null adobe)))
                              (or (null adobe)
                                  (= (jpeg-info-adobe-color-transform jinfo) (fourth adobe)))
                              (pdf-equal (pdf-dict-get xdict "Filter") (pdf-name "DCTDecode"))
                              (if (= comps 4)
                                  (and (pdf-equal (pdf-dict-get xdict "ColorSpace") (pdf-name "DeviceCMYK"))
                                       (pdf-equal (pdf-dict-get xdict "Decode")
                                                  (pdf-array (pdf-int 1) (pdf-int 0)
                                                             (pdf-int 1) (pdf-int 0)
                                                             (pdf-int 1) (pdf-int 0)
                                                             (pdf-int 1) (pdf-int 0))))
                                  (null (pdf-dict-get xdict "Decode")))
                              (equalp (pdf-stream-data xobj) jpg-bytes)))))))
            (ignore-errors (delete-file tmp))))))))
  ;; Oracle against reference luatex
  (let ((cases
          (list
           (list :name "gray-jfif-dpi" :spec (list :sof-marker #xC0 :width 64 :height 32 :components 1 :jfif '(1 300 150)))
           (list :name "rgb-jfif-dpcm" :spec (list :sof-marker #xC1 :width 100 :height 80 :components 3 :jfif '(2 100 50)))
           (list :name "cmyk-adobe" :spec (list :sof-marker #xC0 :width 40 :height 20 :components 4 :adobe '(100 0 0 2)))
           (list :name "rgb-exif-be" :spec (list :sof-marker #xC2 :width 50 :height 50 :components 3
                                                 :exif '(:big-endian t :orientation 6 :mode :standard
                                                         :xnum 600 :xden 2 :ynum 150 :yden 1 :unit 2)))
           (list :name "rgb-exif-le-cm" :spec (list :sof-marker #xC0 :width 30 :height 40 :components 3
                                                    :exif '(:big-endian nil :orientation 3 :mode :standard
                                                            :xnum 100 :xden 1 :ynum 100 :yden 1 :unit 3)))
           (list :name "rgb-exif-ms-meter" :spec (list :sof-marker #xC0 :width 24 :height 24 :components 3
                                                       :exif '(:big-endian nil :orientation 8 :mode :ms
                                                               :xnum 11811 :ynum 5906 :unit 1))))))
    (dolist (c cases)
      (destructuring-bind (&key name spec) c
        (let* ((jpg-bytes (serialize-jpeg-spec spec))
               (tmp (scratch-path "lisptex-jpg-oracle-~A-~D.jpg" name (random 1000000000))))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp jpg-bytes)
                 (let* ((ctx (make-image-context))
                        (im (new-image ctx :filename tmp)))
                   (scan-image ctx im)
                   (multiple-value-bind (ours-bytes)
                       (wrap-images-in-pdf (list im) :context ctx)
                     (multiple-value-bind (ref-doc info-str)
                         (run-luatex-include-image tmp)
                       (let ((ours-doc (parse-pdf ours-bytes))
                             (d (image-dict-of im)))
                         (true (compare-image-xobjects ours-doc ref-doc :check-raw-stream t)
                               "JPEG oracle XObject mismatch on ~A" name)
                         (true (search (format nil "xres=~D yres=~D orientation=~D"
                                               (image-dict-xres d)
                                               (image-dict-yres d)
                                               (image-dict-orientation d))
                                       info-str)
                               "JPEG oracle metadata mismatch on ~A: got ~A" name info-str))))))
            (ignore-errors (delete-file tmp)))))))
  ;; Error cases: progressive JPEG in PDF 1.2, lossless SOF3, asymmetric JFIF resolution & custom colorspace
  (let* ((prog-bytes (serialize-jpeg-spec (list :sof-marker #xC2 :width 16 :height 16 :components 3)))
         (lossless-bytes (serialize-jpeg-spec (list :sof-marker #xC3 :width 16 :height 16 :components 3)))
         (asym-bytes (serialize-jpeg-spec (list :sof-marker #xC0 :width 100 :height 50 :components 3 :jfif '(1 0 300))))
         (p1 (scratch-path "lisptex-jpg-prog-~D.jpg" (random 1000000000)))
         (p2 (scratch-path "lisptex-jpg-lossless-~D.jpg" (random 1000000000)))
         (p3 (scratch-path "lisptex-jpg-asym-~D.jpg" (random 1000000000))))
    (unwind-protect
         (progn
           (write-octets-to-file p1 prog-bytes)
           (write-octets-to-file p2 lossless-bytes)
           (write-octets-to-file p3 asym-bytes)
           (let ((ctx12 (make-image-context :pdf-major-version 1 :pdf-minor-version 2)))
             (fail (scan-image ctx12 (new-image ctx12 :filename p1)) 'image-format-error))
           (let ((ctx17 (make-image-context)))
             (fail (scan-image ctx17 (new-image ctx17 :filename p2)) 'image-format-error))
           (let* ((ctx (make-image-context))
                  (im (new-image ctx :filename p3 :colorspace 99)))
             (scan-image ctx im)
             (is = 300 (image-dict-xres (image-dict-of im)))
             (is = 300 (image-dict-yres (image-dict-of im)))
             (let* ((w (make-pdf-writer :id-seed "cs-test"))
                    (cs-num (pdf-new-objnum w)))
               (pdf-write-indirect-object w (pdf-name "DeviceRGB") :objnum cs-num)
               (setf (image-dict-colorspace (image-dict-of im)) cs-num)
               (let ((objnum (write-image ctx w im))
                     (pages (pdf-new-objnum w))
                     (page (pdf-new-objnum w))
                     (cat (pdf-new-objnum w)))
                 (pdf-write-indirect-object
                  w (make-pdf-dict (list (cons "Type" (pdf-name "Page"))
                                         (cons "Parent" (pdf-ref pages 0))
                                         (cons "MediaBox" (pdf-array (pdf-int 0) (pdf-int 0) (pdf-int 100) (pdf-int 100)))
                                         (cons "Resources" (make-pdf-dict (list (cons "XObject" (make-pdf-dict (list (cons "Im1" (pdf-ref objnum 0))))))))))
                  :objnum page)
                 (pdf-write-indirect-object
                  w (make-pdf-dict (list (cons "Type" (pdf-name "Pages"))
                                         (cons "Kids" (pdf-array (pdf-ref page 0)))
                                         (cons "Count" (pdf-int 1))))
                  :objnum pages)
                 (pdf-write-indirect-object
                  w (make-pdf-dict (list (cons "Type" (pdf-name "Catalog"))
                                         (cons "Pages" (pdf-ref pages 0))))
                  :objnum cat)
                 (pdf-set-root w (pdf-ref cat 0))
                 (let* ((pdf-bytes (pdf-finish w))
                        (doc (parse-pdf pdf-bytes))
                        (xobj (parsed-pdf-get-object doc objnum :decode-stream nil)))
                   (false (parsed-pdf-recovered-p doc))
                   (true (pdf-equal (pdf-ref cs-num 0) (pdf-dict-get (pdf-stream-dict xobj) "ColorSpace")))
                   (is equalp asym-bytes (pdf-stream-data xobj)))))))
      (ignore-errors (delete-file p1))
      (ignore-errors (delete-file p2))
      (ignore-errors (delete-file p3)))))

;;; 5. JPEG 2000 Properties & Oracle

(define-test (pdfimage-suite jp2-property-and-oracle)
  (let ((*num-trials* 40))
    (true
     (check-it
      (generator (jp2-spec-gen))
      (lambda (spec)
        (let* ((jp2-bytes (serialize-jp2-spec spec))
               (tmp (scratch-path "lisptex-jp2-prop-~D.jp2" (random 1000000000))))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp jp2-bytes)
                 (let* ((ctx (make-image-context))
                        (im (new-image ctx :filename tmp)))
                   (scan-image ctx im)
                   (let ((d (image-dict-of im)))
                     (multiple-value-bind (pdf-bytes objnums)
                         (wrap-images-in-pdf (list im) :context ctx)
                       (let* ((doc (parse-pdf pdf-bytes))
                              (xobj (parsed-pdf-get-object doc (first objnums) :decode-stream nil))
                              (xdict (pdf-stream-dict xobj)))
                         (and (eq (image-dict-image-type d) :jp2)
                              (= (image-dict-xsize d) (getf spec :width))
                              (= (image-dict-ysize d) (getf spec :height))
                              (= (image-dict-color-depth d) (getf spec :bpc))
                              (pdf-equal (pdf-dict-get xdict "Filter") (pdf-name "JPXDecode"))
                              (equalp (pdf-stream-data xobj) jp2-bytes)))))))
            (ignore-errors (delete-file tmp))))))))
  ;; Oracle test against luatex
  (let* ((spec (list :width 120 :height 90 :nc 3 :bpc 8
                     :resc '(2835 1 2835 1 0 0)
                     :resd '(11811 1 5906 1 0 0)))
         (jp2-bytes (serialize-jp2-spec spec))
         (tmp (scratch-path "lisptex-jp2-oracle-~D.jp2" (random 1000000000))))
    (unwind-protect
         (progn
           (write-octets-to-file tmp jp2-bytes)
           (let* ((ctx (make-image-context))
                  (im (new-image ctx :filename tmp)))
             (scan-image ctx im)
             (multiple-value-bind (ours-bytes)
                 (wrap-images-in-pdf (list im) :context ctx)
               (multiple-value-bind (ref-doc info-str)
                   (run-luatex-include-image tmp)
                 (let ((ours-doc (parse-pdf ours-bytes))
                       (d (image-dict-of im)))
                   (true (compare-image-xobjects ours-doc ref-doc :check-raw-stream t))
                   (true (search (format nil "xres=~D yres=~D"
                                         (image-dict-xres d) (image-dict-yres d))
                                 info-str)))))))
      (ignore-errors (delete-file tmp)))))

;;; 6. JBIG2 Properties & Oracle

(define-test (pdfimage-suite jbig2-property-and-oracle)
  (let ((*num-trials* 40))
    (true
     (check-it
      (generator (jbig2-spec-gen))
      (lambda (spec)
        (let* ((jb2-bytes (serialize-jbig2-spec spec))
               (tmp (scratch-path "lisptex-jb2-prop-~D.jb2" (random 1000000000)))
               (pages (getf spec :pages)))
          (unwind-protect
               (progn
                 (write-octets-to-file tmp jb2-bytes)
                 (let* ((ctx (make-image-context))
                        (ims (loop for pnum from 1 to (length pages)
                                   for im = (new-image ctx :filename tmp :page pnum)
                                   do (scan-image ctx im)
                                   collect im)))
                   (multiple-value-bind (pdf-bytes objnums)
                       (wrap-images-in-pdf ims :context ctx)
                     (let ((doc (parse-pdf pdf-bytes))
                           (has-globals (getf spec :has-globals)))
                       (and
                        (loop for pspec in pages
                              for im in ims
                              for onum in objnums
                              always
                              (destructuring-bind (w h xres yres striped-h) pspec
                                (let* ((d (image-dict-of im))
                                       (xobj (parsed-pdf-get-object doc onum :decode-stream nil))
                                       (xdict (pdf-stream-dict xobj))
                                       (exp-h (or striped-h h))
                                       (exp-xres (floor (+ (* xres 0.0254d0) 0.5d0)))
                                       (exp-yres (floor (+ (* yres 0.0254d0) 0.5d0))))
                                  (and (= (image-dict-xsize d) w)
                                       (= (image-dict-ysize d) exp-h)
                                       (= (image-dict-xres d) exp-xres)
                                       (= (image-dict-yres d) exp-yres)
                                       (= (image-dict-total-pages d) (length pages))
                                       (pdf-equal (pdf-dict-get xdict "Filter")
                                                  (pdf-array (pdf-name "JBIG2Decode")))
                                       (if has-globals
                                           (let* ((dp (pdf-dict-get xdict "DecodeParms"))
                                                  (gref (pdf-dict-get (aref (pdf-array-elements dp) 0)
                                                                      "JBIG2Globals"))
                                                  (gstm (parsed-pdf-resolve doc gref :decode-stream nil)))
                                             (and (pdf-stream-p gstm)
                                                  ;; Unreferenced #xAA #xBB #xCC must NOT appear
                                                  (null (search #(#xAA #xBB #xCC) (pdf-stream-data gstm)))
                                                  ;; Transitively referenced g0 (#x00 #x01 #x02 #x03) MUST appear
                                                  (not (null (search #(#x00 #x01 #x02 #x03) (pdf-stream-data gstm))))))
                                           (null (pdf-dict-get xdict "DecodeParms"))))))))))))
            (ignore-errors (delete-file tmp))))))))
  ;; Oracle test against luatex for sequential + random-access with direct page0 globals
  ;; (LuaTeX's writejbig2.c checkseghdr has an upstream fseek bug on chained page0->page0 refs)
  (dolist (seq '(t nil))
    (let* ((spec (list :sequential seq
                       :has-globals t
                       :chained-globals nil
                       :pages '((32 24 2835 2835 nil) (48 16 11811 5906 nil))))
           (jb2-bytes (serialize-jbig2-spec spec))
           (tmp (scratch-path "lisptex-jb2-oracle-~A-~D.jb2" seq (random 1000000000))))
      (unwind-protect
           (progn
             (write-octets-to-file tmp jb2-bytes)
             (let* ((ctx (make-image-context))
                    (im (new-image ctx :filename tmp :page 2)))
               (scan-image ctx im)
               (multiple-value-bind (ours-bytes)
                   (wrap-images-in-pdf (list im) :context ctx)
                 (true (run-qpdf-check ours-bytes))
                 (let* ((ours-doc (parse-pdf ours-bytes))
                        (ref-doc (run-luatex-include-image tmp :page 2))
                        (ours-xobj (extract-first-xobject ours-doc :decode-stream nil))
                        (ref-xobj (extract-first-xobject ref-doc :decode-stream nil))
                        (odict (pdf-stream-dict ours-xobj))
                        (rdict (pdf-stream-dict ref-xobj)))
                   (is equalp (pdf-stream-data ref-xobj) (pdf-stream-data ours-xobj))
                   (true (pdf-equal (pdf-dict-get odict "Width") (pdf-dict-get rdict "Width")))
                   (true (pdf-equal (pdf-dict-get odict "Height") (pdf-dict-get rdict "Height")))
                   (true (pdf-equal (pdf-dict-get odict "Filter") (pdf-dict-get rdict "Filter")))
                   ;; Compare JBIG2Globals stream bytes!
                   (let* ((ogref (pdf-dict-get (aref (pdf-array-elements (pdf-dict-get odict "DecodeParms")) 0)
                                               "JBIG2Globals"))
                          (rgref (pdf-dict-get (aref (pdf-array-elements (pdf-dict-get rdict "DecodeParms")) 0)
                                               "JBIG2Globals"))
                          (ogstm (parsed-pdf-resolve ours-doc ogref :decode-stream nil))
                          (rgstm (parsed-pdf-resolve ref-doc rgref :decode-stream nil)))
                     (is equalp (pdf-stream-data rgstm) (pdf-stream-data ogstm)))))))
        (ignore-errors (delete-file tmp))))))

;;; 7. PDF Page Inclusion (EPDF) & Object Graph Renumbering + Oracle

(defun form-of (resources)
  (pdf-dict-get (pdf-dict-get resources "XObject") "Fm0"))

(define-test (pdfimage-suite epdf-inclusion-and-oracle)
  (let* ((src-spec (list :major 1 :minor 5 :compress-level 6
                         :inherit-resources t
                         :inherit-mediabox nil
                         :shared-xobject t
                         :include-info t
                         :pages (list (list :media '(0 0 200 100)
                                            :crop '(10 20 190 90)
                                            :bleed '(5 10 195 95)
                                            :trim '(15 25 185 85)
                                            :art '(20 30 180 80)
                                            :rotate 90
                                            :array-contents nil
                                            :group t)
                                      (list :media '(0 0 300 150)
                                            :rotate 0
                                            :array-contents t
                                            :group nil))))
         (src-bytes (build-source-pdf-from-spec src-spec))
         (tmp (scratch-path "lisptex-epdf-src-~D.pdf" (random 1000000000))))
    (unwind-protect
         (progn
           (write-octets-to-file tmp src-bytes)
           ;; Test pagebox selection, rotation, shared object deduplication across 2 pages
           (let* ((ctx (make-image-context))
                  (im1 (new-image ctx :filename tmp :page 1 :pagebox :crop))
                  (im2 (new-image ctx :filename tmp :page 2 :pagebox :media)))
             (scan-image ctx im1)
             (scan-image ctx im2)
             (is = 2 (image-dict-total-pages (image-dict-of im1)))
             (is = 3 (image-dict-rotation (image-dict-of im1)))
             (true (image-dict-group-p (image-dict-of im1)))
             ;; Rotation 90 swaps effective xsize/ysize
             (is = (bp-to-sp 70.0d0) (image-effective-xsize im1))
             (is = (bp-to-sp 180.0d0) (image-effective-ysize im1))
             (multiple-value-bind (out-bytes objnums)
                 (wrap-images-in-pdf (list im1 im2) :context ctx :compress-level 6)
               (true (run-qpdf-check out-bytes))
               (let* ((doc (parse-pdf out-bytes))
                      (f1 (parsed-pdf-get-object doc (first objnums) :decode-stream t))
                      (f2 (parsed-pdf-get-object doc (second objnums) :decode-stream t))
                      (r1 (form-of (pdf-dict-get (pdf-stream-dict f1) "Resources")))
                      (r2 (form-of (pdf-dict-get (pdf-stream-dict f2) "Resources"))))
                 ;; The resources are copied into each page, the form in them once.
                 (true (pdf-ref-p r1))
                 (true (pdf-ref-p r2))
                 (is = (pdf-ref-num r1) (pdf-ref-num r2))
                 ;; Array contents on page 2 concatenated with space
                 (is string= "q 0 0 20 10 re f Q"
                     (map 'string #'code-char (pdf-stream-data f2))))))
           ;; Oracle comparison against real luatex on page 1 (cropbox, group, inherited resources) and page 2 (array contents)
           (dolist (case '((1 :crop "crop") (2 :media "media")))
             (destructuring-bind (pnum pbox pbox-str) case
               (let* ((ctx (make-image-context))
                      (im (new-image ctx :filename tmp :page pnum :pagebox pbox)))
                 (scan-image ctx im)
                 (multiple-value-bind (ours-bytes)
                     (wrap-images-in-pdf (list im) :context ctx :compress-level 0)
                   (let* ((ours-doc (parse-pdf ours-bytes))
                          (ref-doc (run-luatex-include-image tmp :page pnum :pagebox pbox-str :compress-level 0))
                          (ours-f (extract-first-xobject ours-doc :decode-stream t))
                          (ref-f (extract-first-xobject ref-doc :decode-stream t))
                          (od (pdf-stream-dict ours-f))
                          (rd (pdf-stream-dict ref-f)))
                     (true (pdf-equal (pdf-dict-get od "Type") (pdf-dict-get rd "Type")))
                     (true (pdf-equal (pdf-dict-get od "Subtype") (pdf-dict-get rd "Subtype")))
                     (true (pdf-equal (pdf-dict-get od "FormType") (pdf-dict-get rd "FormType")))
                     (true (pdf-equal (pdf-dict-get od "BBox") (pdf-dict-get rd "BBox") :real-tolerance 1.0d-3))
                     (true (pdf-equal (pdf-dict-get od "PTEX.PageNumber") (pdf-dict-get rd "PTEX.PageNumber")))
                     (true (pdf-equal (pdf-dict-get od "PTEX.InfoDict") (pdf-dict-get rd "PTEX.InfoDict")))
                     (true (opt-pdf-equal (pdf-dict-get od "Group") (pdf-dict-get rd "Group")))
                     (is equalp (pdf-stream-data ref-f) (pdf-stream-data ours-f))
                     ;; Resolve nested /Resources -> /XObject -> /Fm0 stream bytes
                     (let* ((ores (parsed-pdf-resolve ours-doc (pdf-dict-get od "Resources")))
                            (rres (parsed-pdf-resolve ref-doc (pdf-dict-get rd "Resources")))
                            (ofm (parsed-pdf-resolve ours-doc (pdf-dict-get (pdf-dict-get ores "XObject") "Fm0")))
                            (rfm (parsed-pdf-resolve ref-doc (pdf-dict-get (pdf-dict-get rres "XObject") "Fm0"))))
                       (is equalp (pdf-stream-data rfm) (pdf-stream-data ofm))))))))
           ;; Test PDF memstream inclusion
           (let* ((ctx (make-image-context))
                  (uri (register-pdf-memstream ctx src-bytes "memdoc"))
                  (im (new-image ctx :filename uri :page 1 :pagebox :art)))
             (scan-image ctx im)
             (is eq :pdfmemstream (image-dict-image-type (image-dict-of im)))
             (multiple-value-bind (out-bytes)
                 (wrap-images-in-pdf (list im) :context ctx)
               (true (run-qpdf-check out-bytes))))
           ;; Test write-pdfstream raw Form XObject
           (let* ((ctx (make-image-context))
                  (im (new-image ctx :stream (ascii-bytes "0 0 10 10 re f")
                                     :bbox (list 0 0 (bp-to-sp 10.0d0) (bp-to-sp 10.0d0))
                                     :attr "/Resources << /ProcSet [ /PDF ] >>")))
             (scan-image ctx im)
             (multiple-value-bind (out-bytes objnums)
                 (wrap-images-in-pdf (list im) :context ctx)
               (true (run-qpdf-check out-bytes))
               (let* ((doc (parse-pdf out-bytes))
                      (stm (parsed-pdf-get-object doc (first objnums) :decode-stream t)))
                 (is equalp (ascii-bytes "0 0 10 10 re f") (pdf-stream-data stm)))))
           ;; Test cyclic object graph in included PDF
           (let* ((w (make-pdf-writer :id-seed "cyclic-src"))
                  (n-a (pdf-new-objnum w))
                  (n-b (pdf-new-objnum w))
                  (pages (pdf-new-objnum w))
                  (page (pdf-new-objnum w))
                  (cat (pdf-new-objnum w)))
             (pdf-write-indirect-object w (make-pdf-dict (list (cons "Next" (pdf-ref n-b 0))
                                                               (cons "Tag" (pdf-name "A")))) :objnum n-a)
             (pdf-write-indirect-object w (make-pdf-dict (list (cons "Next" (pdf-ref n-a 0))
                                                               (cons "Tag" (pdf-name "B")))) :objnum n-b)
             (pdf-write-indirect-object w (make-pdf-dict (list (cons "Type" (pdf-name "Page"))
                                                               (cons "Parent" (pdf-ref pages 0))
                                                               (cons "MediaBox" (pdf-array (pdf-int 0) (pdf-int 0)
                                                                                           (pdf-int 50) (pdf-int 50)))
                                                               (cons "Resources" (make-pdf-dict
                                                                                  (list (cons "Properties"
                                                                                              (make-pdf-dict
                                                                                               (list (cons "Cyc" (pdf-ref n-a 0))))))))))
                                        :objnum page)
             (pdf-write-indirect-object w (make-pdf-dict (list (cons "Type" (pdf-name "Pages"))
                                                               (cons "Kids" (pdf-array (pdf-ref page 0)))
                                                               (cons "Count" (pdf-int 1)))) :objnum pages)
             (pdf-write-indirect-object w (make-pdf-dict (list (cons "Type" (pdf-name "Catalog"))
                                                               (cons "Pages" (pdf-ref pages 0)))) :objnum cat)
             (pdf-set-root w (pdf-ref cat 0))
             (let* ((cyc-bytes (pdf-finish w))
                    (ctx (make-image-context))
                    (uri (register-pdf-memstream ctx cyc-bytes "cyclic"))
                    (im (new-image ctx :filename uri :page 1)))
               (scan-image ctx im)
               (multiple-value-bind (out-bytes objnums)
                   (wrap-images-in-pdf (list im) :context ctx)
                 (true (run-qpdf-check out-bytes))
                 (let* ((doc (parse-pdf out-bytes))
                        (f (parsed-pdf-get-object doc (first objnums)))
                        (res (pdf-dict-get (pdf-stream-dict f) "Resources"))
                        (props (pdf-dict-get res "Properties"))
                        (a-ref (pdf-dict-get props "Cyc"))
                        (a-obj (parsed-pdf-resolve doc a-ref))
                        (b-ref (pdf-dict-get a-obj "Next"))
                        (b-obj (parsed-pdf-resolve doc b-ref))
                        (back-ref (pdf-dict-get b-obj "Next")))
                   (is = (pdf-ref-num a-ref) (pdf-ref-num back-ref))))))
           ;; Test all 5 pageboxes, version errorlevel check, and write-image-object
           (let ((ctx (make-image-context)))
             (loop for (box expected-w expected-h)
                   in '((:media 200.0d0 100.0d0)
                        (:crop 180.0d0 70.0d0)
                        (:bleed 190.0d0 85.0d0)
                        (:trim 170.0d0 60.0d0)
                        (:art 160.0d0 50.0d0))
                   do (let ((im (new-image ctx :filename tmp :page 1 :pagebox box)))
                        (scan-image ctx im)
                        (is = (bp-to-sp expected-w) (image-dict-xsize (image-dict-of im)))
                        (is = (bp-to-sp expected-h) (image-dict-ysize (image-dict-of im))))))
           (let ((strict-ctx (make-image-context :pdf-major-version 1 :pdf-minor-version 4
                                                 :inclusion-error-level 1)))
             (fail (scan-image strict-ctx (new-image strict-ctx :filename tmp :page 1))
                   'image-format-error))
           ;; Test write-image-object copying arbitrary indirect object graph
           (let* ((ctx (make-image-context))
                  (im (new-image ctx :filename tmp :page 1))
                  (w (make-pdf-writer :id-seed "epdf-obj-test"))
                  (src-doc (parse-pdf src-bytes))
                  (src-root (parsed-pdf-resolve src-doc (pdf-dict-get (parsed-pdf-trailer src-doc) "Root")))
                  (src-pages (parsed-pdf-resolve src-doc (pdf-dict-get src-root "Pages")))
                  (src-res-ref (pdf-dict-get src-pages "Resources"))
                  (dst-res-num (write-image-object ctx w im (pdf-ref-num src-res-ref)))
                  (pages (pdf-new-objnum w))
                  (page (pdf-new-objnum w))
                  (cat (pdf-new-objnum w)))
             (true (> dst-res-num 0))
             (pdf-write-indirect-object
              w (make-pdf-dict (list (cons "Type" (pdf-name "Page"))
                                     (cons "Parent" (pdf-ref pages 0))
                                     (cons "MediaBox" (pdf-array (pdf-int 0) (pdf-int 0) (pdf-int 100) (pdf-int 100)))
                                     (cons "Resources" (pdf-ref dst-res-num 0))))
              :objnum page)
             (pdf-write-indirect-object
              w (make-pdf-dict (list (cons "Type" (pdf-name "Pages"))
                                     (cons "Kids" (pdf-array (pdf-ref page 0)))
                                     (cons "Count" (pdf-int 1))))
              :objnum pages)
             (pdf-write-indirect-object
              w (make-pdf-dict (list (cons "Type" (pdf-name "Catalog"))
                                     (cons "Pages" (pdf-ref pages 0))))
              :objnum cat)
             (pdf-set-root w (pdf-ref cat 0))
             (let* ((out-bytes (pdf-finish w))
                    (out-doc (parse-pdf out-bytes))
                    (dst-res (parsed-pdf-get-object out-doc dst-res-num))
                    (fm0 (parsed-pdf-resolve out-doc (pdf-dict-get (pdf-dict-get dst-res "XObject") "Fm0"))))
               (true (run-qpdf-check out-bytes))
               (true (pdf-stream-p fm0))
               (is equalp (ascii-bytes "0 0 10 10 re f") (pdf-stream-data fm0)))))
      (ignore-errors (delete-file tmp))))
  ;; Structured check-it property over random multi-page PDFs
  (let ((*num-trials* 25)
        (qpdf-checked 0))
    (true
     (check-it
      (generator (epdf-spec-gen))
      (lambda (spec)
        (let* ((src-bytes (build-source-pdf-from-spec spec))
               (ctx (make-image-context))
               (uri (register-pdf-memstream ctx src-bytes "prop"))
               (n-pages (length (getf spec :pages)))
               (ims (loop for p from 1 to n-pages
                          for im = (new-image ctx :filename uri :page p :pagebox :crop)
                          do (scan-image ctx im)
                          collect im)))
          (multiple-value-bind (out-bytes objnums)
              (wrap-images-in-pdf ims :context ctx :compress-level (getf spec :compress-level))
            (let ((doc (parse-pdf out-bytes))
                  (qok (if (< qpdf-checked 10)
                           (progn (incf qpdf-checked) (run-qpdf-check out-bytes))
                           t)))
              (and qok
                   (not (parsed-pdf-recovered-p doc))
                   (loop for onum in objnums
                         for p from 1
                         always (let ((f (parsed-pdf-get-object doc onum :decode-stream t)))
                                  (and (pdf-stream-p f)
                                       (pdf-equal (pdf-dict-get (pdf-stream-dict f) "Subtype")
                                                  (pdf-name "Form"))
                                       (pdf-equal (pdf-dict-get (pdf-stream-dict f) "PTEX.PageNumber")
                                                  (pdf-int p))))))))))))))
