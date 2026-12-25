(in-package #:lisptex.pdfimage)

(defstruct scaled-whd
  (wd +null-flag+ :type scaled)
  (ht +null-flag+ :type scaled)
  (dp +null-flag+ :type scaled))

(declaim (inline running-dimension-p))
(defun running-dimension-p (v)
  (declare (type integer v))
  (= v +null-flag+))

(defstruct (image-context (:constructor %make-image-context))
  (gamma 1000 :type (integer 0 1000000))
  (image-gamma 2200 :type (integer 0 1000000))
  (image-apply-gamma 0 :type (integer 0 1))
  (image-hicolor 0 :type (integer 0 1))
  (image-resolution 0 :type (integer 0 65535))
  (image-add-filename 0 :type integer)
  (suppress-optional-info 0 :type integer)
  (recompress 0 :type (integer 0 1))
  (ptex-prefix nil :type boolean)
  (pdf-major-version 1 :type (integer 1 9))
  (pdf-minor-version 7 :type (integer 0 9))
  (inclusion-error-level 0 :type integer)
  (ignore-unknown-images nil :type boolean)
  (pagebox :crop :type keyword)
  (find-file-hook nil :type (or null function))
  (content-hook nil :type (or null function))
  (warning-hook nil :type (or null function))
  (ximage-count 0 :type fixnum)
  (epdf-docs (make-hash-table :test #'equal) :type hash-table)
  (jbig2-files (make-hash-table :test #'equal) :type hash-table))

(defun make-image-context (&key (gamma 1000)
                                (image-gamma 2200)
                                (image-apply-gamma 0)
                                (image-hicolor 0)
                                (image-resolution 0)
                                (image-add-filename 0)
                                (suppress-optional-info 0)
                                (recompress 0)
                                (ptex-prefix nil)
                                (pdf-major-version 1)
                                (pdf-minor-version 7)
                                (inclusion-error-level 0)
                                (ignore-unknown-images nil)
                                (pagebox :crop)
                                (find-file-hook nil)
                                (content-hook nil)
                                (warning-hook nil))
  "WARNING-HOOK gets the tag and text of each warning. CONTENT-HOOK gets the contents of a page of
another PDF file that is recompressed and returns what to write in their place."
  (%make-image-context
   :gamma (fix-int gamma 0 1000000)
   :image-gamma (fix-int image-gamma 0 1000000)
   :image-apply-gamma (fix-int image-apply-gamma 0 1)
   :image-hicolor (fix-int image-hicolor 0 1)
   :image-resolution (fix-int image-resolution 0 65535)
   :image-add-filename image-add-filename
   :suppress-optional-info suppress-optional-info
   :recompress (fix-int recompress 0 1)
   :ptex-prefix (not (null ptex-prefix))
   :pdf-major-version pdf-major-version
   :pdf-minor-version pdf-minor-version
   :inclusion-error-level inclusion-error-level
   :ignore-unknown-images (not (null ignore-unknown-images))
   :pagebox pagebox
   :find-file-hook find-file-hook
   :content-hook content-hook
   :warning-hook warning-hook))

(defun warn-about-image (context tag control &rest arguments)
  (let ((hook (image-context-warning-hook context)))
    (when hook (funcall hook tag (apply #'format nil control arguments)))))

(defstruct (image-dict (:constructor %make-image-dict))
  (objnum 0 :type fixnum)
  (index -1 :type fixnum)
  (width +null-flag+ :type scaled)
  (height +null-flag+ :type scaled)
  (depth +null-flag+ :type scaled)
  (transform 0 :type fixnum)
  (xsize 0 :type fixnum)
  (ysize 0 :type fixnum)
  (xorig 0 :type fixnum)
  (yorig 0 :type fixnum)
  (xres 0 :type fixnum)
  (yres 0 :type fixnum)
  (rotation 0 :type fixnum)
  (orientation 0 :type fixnum)
  (colorspace 0 :type fixnum)
  (group-ref 0 :type fixnum)
  (total-pages 0 :type fixnum)
  (page-num 1 :type fixnum)
  (page-name nil :type (or null string))
  (filename nil :type (or null string))
  (visible-filename nil :type (or null string))
  (filepath nil :type (or null string))
  (attr nil :type (or null string))
  (user-password nil :type (or null string))
  (owner-password nil :type (or null string))
  (image-type :none :type keyword)
  (procset 0 :type fixnum)
  (color-depth 0 :type fixnum)
  (pagebox :media :type keyword)
  (bbox (make-array 4 :element-type 'scaled :initial-element 0) :type (simple-array scaled (4)))
  (bbox-set-p nil :type boolean)
  (group-p nil :type boolean)
  (state :new :type (member :new :filescanned :referred :outimg :scheduled :written))
  (keepopen nil :type boolean)
  (nolength nil :type boolean)
  (notype nil :type boolean)
  (nobbox nil :type boolean)
  (errorlevel 0 :type fixnum)
  (pdf-major-version 1 :type fixnum)
  (pdf-minor-version 7 :type fixnum)
  (stream-data nil :type (or null octet-vector))
  (format-data nil)
  (raw-bytes nil :type (or null octet-vector)))

(defun new-image-dict (&optional context)
  (let ((d (%make-image-dict)))
    (when context
      (setf (image-dict-errorlevel d) (image-context-inclusion-error-level context)
            (image-dict-pdf-major-version d) (image-context-pdf-major-version context)
            (image-dict-pdf-minor-version d) (image-context-pdf-minor-version context)))
    d))

(defstruct (image (:constructor %make-image) (:copier nil))
  (width +null-flag+ :type scaled)
  (height +null-flag+ :type scaled)
  (depth +null-flag+ :type scaled)
  (transform 0 :type fixnum)
  (dict nil :type (or null image-dict)))

(defun dict-state-rank (state)
  (ecase state
    (:new 0)
    (:filescanned 1)
    (:referred 2)
    (:outimg 3)
    (:scheduled 4)
    (:written 5)))

(defun dict-read-only-p (dict)
  (>= (dict-state-rank (image-dict-state dict)) 1))

(defun normalize-pagebox (val)
  (cond
    ((null val) :media)
    ((keywordp val)
     (if (member val '(:none :media :crop :bleed :trim :art))
         val
         :media))
    ((stringp val)
     (let ((s (string-downcase val)))
       (cond
         ((or (string= s "media") (string= s "mediabox")) :media)
         ((or (string= s "crop") (string= s "cropbox")) :crop)
         ((or (string= s "bleed") (string= s "bleedbox")) :bleed)
         ((or (string= s "trim") (string= s "trimbox")) :trim)
         ((or (string= s "art") (string= s "artbox")) :art)
         ((string= s "none") :none)
         (t :media))))
    ((integerp val)
     (case val
       (0 :none)
       (1 :media)
       (2 :crop)
       (3 :bleed)
       (4 :trim)
       (5 :art)
       (otherwise :media)))
    (t (error 'image-error :message (format nil "Invalid pagebox value: ~S" val)))))

(defun image-valid-types ()
  '(:none :pdf :png :jpg :jp2 :jbig2 :pdfstream :pdfmemstream))

(defun image-valid-boxes ()
  '(:none :media :crop :bleed :trim :art))

(defun image-valid-fields ()
  '(:width :height :depth :transform :filename :filepath :visiblefilename
    :userpassword :ownerpassword :attr :page :pages :xsize :ysize :xres :yres
    :rotation :orientation :colorspace :colordepth :imagetype :pagebox :bbox
    :objnum :index :stream :keepopen :nolength :notype :nobbox))

(defun image-dict-of (img)
  (declare (type image img))
  (image-dict img))

(defun image-effective-xsize (img)
  (let ((d (image-dict img)))
    (if (logbitp 0 (image-dict-rotation d))
        (image-dict-ysize d)
        (image-dict-xsize d))))

(defun image-effective-ysize (img)
  (let ((d (image-dict img)))
    (if (logbitp 0 (image-dict-rotation d))
        (image-dict-xsize d)
        (image-dict-ysize d))))

(defun image-effective-bbox (img)
  (let ((d (image-dict img)))
    (unless (image-dict-bbox-set-p d)
      (let ((bb (image-dict-bbox d)))
        (setf (aref bb 0) (image-dict-xorig d)
              (aref bb 1) (image-dict-yorig d)
              (aref bb 2) (+ (image-dict-xorig d) (image-dict-xsize d))
              (aref bb 3) (+ (image-dict-yorig d) (image-dict-ysize d)))))
    (let ((bb (image-dict-bbox d)))
      (list (aref bb 0) (aref bb 1) (aref bb 2) (aref bb 3)))))

(defun image-set-field (img key value)
  (declare (type image img))
  (let ((d (image-dict img)))
    (unless d
      (error 'image-error :message "Image has no dictionary"))
    (flet ((check-writable (name)
             (when (dict-read-only-p d)
               (error 'image-error :message (format nil "img.~A is now read-only" name)))))
      (ecase key
        (:width
         (setf (image-width img) (if (null value) +null-flag+ (do-zround value))))
        (:height
         (setf (image-height img) (if (null value) +null-flag+ (do-zround value))))
        (:depth
         (setf (image-depth img) (if (null value) +null-flag+ (do-zround value))))
        (:transform
         (setf (image-transform img) (the fixnum value)))
        (:filename
         (check-writable "filename")
         (unless (eq (image-dict-image-type d) :pdfstream)
           (setf (image-dict-filename d) (if (pathnamep value) (namestring value) value))))
        (:visiblefilename
         (check-writable "visiblefilename")
         (if (eq (image-dict-image-type d) :pdfstream)
             (setf (image-dict-visible-filename d) nil)
             (setf (image-dict-visible-filename d) value)))
        (:userpassword
         (check-writable "userpassword")
         (setf (image-dict-user-password d)
               (if (eq (image-dict-image-type d) :pdfstream) nil value)))
        (:ownerpassword
         (check-writable "ownerpassword")
         (setf (image-dict-owner-password d)
               (if (eq (image-dict-image-type d) :pdfstream) nil value)))
        (:attr
         (check-writable "attr")
         (setf (image-dict-attr d) value))
        (:page
         (check-writable "page")
         (cond
           ((stringp value)
            (setf (image-dict-page-name d) value
                  (image-dict-page-num d) 0))
           ((integerp value)
            (setf (image-dict-page-num d) value
                  (image-dict-page-name d) nil))
           (t (error 'image-error :message "img.page needs integer or string value"))))
        (:colorspace
         (check-writable "colorspace")
         (setf (image-dict-colorspace d) (if (null value) 0 (the fixnum value))))
        (:pagebox
         (check-writable "pagebox")
         (setf (image-dict-pagebox d) (normalize-pagebox value)))
        (:keepopen
         (check-writable "keepopen")
         (setf (image-dict-keepopen d) (not (null value))))
        (:nolength
         (setf (image-dict-nolength d) (not (null value))))
        (:notype
         (setf (image-dict-notype d) (not (null value))))
        (:nobbox
         (setf (image-dict-nobbox d) (not (null value))))
        (:bbox
         (check-writable "bbox")
         (unless (and (typep value 'sequence) (= (length value) 4))
           (error 'image-error :message "img.bbox must be a 4-element sequence"))
         (let ((bb (image-dict-bbox d)))
           (dotimes (i 4)
             (setf (aref bb i) (do-zround (elt value i)))))
         (setf (image-dict-bbox-set-p d) t))
        (:stream
         (when (image-dict-filename d)
           (error 'image-error :message "img.stream cannot be used with img.filename"))
         (check-writable "stream")
         (let ((bytes (etypecase value
                        (octet-vector (copy-seq value))
                        (string (ascii-octets value)))))
           (setf (image-dict-stream-data d) bytes
                 (image-dict-image-type d) :pdfstream)))))
    img))

(defun image-get-field (img key)
  (declare (type image img))
  (let ((d (image-dict img)))
    (unless d
      (error 'image-error :message "Image has no dictionary"))
    (ecase key
      (:width (if (running-dimension-p (image-width img)) nil (image-width img)))
      (:height (if (running-dimension-p (image-height img)) nil (image-height img)))
      (:depth (if (running-dimension-p (image-depth img)) nil (image-depth img)))
      (:transform (image-transform img))
      (:filename (let ((s (image-dict-filename d))) (if (and s (> (length s) 0)) s nil)))
      (:filepath (let ((s (image-dict-filepath d))) (if (and s (> (length s) 0)) s nil)))
      (:visiblefilename (let ((s (image-dict-visible-filename d))) (if (and s (> (length s) 0)) s nil)))
      (:userpassword (let ((s (image-dict-user-password d))) (if (and s (> (length s) 0)) s nil)))
      (:ownerpassword (let ((s (image-dict-owner-password d))) (if (and s (> (length s) 0)) s nil)))
      (:attr (let ((s (image-dict-attr d))) (if (and s (> (length s) 0)) s nil)))
      (:page (let ((pn (image-dict-page-name d)))
               (if (and pn (> (length pn) 0)) pn (image-dict-page-num d))))
      (:pages (image-dict-total-pages d))
      (:xsize (image-effective-xsize img))
      (:ysize (image-effective-ysize img))
      (:xres (image-dict-xres d))
      (:yres (image-dict-yres d))
      (:rotation (image-dict-rotation d))
      (:orientation (image-dict-orientation d))
      (:colorspace (if (zerop (image-dict-colorspace d)) nil (image-dict-colorspace d)))
      (:colordepth (if (zerop (image-dict-color-depth d)) nil (image-dict-color-depth d)))
      (:imagetype (let ((tp (image-dict-image-type d))) (if (eq tp :none) nil tp)))
      (:pagebox (image-dict-pagebox d))
      (:bbox (image-effective-bbox img))
      (:objnum (if (zerop (image-dict-objnum d)) nil (image-dict-objnum d)))
      (:index (if (<= (image-dict-index d) 0) nil (image-dict-index d)))
      (:stream (if (and (eq (image-dict-image-type d) :pdfstream)
                        (image-dict-stream-data d)
                        (> (length (image-dict-stream-data d)) 0))
                   (image-dict-stream-data d)
                   nil))
      (:keepopen (image-dict-keepopen d))
      (:nolength (image-dict-nolength d))
      (:notype (image-dict-notype d))
      (:nobbox (image-dict-nobbox d)))))

(defun new-image (context &key width height depth (transform 0)
                               filename visiblefilename
                               userpassword ownerpassword
                               attr (page 1 page-p)
                               colorspace (pagebox :media pagebox-p)
                               bbox stream
                               keepopen nolength notype nobbox)
  (let* ((d (new-image-dict context))
         (im (%make-image :dict d)))
    (when width (image-set-field im :width width))
    (when height (image-set-field im :height height))
    (when depth (image-set-field im :depth depth))
    (setf (image-transform im) transform)
    (when filename (image-set-field im :filename filename))
    (when visiblefilename (image-set-field im :visiblefilename visiblefilename))
    (when userpassword (image-set-field im :userpassword userpassword))
    (when ownerpassword (image-set-field im :ownerpassword ownerpassword))
    (when attr (image-set-field im :attr attr))
    (when page-p (image-set-field im :page page))
    (when colorspace (image-set-field im :colorspace colorspace))
    (when pagebox-p (image-set-field im :pagebox pagebox))
    (when bbox (image-set-field im :bbox bbox))
    (when stream (image-set-field im :stream stream))
    (when keepopen (image-set-field im :keepopen keepopen))
    (when nolength (image-set-field im :nolength nolength))
    (when notype (image-set-field im :notype notype))
    (when nobbox (image-set-field im :nobbox nobbox))
    im))

(defun copy-image (img &optional (scale 1.0d0))
  (declare (type image img)
           (type real scale))
  (let ((s (coerce scale 'double-float))
        (b (%make-image :dict (image-dict img)
                        :transform (image-transform img))))
    (unless (running-dimension-p (image-width img))
      (setf (image-width b) (do-zround (* (image-width img) s))))
    (unless (running-dimension-p (image-height img))
      (setf (image-height b) (do-zround (* (image-height img) s))))
    (unless (running-dimension-p (image-depth img))
      (setf (image-depth b) (do-zround (* (image-depth img) s))))
    b))

(defun tex-scale (nat tex)
  (declare (type scaled-whd nat tex))
  (let ((twd (scaled-whd-wd tex))
        (tht (scaled-whd-ht tex))
        (tdp (scaled-whd-dp tex))
        (nwd (scaled-whd-wd nat))
        (nht (scaled-whd-ht nat))
        (ndp (scaled-whd-dp nat)))
    (cond
      ((and (not (running-dimension-p twd))
            (not (running-dimension-p tht))
            (not (running-dimension-p tdp)))
       (make-scaled-whd :wd twd :ht tht :dp tdp))
      ((not (running-dimension-p twd))
       (cond
         ((not (running-dimension-p tht))
          (make-scaled-whd :wd twd
                           :ht tht
                           :dp (ext-xn-over-d tht ndp nht)))
         ((not (running-dimension-p tdp))
          (make-scaled-whd :wd twd
                           :ht (- (ext-xn-over-d twd (+ nht ndp) nwd) tdp)
                           :dp tdp))
         (t
          (make-scaled-whd :wd twd
                           :ht (ext-xn-over-d twd nht nwd)
                           :dp (ext-xn-over-d twd ndp nwd)))))
      ((not (running-dimension-p tht))
       (if (not (running-dimension-p tdp))
           (make-scaled-whd :wd (ext-xn-over-d (+ tht tdp) nwd (+ nht ndp))
                            :ht tht
                            :dp tdp)
           (make-scaled-whd :wd (ext-xn-over-d tht nwd nht)
                            :ht tht
                            :dp (ext-xn-over-d tht ndp nht))))
      ((not (running-dimension-p tdp))
       (make-scaled-whd :wd nwd
                        :ht (- nht (- tdp ndp))
                        :dp tdp))
      (t
       (make-scaled-whd :wd nwd :ht nht :dp ndp)))))

(defun pdf-like-image-type-p (type)
  (member type '(:pdf :pdfmemstream :pdfstream)))

(defun scale-image (idict alt-rule transform &optional (default-resolution 0))
  (declare (type image-dict idict)
           (type scaled-whd alt-rule)
           (type fixnum transform default-resolution))
  (let ((nat (make-scaled-whd :wd 0 :ht 0 :dp 0)))
    (if (image-dict-nobbox idict)
        (if (image-dict-bbox-set-p idict)
            (let* ((bb (image-dict-bbox idict))
                   (x (- (aref bb 2) (aref bb 0)))
                   (y (- (aref bb 3) (aref bb 1))))
              (setf (image-dict-xsize idict) x
                    (image-dict-ysize idict) y
                    (image-dict-xorig idict) (aref bb 0)
                    (image-dict-yorig idict) (aref bb 1)
                    (scaled-whd-wd nat) x
                    (scaled-whd-ht nat) y))
            (error 'image-error :message "use boundingbox to pass dimensions"))
        (let ((x 0)
              (y 0)
              (xr (image-dict-xres idict))
              (yr (image-dict-yres idict)))
          (if (and (pdf-like-image-type-p (image-dict-image-type idict))
                   (image-dict-bbox-set-p idict))
              (let ((bb (image-dict-bbox idict)))
                (setf x (- (aref bb 2) (aref bb 0))
                      y (- (aref bb 3) (aref bb 1))
                      (image-dict-xsize idict) x
                      (image-dict-ysize idict) y
                      (image-dict-xorig idict) (aref bb 0)
                      (image-dict-yorig idict) (aref bb 1)))
              (setf x (image-dict-xsize idict)
                    y (image-dict-ysize idict)))
          (when (or (<= x 0) (<= y 0) (< xr 0) (< yr 0))
            (error 'image-error
                   :message "invalid image dimensions"))
          (when (or (> xr 65535) (> yr 65535))
            (setf xr 0 yr 0))
          (when (logbitp 0 (- transform (image-dict-rotation idict)))
            (rotatef x y)
            (rotatef xr yr))
          (if (pdf-like-image-type-p (image-dict-image-type idict))
              (setf (scaled-whd-wd nat) x
                    (scaled-whd-ht nat) y)
              (let ((def-res (fix-int default-resolution 0 65535)))
                (when (and (> def-res 0) (or (zerop xr) (zerop yr)))
                  (setf xr def-res yr def-res))
                (if (and (> xr 0) (> yr 0))
                    (setf (scaled-whd-wd nat) (ext-xn-over-d +one-hundred-inch+ x (* 100 xr))
                          (scaled-whd-ht nat) (ext-xn-over-d +one-hundred-inch+ y (* 100 yr)))
                    (setf (scaled-whd-wd nat) (ext-xn-over-d +one-hundred-inch+ x 7200)
                          (scaled-whd-ht nat) (ext-xn-over-d +one-hundred-inch+ y 7200)))))))
    (tex-scale nat alt-rule)))

(defun compute-image-placement (idict dim transform pos-h pos-v)
  (declare (type image-dict idict)
           (type scaled-whd dim)
           (type fixnum transform pos-h pos-v))
  (let ((a0 1.0d6)
        (a1 0.0d0)
        (a2 0.0d0)
        (a3 1.0d6)
        (xoff 0.0d0)
        (yoff 0.0d0)
        (r 4))
    (if (pdf-like-image-type-p (image-dict-image-type idict))
        (setf a0 (/ a0 (coerce (image-dict-xsize idict) 'double-float))
              a3 (/ a3 (coerce (image-dict-ysize idict) 'double-float))
              xoff (/ (coerce (image-dict-xorig idict) 'double-float)
                      (coerce (image-dict-xsize idict) 'double-float))
              yoff (/ (coerce (image-dict-yorig idict) 'double-float)
                      (coerce (image-dict-ysize idict) 'double-float))
              r 6)
        (setf a0 (/ a0 (coerce +one-hundred-bp+ 'double-float))
              a3 a0
              xoff 0.0d0
              yoff 0.0d0
              r 4))
    (when (> (logand transform 7) 3)
      (setf a0 (- a0)
            xoff (- xoff)))
    (ecase (logand (+ transform (image-dict-rotation idict)) 3)
      (0 nil)
      (1 (let ((tmp yoff))
           (setf a1 a0
                 a2 (- a3)
                 a3 0.0d0
                 a0 0.0d0
                 yoff xoff
                 xoff (- tmp))))
      (2 (setf a0 (- a0)
               a3 (- a3)
               xoff (- xoff)
               yoff (- yoff)))
      (3 (let ((tmp yoff))
           (setf a1 (- a0)
                 a2 a3
                 a3 0.0d0
                 a0 0.0d0
                 yoff (- xoff)
                 xoff tmp))))
    (let* ((wd (coerce (scaled-whd-wd dim) 'double-float))
           (htdp (coerce (+ (scaled-whd-ht dim) (scaled-whd-dp dim)) 'double-float))
           (xoff (* xoff wd))
           (yoff (* yoff htdp))
           (a0 (* a0 wd))
           (a1 (* a1 htdp))
           (a2 (* a2 wd))
           (a3 (* a3 htdp))
           (a4 (- (coerce pos-h 'double-float) xoff))
           (a5 (- (coerce pos-v 'double-float) yoff))
           (k (+ transform (image-dict-rotation idict))))
      (when (> (logand transform 7) 3)
        (incf k))
      (ecase (logand k 3)
        (0 nil)
        (1 (incf a4 wd))
        (2 (incf a4 wd) (incf a5 htdp))
        (3 (incf a5 htdp)))
      (let ((scale (expt 10.0d0 r))
            (cm (make-array 6 :element-type 'double-float)))
        (setf (aref cm 0) (/ (coerce (c-round a0) 'double-float) scale)
              (aref cm 1) (/ (coerce (c-round a1) 'double-float) scale)
              (aref cm 2) (/ (coerce (c-round a2) 'double-float) scale)
              (aref cm 3) (/ (coerce (c-round a3) 'double-float) scale)
              (aref cm 4) (sp-to-bp (c-round a4))
              (aref cm 5) (sp-to-bp (c-round a5)))
        (values cm r)))))

(defparameter *header-jpg* (make-array 2 :element-type 'octet :initial-contents '(#xFF #xD8)))
(defparameter *header-png* (make-array 8 :element-type 'octet
                                         :initial-contents '(#x89 #x50 #x4E #x47 #x0D #x0A #x1A #x0A)))
(defparameter *header-jbig2* (make-array 8 :element-type 'octet
                                           :initial-contents '(#x97 #x4A #x42 #x32 #x0D #x0A #x1A #x0A)))
(defparameter *header-jp2* (make-array 4 :element-type 'octet :initial-contents '(#x6A #x50 #x20 #x20)))
(defparameter *header-pdf* (make-array 5 :element-type 'octet :initial-contents '(#x25 #x50 #x44 #x46 #x2D)))
(defparameter *pdf-memstream-prefix* "data:application/pdf,")

(defun pdf-memstream-uri-p (str)
  (and (stringp str)
       (>= (length str) (length *pdf-memstream-prefix*))
       (string= str *pdf-memstream-prefix* :end1 (length *pdf-memstream-prefix*))))

(defun detect-image-type-by-header (bytes-or-path)
  (when (and (stringp bytes-or-path) (pdf-memstream-uri-p bytes-or-path))
    (return-from detect-image-type-by-header :pdfmemstream))
  (let ((header
          (etypecase bytes-or-path
            (octet-vector bytes-or-path)
            ((or string pathname)
             (handler-case
                 (with-open-file (in bytes-or-path :direction :input :element-type 'octet)
                   (let ((buf (make-array 8 :element-type 'octet)))
                     (let ((n (read-sequence buf in)))
                       (when (< n 8)
                         (error 'image-read-error
                                :message (format nil "Image file '~A' is too short (~D bytes)" bytes-or-path n)))
                       buf)))
               (error (e)
                 (error 'image-read-error
                        :message (format nil "Reading image file '~A' failed: ~A" bytes-or-path e))))))))
    (when (< (length header) 8)
      (return-from detect-image-type-by-header :none))
    (cond
      ((match-prefix-p header 0 *header-jpg*) :jpg)
      ((match-prefix-p header 4 *header-jp2*) :jp2)
      ((match-prefix-p header 0 *header-png*) :png)
      ((match-prefix-p header 0 *header-jbig2*) :jbig2)
      ((match-prefix-p header 0 *header-pdf*) :pdf)
      (t :none))))

(defun detect-image-type-by-extension (filename)
  (when (or (null filename) (zerop (length filename)))
    (return-from detect-image-type-by-extension :none))
  (let ((dot (position #\. filename :from-end t)))
    (unless dot
      (return-from detect-image-type-by-extension :none))
    (let ((ext (string-downcase (subseq filename dot))))
      (cond
        ((string= ext ".png") :png)
        ((or (string= ext ".jpg") (string= ext ".jpeg")) :jpg)
        ((string= ext ".jp2") :jp2)
        ((or (string= ext ".jbig2") (string= ext ".jb2")) :jbig2)
        ((string= ext ".pdf") :pdf)
        (t :none)))))

(defun detect-image-type (filepath &optional filename)
  (let ((by-hdr (detect-image-type-by-header filepath)))
    (if (not (eq by-hdr :none))
        by-hdr
        (detect-image-type-by-extension (or filename (if (pathnamep filepath) (namestring filepath) filepath))))))

(defun pdf-prefix-name (context underscore-name dot-name)
  (if (and context (image-context-ptex-prefix context))
      underscore-name
      dot-name))

(defun escape-file-name (name)
  "convertStringToPDFString"
  (with-output-to-string (out)
    (loop for c across (sb-ext:string-to-octets name :external-format :utf-8)
          for char = (code-char c)
          do (cond ((not (<= 33 c 126)) (format out "\\~3,'0o" c))
                   ((find char "()\\") (format out "\\~a" char))
                   (t (write-char char out))))))

(defun add-file-name (tokens context idict)
  "pdf_dict_add_img_filename: only included PDF pages have an entry for the file name. An empty
visible name prevents it. Without ptexprefix LuaTeX 1.22 uses the key of the info dictionary."
  (when (and (plusp (image-context-image-add-filename context))
             (zerop (logand (image-context-suppress-optional-info context)
                            +suppress-ptex-filename+))
             (member (image-dict-image-type idict) '(:pdf :pdfmemstream)))
    (let ((name (or (image-dict-visible-filename idict) (image-dict-filepath idict))))
      (when (plusp (length name))
        (add-name-token tokens (pdf-prefix-name context "PTEX_FileName" "PTEX.InfoDict"))
        (add-raw-token tokens (format nil "(~a)" (escape-file-name name)))))))

(defun call-with-image-tokens (writer idict type function)
  (write-tokens-object writer (image-dict-objnum idict) nil
                       (lambda (tokens)
                         (open-dictionary tokens)
                         (when type
                           (add-entry-tokens tokens "Type" :name "XObject" "Subtype" :name type))
                         (funcall function tokens))))

(defmacro with-image-tokens ((tokens writer idict &optional (type "Image")) &body body)
  "Write the object of IDICT, a dictionary that BODY finishes with FINISH-TOKENS-STREAM."
  `(call-with-image-tokens ,writer ,idict ,type (lambda (,tokens) ,@body)))

(defun add-color-space (tokens idict name)
  "The color space the user wants, or the device color space NAME. Whether it is the latter."
  (let ((number (image-dict-colorspace idict)))
    (cond ((zerop number) (add-entry-tokens tokens "ColorSpace" :name name) t)
          (t (add-entry-tokens tokens "ColorSpace" :reference number) nil))))
