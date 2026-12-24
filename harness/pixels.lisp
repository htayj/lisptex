(in-package :lisptex.harness)

(defstruct raster
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (channels 1 :type (member 1 3))
  (samples nil :type octets))

(defparameter *renderings* '((72 :rgb) (72 :gray) (300 :rgb) (300 :gray))
  "Resolution and colour space of every rendering of a page, the cheapest first.")

(defparameter *raster-page-limit*
  (parse-integer (or (uiop:getenvp "LISPTEX_HARNESS_PAGE_LIMIT") "200"))
  "Files with more pages are not rendered and so never have the verdict SAME-PIXELS.")

(defparameter *differing-page-limit* 3
  "Rendering stops after so many pages with other pixels.")

(defun read-raster (stream)
  "Read a binary PGM or PPM file as pdftoppm writes it."
  (labels ((field ()
             (with-output-to-string (output)
               (loop for octet = (read-byte stream)
                     until (member octet '(9 10 13 32))
                     do (write-char (code-char octet) output))))
           (number () (parse-integer (field))))
    (let* ((channels (if (string= "P6" (field)) 3 1))
           (width (number))
           (height (number))
           (samples (make-array (* width height channels) :element-type '(unsigned-byte 8))))
      (number)
      (unless (= (length samples) (read-sequence samples stream))
        (error "the image ends too early"))
      (make-raster :width width :height height :channels channels :samples samples))))

(defun render-page (path page resolution mode)
  (values (call-with-tool-output
           #'read-raster
           (append (list "pdftoppm" "-singlefile" "-r" (format nil "~D" resolution)
                         "-f" (format nil "~D" page) "-l" (format nil "~D" page))
                   (when (eq mode :gray) '("-gray"))
                   (list path)))))

(defun same-size-p (left right)
  (and (= (raster-width left) (raster-width right))
       (= (raster-height left) (raster-height right))
       (= (raster-channels left) (raster-channels right))))

(defun differing-pixels (left right)
  "How many pixels of two rasters of the same size differ, and the box (LEFT TOP RIGHT BOTTOM) that
holds them."
  (let ((width (raster-width left))
        (channels (raster-channels left))
        (a (raster-samples left))
        (b (raster-samples right))
        (count 0)
        (min-x most-positive-fixnum) (min-y most-positive-fixnum) (max-x 0) (max-y 0))
    (declare (type octets a b) (type fixnum width count min-x min-y max-x max-y)
             (type (integer 1 3) channels) (optimize speed))
    (loop with index of-type fixnum = (or (mismatch a b) (length a))
          while (< index (length a))
          do (if (= (aref a index) (aref b index))
                 (incf index)
                 (let ((pixel (floor index channels)))
                   (declare (type fixnum pixel))
                   (multiple-value-bind (y x) (floor pixel width)
                     (declare (type fixnum x y))
                     (incf count)
                     (setf min-x (min min-x x) max-x (max max-x x)
                           min-y (min min-y y) max-y (max max-y y)))
                   (setf index (the fixnum (* channels (1+ pixel)))))))
    (values count (list min-x min-y max-x max-y))))

(defun write-difference-image (left right path)
  "Write a PPM file in which ink of LEFT alone is cyan, ink of RIGHT alone red and common ink gray."
  (flet ((gray (raster pixel)
           (let ((samples (raster-samples raster)))
             (if (= 1 (raster-channels raster))
                 (aref samples pixel)
                 (floor (+ (aref samples (* 3 pixel)) (aref samples (+ 1 (* 3 pixel)))
                           (aref samples (+ 2 (* 3 pixel))))
                        3)))))
    (let* ((pixels (* (raster-width left) (raster-height left)))
           (output (make-array (* 3 pixels) :element-type '(unsigned-byte 8))))
      (dotimes (pixel pixels)
        (let ((a (gray left pixel))
              (b (gray right pixel)))
          (setf (aref output (* 3 pixel)) a
                (aref output (+ 1 (* 3 pixel))) b
                (aref output (+ 2 (* 3 pixel))) b)))
      (write-file-octets path (concatenate 'octets
                                           (sb-ext:string-to-octets
                                            (format nil "P6~%~D ~D~%255~%" (raster-width left)
                                                    (raster-height left))
                                            :external-format :latin-1)
                                           output)))))

(defun compare-page-pixels (left right page image-name)
  "Descriptions of the renderings of PAGE that differ. IMAGE-NAME maps a name to a path for the
picture of the first difference."
  (let ((lines '()))
    (loop for (resolution mode) in *renderings*
          do (let ((a (render-page left page resolution mode))
                   (b (render-page right page resolution mode)))
               (if (same-size-p a b)
                   (multiple-value-bind (count box) (differing-pixels a b)
                     (when (plusp count)
                       (push (format nil "page ~D at ~D dpi ~(~A~): ~D of ~D pixels differ, within ~{~D,~D to ~D,~D~}"
                                     page resolution mode count
                                     (* (raster-width a) (raster-height a)) box)
                             lines)
                       (when (= 1 (length lines))
                         (let ((path (funcall image-name (format nil "page~D-~Ddpi.ppm" page resolution))))
                           (write-difference-image a b path)
                           (push (format nil "  picture: ~A" (uiop:native-namestring path)) lines)))))
                   (push (format nil "page ~D at ~D dpi ~(~A~): ~Dx~D / ~Dx~D pixels" page resolution
                                 mode (raster-width a) (raster-height a) (raster-width b)
                                 (raster-height b))
                         lines))))
    (nreverse lines)))

(defun compare-pixels (left right pages image-name)
  "Render every page of two PDF files of PAGES pages. Return what differs, NIL if nothing does."
  (if (> pages *raster-page-limit*)
      (list (format nil "not rendered: ~D pages, the limit is ~D" pages *raster-page-limit*))
      (loop with lines = '()
            with differing = 0
            for page from 1 to pages
            for found = (compare-page-pixels left right page image-name)
            do (when found
                 (setf lines (append lines found))
                 (when (and (= *differing-page-limit* (incf differing)) (< page pages))
                   (return (append lines (list (format nil "pages after ~D not rendered" page))))))
            finally (return lines))))
