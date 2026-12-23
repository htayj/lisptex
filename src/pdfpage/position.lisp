(in-package #:lisptex.pdfpage)

(defun offset-position (direction reference-x reference-y h v)
  "The page position of list coordinates (H, V) in a box with DIRECTION whose origin is given."
  (declare (type direction direction) (type position-sp reference-x reference-y h v))
  (ecase direction
    (:tlt (values (+ reference-x h) (- reference-y v)))
    (:trt (values (- reference-x h) (- reference-y v)))
    (:ltl (values (+ reference-x v) (- reference-y h)))
    (:rtt (values (- reference-x v) (- reference-y h)))))

(declaim (inline to-raster))
(defun to-raster (w sp)
  (declare (type position-sp sp))
  (round-double (* (coerce sp 'double-float) (page-writer-raster-per-sp w))))

(declaim (inline array-adjustment))
(defun array-adjustment (w target)
  (declare (type fixnum target))
  (- (the fixnum (values (truncate (the fixnum (- target (page-writer-advance w))) 10)))))

(defun calculate-position (w x y)
  "Prepare the movement to (X, Y) in the current mode; true if one is needed."
  (declare (type page-writer w) (type position-sp x y) (optimize speed))
  (ecase (page-writer-mode w)
    (:page
     (let ((h (to-raster w x)) (v (to-raster w y)))
       (setf (page-writer-cm-h w) (the fixnum (- h (page-writer-pdf-h w)))
             (page-writer-cm-v w) (the fixnum (- v (page-writer-pdf-v w))))
       (or (/= h (page-writer-pdf-h w)) (/= v (page-writer-pdf-v w)))))
    (:text
     (let ((h (to-raster w x)) (v (to-raster w y)))
       (setf (page-writer-tm-h w) (the fixnum (- h (page-writer-text-h w)))
             (page-writer-tm-v w) (the fixnum (- v (page-writer-text-v w))))
       (or (/= h (page-writer-pdf-h w)) (/= v (page-writer-pdf-v w)))))
    ((:array :string)
     (let ((k1 (page-writer-raster-per-sp w))
           (k2 (page-writer-glyph-per-raster w)))
       (ecase (page-writer-writing-mode w)
         (:horizontal
          (let ((h (round-double (* (- (* (coerce x 'double-float) k1)
                                       (coerce (page-writer-array-h w) 'double-float))
                                    k2)))
                (v (to-raster w y)))
            (setf (page-writer-adjustment w) (array-adjustment w h)
                  (page-writer-tm-v w) (the fixnum (- v (page-writer-text-v w))))
            (or (/= 0 (page-writer-adjustment w)) (/= v (page-writer-pdf-v w)))))
         (:vertical
          (let ((h (to-raster w x))
                (v (round-double (* (- (coerce (page-writer-array-v w) 'double-float)
                                       (* (coerce y 'double-float) k1))
                                    k2))))
            (setf (page-writer-tm-h w) (the fixnum (- h (page-writer-text-h w)))
                  (page-writer-adjustment w) (array-adjustment w v))
            (or (/= 0 (page-writer-adjustment w)) (/= h (page-writer-pdf-h w))))))))))

(defun put-cm (w a b c d digits)
  (loop for n of-type fixnum in (list a b c d)
        do (put-number w n digits)
           (put-byte w 32))
  (put-number w (page-writer-cm-h w) (page-writer-decimal-digits w))
  (put-byte w 32)
  (put-number w (page-writer-cm-v w) (page-writer-decimal-digits w))
  (put-text w (format nil " cm~%")))

(defun move-temporarily (w x y)
  (when (calculate-position w x y)
    (put-cm w 1 0 0 1 0)
    t))

(defun move-page-origin (w x y)
  (when (move-temporarily w x y)
    (incf (page-writer-pdf-h w) (page-writer-cm-h w))
    (incf (page-writer-pdf-v w) (page-writer-cm-v w)))
  nil)

(defun begin-text (w)
  (setf (page-writer-text-h w) (page-writer-pdf-h w)
        (page-writer-text-v w) (page-writer-pdf-v w)
        (page-writer-mode w) :text
        (page-writer-need-font-p w) t
        (page-writer-line-width w) 0
        (page-writer-render-mode w) 0)
  (put-text w (format nil "BT~%")))

(defun end-text (w)
  (when (page-writer-line-width-set-p w)
    (put-text w (format nil "0 w~%"))
    (setf (page-writer-line-width-set-p w) nil))
  (when (page-writer-render-mode-set-p w)
    (put-text w (format nil "0 Tr~%"))
    (setf (page-writer-render-mode-set-p w) nil))
  (put-text w (format nil "ET~%"))
  (setf (page-writer-pdf-h w) (page-writer-text-h w)
        (page-writer-pdf-v w) (page-writer-text-v w)
        (page-writer-mode w) :page))

(defun begin-array (w)
  (setf (page-writer-array-h w) (page-writer-pdf-h w)
        (page-writer-array-v w) (page-writer-pdf-v w)
        (page-writer-advance w) 0
        (page-writer-mode w) :array)
  (put-byte w 91))

(defun end-array (w)
  (put-text w (format nil "]TJ~%"))
  (setf (page-writer-pdf-h w) (page-writer-array-h w)
        (page-writer-pdf-v w) (page-writer-array-v w)
        (page-writer-mode w) :text))

(defun begin-string (w wide-p)
  (setf (page-writer-hex-p w) wide-p
        (page-writer-mode w) :string)
  (put-byte w (if wide-p 60 40)))

(defun end-string (w)
  (put-byte w (if (page-writer-hex-p w) 62 41))
  (setf (page-writer-hex-p w) nil
        (page-writer-mode w) :array))

(defun leave-array (w)
  (when (eq (page-writer-mode w) :string)
    (end-string w))
  (when (eq (page-writer-mode w) :array)
    (end-array w)))

(defun enter-page-mode (w)
  (leave-array w)
  (when (eq (page-writer-mode w) :text)
    (end-text w)))

(defun enter-text-mode (w)
  (cond ((eq (page-writer-mode w) :page)
         (move-page-origin w 0 0)
         (begin-text w))
        (t (leave-array w))))

(defun enter-font-mode (w)
  (enter-page-mode w)
  (move-page-origin w 0 0))
