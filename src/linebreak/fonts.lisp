(in-package :lisptex.linebreak)

(define-condition linebreak-error (error)
  ((module :initarg :module :reader linebreak-error-module)
   (message :initarg :message :reader linebreak-error-message))
  (:report (lambda (c s)
             (format s "~a: ~a" (linebreak-error-module c) (linebreak-error-message c)))))

(defun normal-error (module control &rest arguments)
  (error 'linebreak-error :module module :message (apply #'format nil control arguments)))

(defconstant +left-side+ 0)
(defconstant +right-side+ 1)

(defgeneric char-dimensions (fonts font char)
  (:documentation "Width, height and depth of CHAR in the font numbered FONT, zeros if the
character does not exist.")
  (:method (fonts font char) (declare (ignore fonts font char)) (values 0 0 0)))

(defgeneric font-quad (fonts font)
  (:method (fonts font) (declare (ignore fonts font)) 0))

(defgeneric char-protrusion (fonts font char side)
  (:documentation "\\lpcode or \\rpcode of CHAR.")
  (:method (fonts font char side) (declare (ignore fonts font char side)) 0))

(defgeneric char-expansion-factor (fonts font char)
  (:documentation "\\efcode of CHAR.")
  (:method (fonts font char) (declare (ignore fonts font char)) 0))

(defgeneric font-expansion (fonts font)
  (:documentation "Step, maximal stretch and maximal shrink of the font's expansion.")
  (:method (fonts font) (declare (ignore fonts font)) (values 0 0 0)))

(declaim (inline dir-horizontal-p))
(defun dir-horizontal-p (direction) (< direction 2))

(defun dirs-parallel-p (a b)
  (eq (dir-horizontal-p a) (dir-horizontal-p b)))

(defconstant +dir-ltl+ 2)
(defconstant +dir-rtt+ 3)

(defvar *glyph-dimensions-mode* 0 "\\glyphdimensionsmode")

(defun glyph-width (fonts glyph)
  (values (char-dimensions fonts (glyph-font glyph) (glyph-char glyph))))

(defun glyph-height (fonts glyph)
  (let ((h (nth-value 1 (char-dimensions fonts (glyph-font glyph) (glyph-char glyph))))
        (y (glyph-y-offset glyph))
        (mode *glyph-dimensions-mode*))
    (when (or (= mode 0) (= mode 1) (and (= mode 2) (> y 0)))
      (incf h y))
    (max h 0)))

(defun glyph-depth (fonts glyph)
  (let ((d (nth-value 2 (char-dimensions fonts (glyph-font glyph) (glyph-char glyph))))
        (y (glyph-y-offset glyph))
        (mode *glyph-dimensions-mode*))
    (when (or (and (= mode 0) (> y 0)) (= mode 1) (and (= mode 2) (< y 0)))
      (decf d y))
    (max d 0)))

(defun expanded-width (width expansion)
  (if (zerop expansion)
      width
      (values (arith:ext-xn-over-d width (+ 1000000 expansion) 1000000))))

(defun box-direction* (box)
  (max 0 (box-direction box)))

(defun pack-width (fonts current-direction node)
  "The width NODE, a glyph or a box, takes in a list set in CURRENT-DIRECTION."
  (cond ((glyph-p node)
         (if (dir-horizontal-p current-direction)
             (expanded-width (glyph-width fonts node) (glyph-expansion node))
             (+ (glyph-depth fonts node) (glyph-height fonts node))))
        ((dirs-parallel-p (box-direction* node) current-direction) (box-width node))
        (t (+ (box-depth node) (box-height node)))))

(defun pack-dimensions (fonts current-direction node)
  "Width, height and depth as LuaTeX's pack_width_height_depth."
  (let ((width (pack-width fonts current-direction node)))
    (flet ((halves (total) (let ((half (truncate total 2))) (values width half half))))
      (if (glyph-p node)
          (cond ((= current-direction +dir-rtt+) (halves (glyph-width fonts node)))
                ((= current-direction +dir-ltl+) (values width (glyph-width fonts node) 0))
                (t (values width (glyph-height fonts node) (glyph-depth fonts node))))
          (let ((direction (box-direction* node))
                (h (box-height node))
                (d (box-depth node)))
            (cond ((= current-direction +dir-rtt+)
                   (halves (if (dirs-parallel-p current-direction direction)
                               (+ h d)
                               (box-width node))))
                  ((or (and (dir-horizontal-p current-direction) (dir-horizontal-p direction))
                       (= current-direction direction))
                   (values width h d))
                  ((and (= current-direction +dir-ltl+) (= direction +dir-rtt+))
                   (values width d h))
                  (t (values width (box-width node) 0))))))))

(defun char-pw (fonts node side)
  "The protrusion of NODE into the margin on SIDE; zero unless NODE is a glyph."
  (if (glyph-p node)
      (let ((code (char-protrusion fonts (glyph-font node) (glyph-char node) side)))
        (if (zerop code)
            0
            (arith:round-xn-over-d (font-quad fonts (glyph-font node)) code 1000)))
      0))

(defun char-stretch (fonts glyph)
  (let* ((font (glyph-font glyph))
         (m (nth-value 1 (font-expansion fonts font))))
    (or (and (> m 0)
             (let ((ef (char-expansion-factor fonts font (glyph-char glyph))))
               (and (> ef 0)
                    (let* ((w (glyph-width fonts glyph))
                           (dw (- (arith:round-xn-over-d w (+ 1000 m) 1000) w)))
                      (and (> dw 0) (arith:round-xn-over-d dw ef 1000))))))
        0)))

(defun char-shrink (fonts glyph)
  (let* ((font (glyph-font glyph))
         (m (nth-value 2 (font-expansion fonts font))))
    (or (and (> m 0)
             (let ((ef (char-expansion-factor fonts font (glyph-char glyph))))
               (and (> ef 0)
                    (let* ((w (glyph-width fonts glyph))
                           (dw (- w (arith:round-xn-over-d w (- 1000 m) 1000))))
                      (and (> dw 0) (arith:round-xn-over-d dw ef 1000))))))
        0)))

(defun kern-expansion-amount (fonts kern previous-char limit sign)
  "LIMIT selects the stretch or shrink limit of a font; SIGN is 1 or -1."
  (let ((w (kern-width kern))
        (l previous-char)
        (r (node-next kern)))
    (if (or (zerop w) (null l) (not (eq (node-next l) kern)) (not (glyph-p l))
            (null r) (not (glyph-p r)))
        0
        (flet ((limit (glyph) (funcall limit fonts (glyph-font glyph)))
               (ef (glyph) (char-expansion-factor fonts (glyph-font glyph) (glyph-char glyph))))
          (let ((m (truncate (+ (limit l) (limit r)) 2)))
            (if (zerop m)
                0
                (let* ((d (arith:round-xn-over-d w (+ 1000 (* sign m)) 1000))
                       (e (truncate (+ (ef l) (ef r)) 2))
                       (difference (* sign (- d w))))
                  (if (= e 1000)
                      difference
                      (arith:round-xn-over-d difference e 1000)))))))))

(defun kern-stretch (fonts kern previous-char)
  (kern-expansion-amount fonts kern previous-char
                         (lambda (fonts font) (nth-value 1 (font-expansion fonts font))) 1))

(defun kern-shrink (fonts kern previous-char)
  (kern-expansion-amount fonts kern previous-char
                         (lambda (fonts font) (nth-value 2 (font-expansion fonts font))) -1))

(defun fix-expand-value (fonts font e)
  (multiple-value-bind (step stretch shrink) (font-expansion fonts font)
    (if (zerop e)
        0
        (let* ((negative (minusp e))
               (e (abs e))
               (limit (if negative shrink stretch)))
          (cond ((> e limit) (setf e limit))
                ((plusp (rem e step)) (setf e (* step (arith:round-xn-over-d e 1 step)))))
          (if negative (- e) e)))))

(defun substitute-font (fonts node ratio)
  "LuaTeX's do_subst_font: set the expansion of a glyph, or of the glyphs in a discretionary."
  (cond ((disc-p node)
         (dolist (list (list (disc-pre node) (disc-post node) (disc-replace node)))
           (do-nodes (item list)
             (when (glyph-p item) (substitute-font fonts item ratio)))))
        ((not (glyph-p node)) (normal-error "font expansion" "invalid node type"))
        (t
         (let* ((font (glyph-font node))
                (ef (char-expansion-factor fonts font (glyph-char node))))
           (unless (zerop ef)
             (multiple-value-bind (step stretch shrink) (font-expansion fonts font)
               (declare (ignore step))
               (cond ((and (> stretch 0) (> ratio 0))
                      (setf (glyph-expansion node)
                            (* 1000 (fix-expand-value
                                     fonts font
                                     (arith:ext-xn-over-d (* ratio ef) stretch 1000000)))))
                     ((and (> shrink 0) (< ratio 0))
                      (setf (glyph-expansion node)
                            (* 1000 (fix-expand-value
                                     fonts font
                                     (arith:ext-xn-over-d (* ratio ef) shrink 1000000))))))))))))
