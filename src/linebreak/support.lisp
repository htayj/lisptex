(in-package :lisptex.linebreak)

(define-condition linebreak-error (error)
  ((module :initarg :module :reader linebreak-error-module)
   (message :initarg :message :reader linebreak-error-message))
  (:report (lambda (c s)
             (format s "~a: ~a" (linebreak-error-module c) (linebreak-error-message c)))))

(defun normal-error (module control &rest arguments)
  (error 'linebreak-error :module module :message (apply #'format nil control arguments)))

(defun glyph-advance (packer glyph horizontal)
  "LuaTeX's pack_width of a glyph: its expanded width, or height plus depth in a vertical
direction."
  (multiple-value-bind (width height depth)
      (pack:char-dimensions (pack:packer-fonts packer) (glyph-font glyph) (glyph-char glyph))
    (cond ((not horizontal)
           (let ((y (glyph-y-offset glyph))
                 (mode (pack:packer-glyph-dimensions-mode packer)))
             (when (or (= mode 0) (= mode 1) (and (= mode 2) (> y 0)))
               (incf height y))
             (when (or (and (= mode 0) (> y 0)) (= mode 1) (and (= mode 2) (< y 0)))
               (decf depth y))
             (+ (max depth 0) (max height 0))))
          ((zerop (glyph-expansion glyph)) width)
          (t (values (arith:ext-xn-over-d width (+ 1000000 (glyph-expansion glyph)) 1000000))))))

(defun pack-width (packer current-direction node)
  "The width NODE, a glyph or a box, takes in a list set in CURRENT-DIRECTION."
  (let ((horizontal (< current-direction 2)))
    (cond ((glyph-p node) (glyph-advance packer node horizontal))
          ((eq horizontal (< (box-direction node) 2)) (box-width node))
          (t (+ (box-depth node) (box-height node))))))

(defun reset-glue (spacing)
  (setf (spacing-width spacing) 0
        (spacing-stretch spacing) 0
        (spacing-shrink spacing) 0
        (spacing-stretch-order spacing) 0
        (spacing-shrink-order spacing) 0))

(defun math-acts-as-kern-p (packer math)
  "True if only the surround of MATH counts: its glue is zero, or \\mathsurroundmode drops it."
  (or (glue-zero-p math)
      (when (pack:ignore-math-skip-p packer math)
        (reset-glue math)
        t)))

(defun zero-spec ()
  (load-time-value (new-spec)))
