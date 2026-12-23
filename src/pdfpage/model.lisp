(in-package #:lisptex.pdfpage)

(deftype octet () '(unsigned-byte 8))
(deftype octets () '(simple-array octet (*)))
(deftype position-sp () '(signed-byte 48))
(deftype literal-mode () '(member :origin :page :direct :raw :text :font :special))
(deftype direction () '(member :tlt :trt :ltl :rtt))

(define-condition pdfpage-error (error)
  ((message :initarg :message :reader pdfpage-error-message))
  (:report (lambda (condition stream)
             (write-string (pdfpage-error-message condition) stream))))

(defun fail (control &rest arguments)
  (error 'pdfpage-error :message (apply #'format nil control arguments)))

(defun empty-octets ()
  (make-array 0 :element-type 'octet))

(defun ascii (string)
  (map 'octets #'char-code string))

(defstruct (page-font
            (:constructor make-page-font
                (&key number base size char-width (char-index #'identity) (format :type1)
                   wide-p (units-per-em 0) (slant 0) (extend 1000) (squeeze 1000)
                   (line-width 0) (render-mode 0) (writing-mode :horizontal))))
  (number 0 :type (and fixnum unsigned-byte))
  (base nil :type (or null page-font))
  (size 655360 :type scaled)
  (char-width (constantly 0) :type function)
  (char-index #'identity :type function)
  (format :type1 :type (member :type1 :type3 :truetype :opentype :unknown))
  (wide-p nil :type boolean)
  (units-per-em 0 :type (unsigned-byte 31))
  (slant 0 :type (integer -2000 2000))
  (extend 1000 :type (integer -5000 5000))
  (squeeze 1000 :type (integer -5000 5000))
  (line-width 0 :type (integer 0 5000))
  (render-mode 0 :type (integer 0 3))
  (writing-mode :horizontal :type (member :horizontal :vertical)))

(defmethod print-object ((font page-font) stream)
  (print-unreadable-object (font stream :type t)
    (format stream "F~d at ~dsp" (page-font-number font) (page-font-size font))))

(defun page-font-resource (font)
  "The font whose PDF font object FONT uses."
  (or (page-font-base font) font))

(defstruct (glyph (:constructor make-glyph (&key font code x y (expansion 0))))
  (font nil :type page-font)
  (code 0 :type (unsigned-byte 32))
  (x 0 :type position-sp)
  (y 0 :type position-sp)
  (expansion 0 :type (integer -1000 1000)))

(defstruct (rule (:constructor make-rule (&key x y width height (kind :normal) (line-width 0))))
  (x 0 :type position-sp)
  (y 0 :type position-sp)
  (width 0 :type scaled)
  (height 0 :type scaled)
  (kind :normal :type (member :normal :outline))
  (line-width 0 :type scaled))

(defstruct (literal (:constructor make-literal (&key bytes (placement :origin) x y lua-p)))
  (bytes (empty-octets) :type octets)
  (placement :origin :type literal-mode)
  (x 0 :type position-sp)
  (y 0 :type position-sp)
  (lua-p nil :type boolean))

(defstruct (save-state (:constructor make-save-state (&key x y)))
  (x 0 :type position-sp)
  (y 0 :type position-sp))

(defstruct (restore-state (:constructor make-restore-state (&key x y)))
  (x 0 :type position-sp)
  (y 0 :type position-sp))

(defstruct (matrix-change (:constructor make-matrix-change (&key bytes x y)))
  (bytes (empty-octets) :type octets)
  (x 0 :type position-sp)
  (y 0 :type position-sp))

(defstruct (color-change
            (:constructor make-color-change (&key (stack 0) action (bytes (empty-octets)) x y)))
  (stack 0 :type (unsigned-byte 31))
  (action :set :type (member :set :push :pop :current))
  (bytes (empty-octets) :type octets)
  (x 0 :type position-sp)
  (y 0 :type position-sp))

(defstruct (xobject (:constructor make-xobject (&key name matrix (digits 6) x y)))
  (name "" :type string)
  (matrix '(1000000 0 0 1000000) :type list)
  (digits 6 :type (integer 0 9))
  (x 0 :type position-sp)
  (y 0 :type position-sp))
