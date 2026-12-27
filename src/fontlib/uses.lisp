(in-package :lisptex.fontlib)

;;; Texfonts for the other modules. lisptex-shape needs nothing here: a texfont is a font of
;;; lisptex-fonts.

(declaim (inline char-of))
(defun char-of (table id code)
  (let ((font (find-texfont table id)))
    (and font (typep code 'fixnum) (fonts:find-char font code))))

(defun char-or-stand-in (table id code)
  "char_info: like CHAR-OF, but for a character the font lacks the one LuaTeX measures instead. It is
blank unless Lua wrote to a character outside of the range of the font."
  (let ((font (find-texfont table id)))
    (and font (or (char-of table id code) (fonts:texfont-notdef font)))))

(defun shaper-font (table)
  "The function for the slot FIND-FONT of a shaper."
  (lambda (id) (find-texfont table id)))

;;; lisptex-pack

(defmethod pack:char-dimensions ((table font-table) id code)
  (let ((char (char-or-stand-in table id code)))
    (if char
        (values (fonts:metric-width char) (fonts:metric-height char) (fonts:metric-depth char))
        (values 0 0 0))))

(defmethod pack:char-known-p ((table font-table) id code)
  (and (char-of table id code) t))

(defmethod pack:char-expansion ((table font-table) id code)
  (let ((char (char-or-stand-in table id code)))
    (if char (fonts:char-info-expansion-factor char) 0)))

(defmethod pack:char-protrusion ((table font-table) id code side)
  (let ((char (char-or-stand-in table id code)))
    (cond ((null char) 0)
          ((eq side :left) (fonts:char-info-left-protrusion char))
          (t (fonts:char-info-right-protrusion char)))))

(defmethod pack:font-expansion ((table font-table) id)
  (let ((font (existing-font table id)))
    (values (fonts:texfont-max-stretch font) (fonts:texfont-max-shrink font)
            (fonts:texfont-step font))))

(defmethod pack:font-quad ((table font-table) id)
  (fonts:font-param (existing-font table id) 6))

;;; lisptex-shipout

(defun virtual-packet (table id code)
  "The packet of a virtual character, for the shipout host's CHAR-PACKET, or NIL."
  (let ((font (find-texfont table id))) (and font (fonts:char-packet font code))))

;;; lisptex-math. The methods for fonts of lisptex-fonts serve for what is not here.

(defmethod math:find-font ((table font-table) id) (and (/= id 0) (find-texfont table id)))
(defmethod math:font-skew-char ((table font-table) id)
  (let ((font (find-texfont table id))) (if font (fonts:texfont-skew-char font) -1)))

(defmethod math:font-label ((font fonts:texfont)) (font-label font))

(defmethod math:font-math-constant-count ((font fonts:texfont))
  (1- (length (fonts:texfont-math-constants font))))

(defmethod math:font-math-constant ((font fonts:texfont) code)
  (let ((constants (fonts:texfont-math-constants font)))
    (and (< 0 code (length constants)) (svref constants code))))

(defmethod math:font-old-math-p ((font fonts:texfont)) (fonts:texfont-old-math font))

(defmacro define-char-method (name (char &rest arguments) missing &body body)
  "A method of the function NAME of a texfont, a code and ARGUMENTS, with the value MISSING for
characters the font lacks."
  `(defmethod ,name ((font fonts:texfont) code ,@arguments)
     (let ((,char (and (typep code 'fixnum) (fonts:find-char font code))))
       (if ,char (progn ,@body) ,missing))))

(define-char-method math:char-present-p (char) nil t)
(define-char-method math:char-metrics (char) (values 0 0 0 0)
  (values (fonts:metric-width char) (fonts:metric-height char) (fonts:metric-depth char)
          (fonts:metric-italic char)))
(define-char-method math:char-vertical-italic (char) 0 (fonts:char-info-vertical-italic char))
(define-char-method math:char-top-accent (char) 0
  (let ((accent (fonts:char-info-top-accent char)))
    (if (= accent fonts:+no-accent+) nil accent)))
(define-char-method math:char-tag (char) 0 (fonts:metric-tag char))
(define-char-method math:char-successor (char) 0 (fonts:metric-remainder char))
(define-char-method math:char-variants (char horizontal) nil
  (if horizontal
      (fonts:char-info-horizontal-variants char)
      (fonts:char-info-vertical-variants char)))
(define-char-method math:char-has-kerns-p (char) nil (and (fonts:metric-kerns char) t))
(define-char-method math:char-has-ligatures-p (char) nil (and (fonts:metric-ligatures char) t))
(define-char-method math:char-math-kerns (char corner) nil (fonts:math-kerns-at char corner))

(defmethod math:char-kern ((font fonts:texfont) left right) (fonts:find-kern font left right))
(defmethod math:char-ligature ((font fonts:texfont) left right)
  (let ((ligature (fonts:find-ligature font left right)))
    (and ligature (values (fonts:lig-op ligature) (fonts:lig-replacement ligature)))))

;;; lisptex-pdfbackend

(defun kind (number kinds) (if (< -1 number (length kinds)) (svref kinds number) (svref kinds 0)))

(defun file-text (text)
  "TEXT if other programs can encode it, else its octets as Latin-1."
  (and text
       (if (find-if (lambda (char) (<= #xDC80 (char-code char) #xDCFF)) text)
           (map 'string #'code-char (encode-text text))
           text)))

(defun font-details (table id)
  "The answer to PDF:FONT-DETAILS-OF."
  (let ((font (existing-font table id)))
    (flet ((metric (reader)
             (declare (type function reader))
             (lambda (code)
               (let ((char (fonts:find-char font code))) (if char (funcall reader char) 0)))))
      (pdf:make-font-details
       :name (or (file-text (fonts:font-name font)) "") :size (fonts:font-size font)
       :encoding-bytes (clamp (fonts:texfont-encoding-bytes font) 0 2)
       :stream-provider (fonts:texfont-stream-provider font)
       :format (kind (fonts:texfont-format font) #(:unknown :type1 :type3 :truetype :opentype))
       :file-name (file-text (fonts:texfont-file-name font))
       :full-name (file-text (fonts:texfont-full-name font))
       :ps-name (file-text (fonts:texfont-ps-name font))
       :embedding (kind (fonts:texfont-embedding font) #(:unknown :none :subset :full))
       :to-unicode-p (/= 0 (fonts:texfont-to-unicode font))
       :units-per-em (max 0 (fonts:texfont-units-per-em font))
       :slant (fonts:texfont-slant font) :extend (fonts:texfont-extend font)
       :squeeze (fonts:texfont-squeeze font) :line-width (fonts:texfont-line-width font)
       :render-mode (fonts:texfont-mode font)
       :writing-mode (if (= 2 (fonts:texfont-writing-mode font)) :vertical :horizontal)
       :identity (if (= 2 (fonts:texfont-identity font)) :vertical :horizontal)
       :registry (file-text (fonts:texfont-cid-registry font))
       :ordering (file-text (fonts:texfont-cid-ordering font))
       :supplement (fonts:texfont-cid-supplement font) :sub-font (fonts:texfont-sub-font font)
       :x-height (fonts:font-param font 5) :quad (fonts:font-param font 6)
       :char-width (metric #'fonts:metric-width) :char-height (metric #'fonts:metric-height)
       :char-depth (metric #'fonts:metric-depth)
       :char-index (metric #'fonts:char-info-index)
       :char-to-unicode (lambda (code)
                          (let ((char (fonts:find-char font code)))
                            (and char (fonts:char-info-to-unicode char))))))))
