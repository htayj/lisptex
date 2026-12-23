(in-package :lisptex.math)

;;; What mlist.c asks of a font. A font source maps font numbers to font objects with FIND-FONT;
;;; the functions below are implemented for the TFM fonts of lisptex-fonts and for TABLE-FONT,
;;; which holds the data LuaTeX reads from a Lua font table. Number 0 is the null font.

(defstruct (part (:constructor make-part (glyph &key (start 0) (end 0) (advance 0) (extender 0))))
  "One piece of an extensible recipe, as in LuaTeX's vert_variants and horiz_variants."
  (glyph 0 :type integer)
  (start 0 :type integer)
  (end 0 :type integer)
  (advance 0 :type integer)
  (extender 0 :type integer))

(defgeneric find-font (fonts number)
  (:documentation "The font numbered NUMBER, or NIL for the null font."))

(defgeneric font-skew-char (fonts number)
  (:documentation "\\skewchar of the font, -1 if there is none.")
  (:method (fonts number) (declare (ignore fonts number)) -1))

(defgeneric font-label (font)
  (:documentation "The name used in error messages."))

(defgeneric font-at-size (font))

(defgeneric font-parameter-count (font))

(defgeneric font-parameter (font n)
  (:documentation "\\fontdimen N; zero if the font has fewer parameters."))

(defgeneric font-math-constant-count (font)
  (:documentation "The highest OpenType MATH constant the font sets; 0 for a traditional font.")
  (:method (font) (declare (ignore font)) 0))

(defgeneric font-math-constant (font code)
  (:documentation "MATH constant CODE, or NIL if the font does not set it.")
  (:method (font code) (declare (ignore font code)) nil))

(defgeneric font-old-math-p (font)
  (:method (font) (declare (ignore font)) t))

(defgeneric char-present-p (font code))

(defgeneric char-metrics (font code)
  (:documentation "Width, height, depth and italic correction; zeros for a missing character."))

(defgeneric char-vertical-italic (font code)
  (:method (font code) (declare (ignore font code)) 0))

(defgeneric char-top-accent (font code)
  (:documentation "The accent attachment point, or NIL if the font gives none.")
  (:method (font code) (declare (ignore font code)) nil))

(defgeneric char-tag (font code)
  (:documentation "0, 1 (lig/kern program), 2 (has a successor) or 3 (extensible)."))

(defgeneric char-successor (font code)
  (:documentation "The next larger character of a character with tag 2."))

(defgeneric char-variants (font code horizontal)
  (:documentation "The list of PARTs of an extensible character, NIL if it has none."))

(defgeneric char-has-kerns-p (font code))
(defgeneric char-has-ligatures-p (font code))

(defgeneric char-kern (font left right)
  (:documentation "The kern between two characters, 0 if there is none."))

(defgeneric char-ligature (font left right)
  (:documentation "The type (TFM opcode) and replacement of a ligature, or NIL."))

(defgeneric char-math-kerns (font code corner)
  (:documentation "The cut-in kerns of CORNER (:TOP-LEFT, :TOP-RIGHT, :BOTTOM-LEFT or
:BOTTOM-RIGHT) as a vector of heights and kerns alternating, or NIL.")
  (:method (font code corner) (declare (ignore font code corner)) nil))

;;; TFM fonts

(defmethod font-label ((font fonts:font)) (fonts:font-name font))
(defmethod font-at-size ((font fonts:font)) (fonts:font-size font))
(defmethod font-parameter-count ((font fonts:font)) (1- (length (fonts:font-params font))))
(defmethod font-parameter ((font fonts:font) n) (fonts:font-param font n))

(declaim (inline tfm-char))
(defun tfm-char (font code)
  (and (typep code '(integer 0 65535)) (fonts:find-char font code)))

(defmethod char-present-p ((font fonts:font) code)
  (and (tfm-char font code) t))

(defmethod char-metrics ((font fonts:font) code)
  (let ((m (tfm-char font code)))
    (if m
        (values (fonts:metric-width m) (fonts:metric-height m) (fonts:metric-depth m)
                (fonts:metric-italic m))
        (values 0 0 0 0))))

(defmethod char-top-accent ((font fonts:font) code)
  (declare (ignore code))
  0)

(defmethod char-tag ((font fonts:font) code)
  (let ((m (tfm-char font code)))
    (if m (fonts:metric-tag m) 0)))

(defmethod char-successor ((font fonts:font) code)
  (let ((m (tfm-char font code)))
    (if m (fonts:metric-remainder m) 0)))

(defmethod char-variants ((font fonts:font) code horizontal)
  (let ((m (tfm-char font code)))
    (and m (not horizontal) (fonts:metric-extensible m)
         (loop for (glyph . repeatable) in (fonts:recipe-variants (fonts:metric-extensible m))
               collect (make-part glyph :extender (if repeatable 1 0))))))

(defmethod char-has-kerns-p ((font fonts:font) code)
  (let ((m (tfm-char font code)))
    (and m (fonts:metric-kerns m) t)))

(defmethod char-has-ligatures-p ((font fonts:font) code)
  (let ((m (tfm-char font code)))
    (and m (fonts:metric-ligatures m) t)))

(defmethod char-kern ((font fonts:font) left right)
  (if (and (tfm-char font left) (typep right '(integer -2 65535)))
      (fonts:find-kern font left right)
      0))

(defmethod char-ligature ((font fonts:font) left right)
  (let ((lig (and (tfm-char font left) (typep right '(integer -2 65535))
                  (fonts:find-ligature font left right))))
    (and lig (values (fonts:lig-op lig) (fonts:lig-replacement lig)))))

;;; Fonts given as tables

(defstruct table-char
  (width 0 :type integer)
  (height 0 :type integer)
  (depth 0 :type integer)
  (italic 0 :type integer)
  (vertical-italic 0 :type integer)
  (top-accent nil :type (or null integer))
  (tag 0 :type (integer 0 3))
  (successor 0 :type integer)
  (vertical-parts nil :type list)
  (horizontal-parts nil :type list)
  (kerns nil :type list)
  (ligatures nil :type list)
  (math-kerns nil :type list))

(defstruct (table-font (:constructor %make-table-font))
  (name "" :type string)
  (size 0 :type integer)
  (parameters (vector 0 0 0 0 0 0 0 0) :type simple-vector)
  (math-constants nil :type (or null simple-vector))
  (old-math nil :type boolean)
  (characters (make-hash-table) :type hash-table))

(defun parts-from (entries)
  (loop for entry in entries
        collect (destructuring-bind (&key (glyph 0) (start 0) (end 0) (advance 0) (extender 0))
                    entry
                  (make-part glyph :start start :end end :advance advance :extender extender))))

(defun extensible-parts (top mid bot rep)
  "set_charinfo_extensible."
  (flet ((fixed (glyph) (make-part glyph))
         (repeated (glyph) (make-part glyph :extender 1)))
    (if (and (zerop top) (zerop mid) (zerop bot) (/= rep 0))
        (list (fixed rep) (repeated rep))
        (append (unless (zerop bot) (list (fixed bot)))
                (unless (zerop rep) (list (repeated rep)))
                (unless (zerop mid)
                  (cons (fixed mid) (unless (zerop rep) (list (repeated rep)))))
                (unless (zerop top) (list (fixed top)))))))

(defun table-char-from (description)
  "A character from a property list with the keys of a LuaTeX character table: :WIDTH :HEIGHT
:DEPTH :ITALIC :VERT-ITALIC :TOP-ACCENT :NEXT, :EXTENSIBLE (top mid bot rep), :VERT-VARIANTS and
:HORIZ-VARIANTS (lists of (:glyph :start :end :advance :extender)), :KERNS ((char . amount)...),
:LIGATURES ((char type . replacement)...) and :MATHKERN (corner (height kern ...) ...). The tag
is set as font_from_lua sets it: a later field wins."
  (destructuring-bind (&key (width 0) (height 0) (depth 0) (italic 0) (vert-italic 0) top-accent
                         next extensible (vert-variants nil vertical-p)
                         (horiz-variants nil horizontal-p) kerns ligatures mathkern)
      description
    (let ((char (make-table-char :width width :height height :depth depth :italic italic
                                 :vertical-italic vert-italic :top-accent top-accent
                                 :kerns kerns :ligatures ligatures
                                 :math-kerns (loop for (corner pairs) on mathkern by #'cddr
                                                   collect (cons corner
                                                                 (coerce pairs 'simple-vector))))))
      (when (and next (>= next 0))
        (setf (table-char-tag char) 2
              (table-char-successor char) next))
      (when (and extensible (notevery #'zerop extensible))
        (setf (table-char-tag char) 3
              (table-char-vertical-parts char) (apply #'extensible-parts extensible)))
      (when horizontal-p
        (setf (table-char-tag char) 3
              (table-char-horizontal-parts char) (parts-from horiz-variants)))
      (when vertical-p
        (setf (table-char-tag char) 3
              (table-char-vertical-parts char) (parts-from vert-variants)))
      char)))

(defun plain-character (description)
  "What font_from_lua keeps of a character of a font with nomath: no math fields, and an accent
attachment of zero."
  (list* :top-accent 0
         (loop for (key value) on description by #'cddr
               unless (member key '(:top-accent :next :extensible :vert-variants :horiz-variants
                                    :mathkern))
                 append (list key value))))

(defun make-table-font (&key (name "") (size 0) parameters math-constants (old-math nil)
                          (no-math nil) characters)
  "A font from plain tables. PARAMETERS is a list of \\fontdimen values from number 1.
MATH-CONSTANTS is an alist from the names or numbers of OpenType MATH constants to values; without
it the font is a traditional one. With NO-MATH the font has no math data at all, like one loaded
with nomath in LuaTeX. CHARACTERS is an alist from codes to the property lists of
TABLE-CHAR-FROM."
  (let ((font (%make-table-font
               :name name :size size
               :parameters (coerce (cons 0 (append parameters
                                                   (make-list (max 0 (- 7 (length parameters)))
                                                              :initial-element 0)))
                                   'simple-vector)
               :old-math (or old-math no-math (null math-constants)))))
    (when (and math-constants (not no-math))
      (let* ((entries (loop for (key . value) in math-constants
                            collect (cons (if (integerp key) key (math-constant-code key)) value)))
             (constants (make-array (1+ (reduce #'max entries :key #'car :initial-value 0))
                                    :initial-element nil)))
        (loop for (code . value) in entries
              when (plusp code) do (setf (svref constants code) value))
        (setf (table-font-math-constants font) constants)))
    (loop for (code . description) in characters
          do (setf (gethash code (table-font-characters font))
                   (table-char-from (if no-math (plain-character description) description))))
    font))

(declaim (inline table-char))
(defun table-char (font code)
  (values (gethash code (table-font-characters font))))

(defmethod font-label ((font table-font)) (table-font-name font))
(defmethod font-at-size ((font table-font)) (table-font-size font))
(defmethod font-parameter-count ((font table-font)) (1- (length (table-font-parameters font))))
(defmethod font-parameter ((font table-font) n)
  (let ((parameters (table-font-parameters font)))
    (if (< 0 n (length parameters)) (svref parameters n) 0)))

(defmethod font-math-constant-count ((font table-font))
  (let ((constants (table-font-math-constants font)))
    (if constants (1- (length constants)) 0)))

(defmethod font-math-constant ((font table-font) code)
  (let ((constants (table-font-math-constants font)))
    (and constants (< 0 code (length constants)) (svref constants code))))

(defmethod font-old-math-p ((font table-font)) (table-font-old-math font))

(defmethod char-present-p ((font table-font) code) (and (table-char font code) t))

(defmethod char-metrics ((font table-font) code)
  (let ((c (table-char font code)))
    (if c
        (values (table-char-width c) (table-char-height c) (table-char-depth c)
                (table-char-italic c))
        (values 0 0 0 0))))

(defmethod char-vertical-italic ((font table-font) code)
  (let ((c (table-char font code)))
    (if c (table-char-vertical-italic c) 0)))

(defmethod char-top-accent ((font table-font) code)
  (let ((c (table-char font code)))
    (if c (table-char-top-accent c) 0)))

(defmethod char-tag ((font table-font) code)
  (let ((c (table-char font code)))
    (if c (table-char-tag c) 0)))

(defmethod char-successor ((font table-font) code)
  (let ((c (table-char font code)))
    (if c (table-char-successor c) 0)))

(defmethod char-variants ((font table-font) code horizontal)
  (let ((c (table-char font code)))
    (and c (if horizontal (table-char-horizontal-parts c) (table-char-vertical-parts c)))))

(defmethod char-has-kerns-p ((font table-font) code)
  (let ((c (table-char font code)))
    (and c (table-char-kerns c) t)))

(defmethod char-has-ligatures-p ((font table-font) code)
  (let ((c (table-char font code)))
    (and c (table-char-ligatures c) t)))

(defmethod char-kern ((font table-font) left right)
  (let ((c (table-char font left)))
    (or (and c (cdr (assoc right (table-char-kerns c)))) 0)))

(defmethod char-ligature ((font table-font) left right)
  (let* ((c (table-char font left))
         (entry (and c (assoc right (table-char-ligatures c)))))
    (and entry (values (cadr entry) (cddr entry)))))

(defmethod char-math-kerns ((font table-font) code corner)
  (let ((c (table-char font code)))
    (and c (cdr (assoc corner (table-char-math-kerns c))))))

;;; A font source that also serves the packer

(defclass font-set ()
  ((fonts :initform (make-hash-table) :reader font-set-fonts)
   (skew-chars :initform (make-hash-table) :reader font-set-skew-chars))
  (:documentation "Fonts by number, for this module and for lisptex-pack."))

(defun add-font (set number font &key (skew-char -1))
  (setf (gethash number (font-set-fonts set)) font
        (gethash number (font-set-skew-chars set)) skew-char)
  set)

(defmethod find-font ((set font-set) number)
  (values (gethash number (font-set-fonts set))))

(defmethod font-skew-char ((set font-set) number)
  (values (gethash number (font-set-skew-chars set) -1)))

(defmethod (setf font-skew-char) (value (set font-set) number)
  (setf (gethash number (font-set-skew-chars set)) value))

(defmethod pack:char-dimensions ((set font-set) font char)
  (let ((object (find-font set font)))
    (if object
        (multiple-value-bind (width height depth) (char-metrics object char)
          (values width height depth))
        (values 0 0 0))))

(defmethod pack:char-known-p ((set font-set) font char)
  (let ((object (find-font set font)))
    (and object (char-present-p object char))))

(defmethod pack:char-expansion ((set font-set) font char)
  (if (pack:char-known-p set font char) 1000 0))

(defmethod pack:char-protrusion ((set font-set) font char side)
  (declare (ignore font char side))
  0)

(defmethod pack:font-expansion ((set font-set) font)
  (declare (ignore font))
  (values 0 0 0))

(defmethod pack:font-quad ((set font-set) font)
  (let ((object (find-font set font)))
    (if object (font-parameter object 6) 0)))
