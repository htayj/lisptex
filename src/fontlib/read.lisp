(in-package :lisptex.fontlib)

;;; font_from_lua and characters_from_lua. The order in which fields are read matters where a later
;;; one changes what an earlier one did, so it is that of the C functions.

(defmacro warn-of (table control &rest arguments)
  `(font-warning ,table "font" (format nil ,control ,@arguments)))

(defun hexadecimal (code) (format nil "~x" (logand code #xFFFFFFFF)))

;;; Characters

(defun utf-16-digits (code)
  "How LuaTeX writes the number CODE in a tounicode string. It takes 0xD7FF for a surrogate."
  (if (or (< code #xD7FF) (< #xDFFF code #x10000))
      (format nil "~4,'0x" code)
      (let ((code (- code #x10000)))
        (format nil "~4,'0x~4,'0x"
                (logand #xFFFFFFFF (+ (truncate code 1024) #xD800))
                (logand #xFFFFFFFF (+ (rem code 1024) #xDC00))))))

(defun read-to-unicode (state type)
  "The tounicode string for the value on the stack top, or NIL."
  (cond ((= type lua:+lua-tnumber+)
         (let ((code (integer-at -1)))
           (and (>= code 0) (utf-16-digits code))))
        ((= type lua:+lua-ttable+) (read-to-unicode-list))
        ((= type lua:+lua-tstring+) (text-at state -1))))

(defun read-to-unicode-list ()
  "The digits of all codes, up to and including things that are not numbers, if the codes before the
first such thing are valid."
  (let ((codes '()) (valid nil) (scanning t))
    (loop for i from 1 to (%raw-length *p* -1)
          do (let* ((type (%raw-get-i *p* -1 i)) (code (integer-at -1)))
               (drop *p* 1)
               (push code codes)
               (when scanning
                 (cond ((/= type lua:+lua-tnumber+) (setf scanning nil))
                       ((minusp code) (setf valid nil scanning nil))
                       (t (setf valid t))))))
    (and valid (format nil "~{~a~}" (mapcar #'utf-16-digits (nreverse codes))))))

(defun read-extensible (table font char code)
  (with-field (type "extensible")
    (when (table-type-p type)
      (let ((top (number-field "top" 0)) (bot (number-field "bot" 0))
            (mid (number-field "mid" 0)) (rep (number-field "rep" 0)))
        (cond ((= 0 top bot mid rep)
               (warn-of table "lua-loaded font ~a char U+~a has an invalid extensible field"
                        (font-label font) (hexadecimal code)))
              (t
               (setf (fonts:metric-tag char) fonts:+ext-tag+
                     (fonts:char-info-vertical-variants char)
                     (math::extensible-parts top mid bot rep))))))))

(defun read-parts ()
  "The parts in the list on the stack top."
  (loop for i from 1
        while (table-type-p (%raw-get-i *p* -1 i))
        collect (math:make-part (number-field "glyph" 0)
                                :extender (number-field "extender" 0)
                                :start (number-field "start" 0)
                                :end (number-field "end" 0)
                                :advance (number-field "advance" 0))
          into parts
        do (drop *p* 1)
        finally (drop *p* 1)
                (return parts)))

(defun read-math-kerns (char corner)
  "Add the kerns in the list on the stack top to those CHAR has at CORNER."
  (let ((kerns '()) (missing (- (1- (ash 1 31)))))
    (loop for i from 1 to (%raw-length *p* -1)
          do (when (table-type-p (%raw-get-i *p* -1 i))
               (let ((height (number-field "height" missing)) (kern (number-field "kern" missing)))
                 (when (and (> kern missing) (> height missing))
                   (push height kerns)
                   (push kern kerns))))
             (drop *p* 1))
    (when kerns
      (setf (fonts:math-kerns-at char corner)
            (concatenate 'simple-vector (fonts:math-kerns-at char corner) (nreverse kerns))))))

(defun read-math-fields (table font char code)
  (setf (fonts:char-info-top-accent char) (number-field "top_accent" fonts:+no-accent+)
        (fonts:char-info-bottom-accent char) (number-field "bot_accent" fonts:+no-accent+))
  (let ((next (number-field "next" -1)))
    (when (>= next 0)
      (setf (fonts:metric-tag char) fonts:+list-tag+
            (fonts:metric-remainder char) next)))
  (read-extensible table font char code)
  (with-field (type "horiz_variants")
    (when (table-type-p type)
      (setf (fonts:metric-tag char) fonts:+ext-tag+
            (fonts:char-info-horizontal-variants char) (read-parts))))
  (with-field (type "vert_variants")
    (when (table-type-p type)
      (setf (fonts:metric-tag char) fonts:+ext-tag+
            (fonts:char-info-vertical-variants char) (read-parts))))
  (with-field (type "mathkern")
    (when (table-type-p type)
      (macrolet ((corner (name key)
                   `(with-field (type ,name)
                      (when (table-type-p type) (read-math-kerns char ,key)))))
        (corner "top_left" :top-left)
        (corner "top_right" :top-right)
        (corner "bottom_right" :bottom-right)
        (corner "bottom_left" :bottom-left)))))

(defun neighbour-at (state font type)
  "The character the key at -2 of a table of kerns or ligatures stands for, or NIL."
  (cond ((= type lua:+lua-tnumber+)
         (let ((code (integer-at -2))) (and (>= code 0) code)))
        ((and (= type lua:+lua-tstring+) (equal (text-at state -2) "right_boundary"))
         (fonts:ensure-char font fonts:+right-boundary+)
         fonts:+right-boundary+)))

(defmacro with-entries ((name) &body body)
  "Run BODY with field NAME pushed if it is a table with entries."
  `(with-field (type ,name)
     (when (and (table-type-p type) (plusp (entry-count))) ,@body)))

(defun read-kerns (table state font char code)
  (with-entries ("kerns")
    (let ((kerns '()))
      (do-table (key value)
        (let ((neighbour (neighbour-at state font key)))
          (if neighbour
              (push (fonts:make-kern-pair neighbour (number-at -1)) kerns)
              (warn-of table "lua-loaded font ~a char U+~a has an invalid kern field"
                       (font-label font) (hexadecimal code)))))
      (if kerns
          (setf (fonts:metric-kerns char) (nreverse kerns))
          (warn-of table "lua-loaded font ~a char U+~a has an invalid kerns field"
                   (font-label font) (hexadecimal code))))))

(defun ligature-opcode (type)
  "The opcode of LuaTeX's (char) (2 * TYPE + 1)."
  (let ((octet (logand (1+ (* 2 type)) #xFF)))
    (ash (if (> octet 127) (- octet 256) octet) -1)))

(defun read-ligatures (table state font char code)
  (with-entries ("ligatures")
    (let ((ligatures '()))
      (do-table (key value)
        (let ((neighbour (neighbour-at state font key))
              (replacement (if (table-type-p value) (number-field "char" -1) -1)))
          (if (and neighbour (/= replacement -1))
              (push (fonts:make-lig neighbour
                                    (ligature-opcode (enum-field state "type" *ligature-types*))
                                    replacement)
                    ligatures)
              (warn-of table "lua-loaded font ~a char U+~a has an invalid ligature field"
                       (font-label font) (hexadecimal code)))))
      (if ligatures
          (setf (fonts:metric-ligatures char) (nreverse ligatures))
          (warn-of table "lua-loaded font ~a char U+~a has an invalid ligatures field"
                   (font-label font) (hexadecimal code))))))

(defun read-character (table state id font code local-fonts math-p)
  "font_char_from_lua: read the character on the stack top, if it is a table."
  (when (table-type-p (%type *p* -1))
    (let ((char (fonts:ensure-char font code)))
      (setf (fonts:metric-tag char) fonts:+no-tag+
            (fonts:metric-width char) (number-field "width" 0)
            (fonts:metric-height char) (number-field "height" 0)
            (fonts:metric-depth char) (number-field "depth" 0)
            (fonts:metric-italic char) (number-field "italic" 0)
            (fonts:char-info-vertical-italic char) (number-field "vert_italic" 0)
            (fonts:char-info-index char) (logand (number-field "index" 0) #xFFFF)
            (fonts:char-info-expansion-factor char) (number-field "expansion_factor" 1000)
            (fonts:char-info-left-protrusion char) (number-field "left_protruding" 0)
            (fonts:char-info-right-protrusion char) (number-field "right_protruding" 0)
            (fonts:char-info-used char) (boolean-field "used")
            (fonts:char-info-name char) (loose-text-field state "name")
            (fonts:char-info-to-unicode char)
            (with-field (type "tounicode") (read-to-unicode state type)))
      (when math-p (read-math-fields table font char code))
      (read-kerns table state font char code)
      (with-entries ("commands")
        (let ((packet (read-packet table state id local-fonts (fonts:font-size font))))
          (when packet (setf (fonts:char-packet font code) packet))))
      (read-ligatures table state font char code))))

;;; Fonts

(defun read-local-fonts (table state id font problem)
  "The numbers of the fonts in field `fonts', from index 1 on, or NIL without such a table. PROBLEM is
called with the index of an entry that names no font."
  (declare (type function problem))
  (with-entries ("fonts")
    (let* ((count (entry-count)) (numbers (make-array (+ count 2) :initial-element 0)))
      (loop for i from 1 to count
            do (let ((table-p (table-type-p (%raw-get-i *p* -1 i))))
                 (setf (svref numbers i)
                       (or (and table-p (local-font-id id))
                           (let ((name (and table-p (loose-text-field state "name"))))
                             (cond ((null name) (funcall problem i) 0)
                                   ((equal name (fonts:font-name font)) id)
                                   (t (load-font table name (number-field "size" -1000))))))))
               (drop *p* 1))
      numbers)))

(defun local-font-id (id)
  "The number in field `id' of the entry on the stack top, or NIL. 0 is the font ID itself."
  (with-field (type "id")
    (and (/= 0 (%number-like *p* -1))
         (let ((number (integer-at -1))) (if (zerop number) id number)))))

(defun parameter-number (name)
  (let ((position (position name '("slant" "space" "space_stretch" "space_shrink" "x_height" "quad"
                                   "extra_space")
                            :test #'string=)))
    (and position (1+ position))))

(defun read-parameters (state font)
  "read_lua_parameters. Names win over numbers."
  (with-field (type "parameters")
    (when (table-type-p type)
      (let ((count 7))
        (do-table (key value)
          (when (= key lua:+lua-tnumber+) (setf count (max count (integer-at -2)))))
        (when (> count 7) (fonts:set-param-count font count)))
      (loop for n from 1 to 7
            do (when (= (%raw-get-i *p* -1 n) lua:+lua-tnumber+)
                 (fonts:set-param font n (number-at -1)))
               (drop *p* 1))
      (do-table (key value)
        (let ((n (cond ((= key lua:+lua-tnumber+) (integer-at -2))
                       ((= key lua:+lua-tstring+) (parameter-number (text-at state -2))))))
          (when (and n (or (= key lua:+lua-tstring+) (>= n 8)))
            (fonts:set-param font n (if (= value lua:+lua-tnumber+) (number-at -1) 0))))))))

(defun read-math-constants (state font)
  (with-field (type "MathConstants")
    (cond ((table-type-p type)
           (let ((n 0))
             (do-table (key value)
               (cond ((= key lua:+lua-tnumber+) (setf n (integer-at -2)))
                     ((= key lua:+lua-tstring+)
                      (setf n (or (position (text-at state -2) *math-constants* :test #'equal)
                                  -1))))
               (when (plusp n) (fonts:set-math-constant font n (number-at -1)))))
           (setf (fonts:texfont-old-math font) nil))
          (t (setf (fonts:texfont-old-math font) t)))))

(defun read-cid-info (state font)
  (with-field (type "cidinfo")
    (when (table-type-p type)
      (setf (fonts:texfont-cid-version font) (number-field "version" 0)
            (fonts:texfont-cid-supplement font) (number-field "supplement" 0)
            (fonts:texfont-cid-registry font) (text-field state "registry" "Adobe")
            (fonts:texfont-cid-ordering font) (text-field state "ordering" "Identity")))))

(defun signed-char (integer)
  (let ((octet (logand integer #xFF))) (if (> octet 127) (- octet 256) octet)))

(defun clamp (value low high) (min high (max low value)))

(defun read-names (table state id font)
  (setf (fonts:texfont-area font) (text-field state "area" "")
        (fonts:texfont-file-name font) (text-field state "filename")
        (fonts:texfont-encoding-name font) (text-field state "encodingname"))
  (let* ((name (text-field state "name")) (full-name (text-field state "fullname" name)))
    (setf (fonts:font-name font) name
          (fonts:texfont-full-name font) full-name)
    (unless full-name (fail table "font" "lua-loaded font '~d' has no name!" id)))
  (setf (fonts:texfont-ps-name font) (text-field state "psname")))

(defun read-numbers (table font)
  (setf (fonts:texfont-units-per-em font) (number-field "units_per_em" 0)
        (fonts:font-design-size font) (number-field "designsize" 655360)
        (fonts:font-size font) (number-field "size" (fonts:font-design-size font))
        (fonts:font-checksum font)
        (with-field (type "checksum")
          (if (= type lua:+lua-tnumber+)
              (let ((number (%to-number *p* -1 (cffi:null-pointer))))
                (if (< (abs number) 1d15) (logand #xFFFFFFFF (truncate (+ number 0.5d0))) 0))
              0))
        (fonts:font-direction font) (number-field "direction" 0)
        (fonts:texfont-encoding-bytes font) (signed-char (number-field "encodingbytes" 0))
        (fonts:texfont-stream-provider font) (signed-char (number-field "streamprovider" 0))
        (fonts:texfont-old-math font) (boolean-field "oldmath")
        (fonts:texfont-to-unicode font) (signed-char (number-field "tounicode" 0))
        (fonts:texfont-slant font) (clamp (number-field "slant" 0) -2000 2000)
        (fonts:texfont-extend font) (clamp (number-field "extend" 1000) -5000 5000)
        (fonts:texfont-squeeze font) (clamp (number-field "squeeze" 1000) -5000 5000)
        (fonts:texfont-line-width font) (clamp (number-field "width" 0) 0 5000)
        (fonts:texfont-mode font) (clamp (number-field "mode" 0) 0 3)
        (fonts:texfont-hyphen-char font) (number-field "hyphenchar" (default-hyphen-char table))
        (fonts:texfont-skew-char font) (number-field "skewchar" (default-skew-char table))
        (fonts:texfont-used font) (boolean-field "used")))

(defun read-kinds (state font)
  (let ((attributes (text-field state "attributes")))
    (when (plusp (length attributes)) (setf (fonts:texfont-attributes font) attributes)))
  (setf (fonts:texfont-type font) (enum-field state "type" *font-types*)
        (fonts:texfont-format font) (enum-field state "format" *formats*)
        (fonts:texfont-writing-mode font) (enum-field state "writingmode" *directions*)
        (fonts:texfont-identity font) (enum-field state "identity" *directions*)
        (fonts:texfont-embedding font) (enum-field state "embedding" *embeddings*))
  (when (and (zerop (fonts:texfont-encoding-bytes font))
             (<= +truetype+ (fonts:texfont-format font) +opentype+))
    (setf (fonts:texfont-encoding-bytes font) 2))
  (setf (fonts:texfont-sub-font font) (number-field "subfont" 0)))

(defun read-expansion (font)
  (let ((step (clamp (number-field "step" 0) 0 100)))
    (unless (zerop step)
      (flet ((multiple (value limit)
               (let ((value (clamp value 0 limit))) (- value (rem value step)))))
        (let ((shrink (multiple (number-field "shrink" 0) 500))
              (stretch (multiple (number-field "stretch" 0) 1000)))
          (fonts:set-expand-limits font stretch shrink step))))))

(defun character-range (first last new-p)
  "How many characters of the table on the stack top NEW-P is true of, and the range of codes FIRST
to LAST made to hold them. FIRST is negative if there is none yet."
  (declare (type function new-p) (type fixnum first last))
  (let ((count 0))
    (declare (type fixnum count))
    (do-table (key value)
      (when (and (/= 0 (%number-like *p* -2)) (table-type-p value))
        (let ((code (integer-at -2)))
          (when (>= code 0)
            (incf count)
            (when (funcall new-p code)
              (setf last (max last code)
                    first (if (minusp first) code (min first code))))))))
    (values count first last)))

(defun read-characters (table state id font local-fonts math-p)
  (do-table (key value)
    (cond ((= key lua:+lua-tnumber+)
           (let ((code (integer-at -2)))
             (when (>= code 0)
               (read-character table state id font code local-fonts math-p))))
          ((= key lua:+lua-tstring+)
           (let ((boundary (cdr (assoc (text-at state -2)
                                       `(("left_boundary" . ,fonts:+left-boundary+)
                                         ("right_boundary" . ,fonts:+right-boundary+))
                                       :test #'string=))))
             (when boundary
               (read-character table state id font boundary local-fonts math-p)))))))

(defun font-from-lua (table state id)
  "font_from_lua: set up font ID from the table on the top of the stack of STATE, which is popped."
  (let* ((top (1- (lua:lua-get-top state))) (font (existing-font table id)))
    (with-access (table state)
      (let ((cache (loose-text-field state "cache"))
            (local-fonts nil) (math-p nil))
        (read-names table state id font)
        (read-numbers table font)
        (read-kinds state font)
        (setf local-fonts
              (or (read-local-fonts
                   table state id font
                   (lambda (i)
                     (fail table "font"
                           "invalid local font at index ~d in lua-loaded font '~a' (1)"
                           i (font-label font))))
                  (and (/= (fonts:texfont-type font) fonts:+virtual-font+) (vector 0 id 0))))
        (setf math-p (not (boolean-field "nomath")))
        (read-parameters state font)
        (cond (math-p
               (read-math-constants state font)
               (when (boolean-field "oldmath") (setf (fonts:texfont-old-math font) t)))
              (t (setf (fonts:texfont-old-math font) t)))
        (read-cid-info state font)
        (if (table-type-p (push-field "characters"))
            (multiple-value-bind (count first last) (character-range -1 0 (constantly t))
              (cond ((plusp count)
                     (setf (fonts:font-bc font) first (fonts:font-ec font) last)
                     (read-characters table state id font local-fonts math-p)
                     (drop *p* 1)
                     (read-expansion font))
                    ;; The table of characters stays on the stack and is what LuaTeX saves.
                    (t (warn-of table "lua-loaded font '~d' with name '~a' has no characters"
                                id (font-label font))))
              (setf (fonts:texfont-cache font)
                    (cond ((equal cache "no") -1)
                          ((equal cache "renew") 0)
                          (t (lua:lua-raw-ref state)))))
            (warn-of table "lua-loaded font '~d' with name '~a' has no character table"
                     id (font-label font)))))
    (lua:lua-set-top state top)
    id))

(defun forget-character (font code)
  "What characters_from_lua clears before it reads a character again."
  (let ((char (fonts:find-char font code)))
    (when char
      (setf (fonts:char-info-name char) nil
            (fonts:char-info-to-unicode char) nil
            (fonts:metric-kerns char) '()
            (fonts:metric-ligatures char) '()
            (fonts:char-info-vertical-variants char) '()
            (fonts:char-info-horizontal-variants char) '()
            (fonts:char-packet font code) nil))))

(defun characters-from-lua (table state id)
  "characters_from_lua: add the characters of the table on the top of the stack of STATE to font ID.
Leaves the table there."
  (let ((top (lua:lua-get-top state)) (font (existing-font table id)))
    (with-access (table state)
      (let ((math-p (not (boolean-field "nomath"))) (local-fonts nil))
        (setf (fonts:texfont-type font)
              (enum-field state "type" *font-types* (fonts:texfont-type font))
              local-fonts
              (or (read-local-fonts
                   table state id font
                   (lambda (i)
                     (declare (ignore i))
                     (fail table "font" "invalid local font in lua-loaded font '~a' (3)"
                           (font-label font))))
                  (if (= (fonts:texfont-type font) fonts:+virtual-font+)
                      (fail table "font" "invalid local fonts in lua-loaded font '~a' (4)"
                            (font-label font))
                      (vector 0 id 0))))
        (when (table-type-p (push-field "characters"))
          (multiple-value-bind (count first last)
              (character-range (fonts:font-bc font) (fonts:font-ec font)
                               (lambda (code) (not (gethash code (fonts:font-chars font)))))
            (when (plusp count)
              (setf (fonts:font-bc font) first (fonts:font-ec font) last)
              (do-table (key value)
                (when (= key lua:+lua-tnumber+)
                  (let ((code (integer-at -2)))
                    (when (>= code 0)
                      (forget-character font code)
                      (read-character table state id font code local-fonts math-p))))))))))
    (lua:lua-set-top state top)
    id))
