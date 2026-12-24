(in-package :lisptex.fonts)

;;; The whole of texfont.c's font record. FONT and METRIC hold what a TFM file gives; these
;;; structures add what TeX or Lua can set, so that a texfont can stand wherever a FONT is wanted.

(defconstant +no-accent+ (- (ash 1 31)) "An accent position that was not given.")

(defstruct (char-info (:include metric))
  "A character. The variants are lists of structures of the module that uses them; MATH-KERNS has
the cut-in kerns by corner (top right, bottom right, bottom left, top left), each a vector of
heights and kerns alternating or NIL."
  (name nil :type (or null string))
  (index 0 :type (unsigned-byte 16))
  (vertical-italic 0 :type scaled)
  (top-accent 0 :type scaled)
  (bottom-accent 0 :type scaled)
  (expansion-factor 0 :type scaled)
  (left-protrusion 0 :type scaled)
  (right-protrusion 0 :type scaled)
  (used nil :type boolean)
  (to-unicode nil :type (or null string))
  (vertical-variants '() :type list)
  (horizontal-variants '() :type list)
  (math-kerns nil :type (or null (simple-vector 4))))

(defconstant +unknown-font+ 0)
(defconstant +virtual-font+ 1)
(defconstant +real-font+ 2)

(defstruct (texfont (:include font (bc 1) (ec 0)))
  "TYPE, FORMAT, WRITING-MODE, IDENTITY and EMBEDDING are LuaTeX's numbers. CACHE is LuaTeX's
font_cache_id: positive for a Lua table kept in the registry. NOTDEF is the character LuaTeX gives
to code that asks for one out of range."
  (area nil :type (or null string))
  (file-name nil :type (or null string))
  (full-name nil :type (or null string))
  (ps-name nil :type (or null string))
  (encoding-name nil :type (or null string))
  (units-per-em 0 :type scaled)
  (encoding-bytes 0 :type (signed-byte 8))
  (stream-provider 0 :type (signed-byte 8))
  (old-math nil :type boolean)
  (to-unicode 0 :type (signed-byte 8))
  (slant 0 :type scaled)
  (extend 1000 :type scaled)
  (squeeze 1000 :type scaled)
  (line-width 0 :type scaled)
  (mode 0 :type scaled)
  (hyphen-char 45 :type scaled)
  (skew-char -1 :type scaled)
  (used nil :type boolean)
  (touched nil :type boolean)
  (attributes nil :type (or null string))
  (type +unknown-font+ :type scaled)
  (format 0 :type scaled)
  (writing-mode 0 :type scaled)
  (identity 0 :type scaled)
  (embedding 0 :type scaled)
  (sub-font 0 :type scaled)
  (cid-registry nil :type (or null string))
  (cid-ordering nil :type (or null string))
  (cid-version 0 :type scaled)
  (cid-supplement 0 :type scaled)
  (math-constants (vector nil) :type simple-vector)
  (max-stretch 0 :type scaled)
  (max-shrink 0 :type scaled)
  (step 0 :type scaled)
  (cache 0 :type fixnum)
  (ligatures-disabled nil :type boolean)
  (last-char nil :type (or null scaled))
  (notdef (make-char-info :name ".notdef") :type char-info))

(defun complete-font (font make-variants)
  "FONT, as LOAD-TFM returns it, as a texfont that shares its tables. MAKE-VARIANTS turns the pairs
of RECIPE-VARIANTS into the structures for the vertical variants."
  (declare (type font font) (type function make-variants))
  (flet ((complete (metric index expansion-factor)
           (let ((recipe (metric-extensible metric)))
             (make-char-info
              :width (metric-width metric) :height (metric-height metric)
              :depth (metric-depth metric) :italic (metric-italic metric)
              :tag (metric-tag metric) :remainder (metric-remainder metric)
              :extensible recipe :ligatures (metric-ligatures metric)
              :kerns (metric-kerns metric) :index index :expansion-factor expansion-factor
              :vertical-variants (and recipe
                                      (funcall make-variants (recipe-variants recipe)))))))
    (let ((chars (make-hash-table))
          (bchar (font-right-boundary-code font))
          (last nil))
      (loop for code from (font-bc font) to (font-ec font)
            for metric = (find-char font code)
            when metric
              do (setf (gethash code chars) (complete metric code 1000)
                       last code))
      (make-texfont
       :name (font-name font) :checksum (font-checksum font)
       :design-size (font-design-size font) :size (font-size font)
       :bc (font-bc font) :ec (font-ec font) :direction (font-direction font)
       :chars chars :last-char last
       :left-boundary (let ((left (font-left-boundary font))) (and left (complete left 0 0)))
       :right-boundary (cond ((null bchar) nil)
                             ((gethash bchar chars) (copy-char (gethash bchar chars)))
                             (t (make-char-info :name ".notdef")))
       :right-boundary-code bchar
       :params (font-params font) :vf (font-vf font)))))

(defun ensure-char (font code)
  "get_charinfo: the character CODE, made if there is none. Codes outside bc to ec give the
character that stands for missing ones."
  (declare (type texfont font) (type scaled code))
  (cond ((<= (font-bc font) code (font-ec font))
         (or (gethash code (font-chars font))
             (setf (texfont-last-char font) code
                   (gethash code (font-chars font)) (make-char-info :expansion-factor 1000))))
        ((= code +left-boundary+)
         (or (font-left-boundary font) (setf (font-left-boundary font) (make-char-info))))
        ((= code +right-boundary+)
         (or (font-right-boundary font) (setf (font-right-boundary font) (make-char-info))))
        (t (texfont-notdef font))))

(defun math-kerns-at (char corner)
  "The kerns of CORNER (:TOP-RIGHT :BOTTOM-RIGHT :BOTTOM-LEFT :TOP-LEFT) of CHAR, or NIL."
  (let ((kerns (char-info-math-kerns char)))
    (and kerns (svref kerns (corner-index corner)))))

(defun corner-index (corner)
  (ecase corner (:top-right 0) (:bottom-right 1) (:bottom-left 2) (:top-left 3)))

(defun (setf math-kerns-at) (value char corner)
  (setf (svref (or (char-info-math-kerns char)
                   (setf (char-info-math-kerns char) (vector nil nil nil nil)))
               (corner-index corner))
        value))

;;; Virtual characters

(defun char-packet (font code)
  "The packet of CODE as RUN-PACKET takes it, or NIL if it is not a virtual character. Fonts made in
Lua add to the commands of VF files (:PDF mode octets), (:PDF-MODE mode), (:NODE node),
(:LUA reference), (:IMAGE reference) and (:SCALE factor)."
  (let ((vf (font-vf font)))
    (and vf (find-char font code) (values (gethash code (vf-packets vf))))))

(defun (setf char-packet) (packet font code)
  "Characters FONT lacks, among them those outside bc to ec, keep the packet they have."
  (cond ((null (find-char font code)))
        (packet
         (unless (font-vf font) (setf (font-vf font) (make-vf)))
         (setf (gethash code (vf-packets (font-vf font))) packet))
        ((font-vf font) (remhash code (vf-packets (font-vf font)))))
  packet)

(defun sp-to-fix (distance size)
  "sp_to_dvi: DISTANCE as a multiple of SIZE in units of 2^-20."
  (declare (type scaled distance size))
  (let ((overflow (- (ash 1 31))))
    (if (zerop size)
        overflow
        (let ((quotient (/ (* distance 16d0) (/ size 65536d0))))
          (if (< -2147483649d0 quotient 2147483648d0) (values (floor quotient)) overflow)))))

;;; Parameters

(defun resized (vector count filler)
  (let ((new (make-array (1+ count) :initial-element filler)))
    (replace new vector)))

(defun set-param-count (font count)
  "set_font_params"
  (unless (= count (1- (length (font-params font))))
    (setf (font-params font) (resized (font-params font) count 0))))

(defun set-param (font n value)
  "set_font_param: \\fontdimen N, extending the font if necessary."
  (when (>= n (length (font-params font))) (set-param-count font n))
  (setf (svref (font-params font) n) value))

(defun set-math-constant (font n value)
  "set_font_math_param. Constants that are not set read as NIL."
  (when (>= n (length (texfont-math-constants font)))
    (setf (texfont-math-constants font) (resized (texfont-math-constants font) n nil)))
  (setf (svref (texfont-math-constants font) n) value))

;;; \copyfont, \letterspacefont, \expandglyphsinfont

(defun copy-char (char)
  "copy_charinfo"
  (let ((copy (copy-char-info char)) (kerns (char-info-math-kerns char)))
    (setf (char-info-used copy) nil
          (char-info-vertical-variants copy)
          (mapcar #'copy-structure (char-info-vertical-variants char))
          (char-info-horizontal-variants copy)
          (mapcar #'copy-structure (char-info-horizontal-variants char)))
    (when kerns (setf (char-info-math-kerns copy) (copy-seq kerns)))
    copy))

(defun copy-packets (vf)
  (let ((copy (copy-vf vf)) (packets (make-hash-table)))
    (loop for code being the hash-keys of (vf-packets vf) using (hash-value packet)
          do (when (find-if (lambda (command) (member (first command) '(:lua :scale))) packet)
               (error 'vf-fatal-error :reason :invalid-dvi-command))
             (setf (gethash code packets) packet))
    (setf (vf-packets copy) packets)
    copy))

(defun copy-texfont-data (font)
  "copy_font. Signals VF-FATAL-ERROR for characters with lua commands, which stop LuaTeX."
  (declare (type texfont font))
  (let ((copy (copy-texfont font)) (chars (make-hash-table)))
    (loop for code being the hash-keys of (font-chars font) using (hash-value char)
          do (setf (gethash code chars) (copy-char char)))
    (setf (font-chars copy) chars
          (font-params copy) (copy-seq (font-params font))
          (texfont-math-constants copy) (copy-seq (texfont-math-constants font))
          (texfont-notdef copy) (copy-char (texfont-notdef font))
          (texfont-cache copy) 0
          (texfont-used copy) nil
          (texfont-touched copy) nil)
    (when (font-left-boundary font)
      (setf (font-left-boundary copy) (copy-char (font-left-boundary font))))
    (when (font-right-boundary font)
      (setf (font-right-boundary copy) (copy-char (font-right-boundary font))))
    (when (font-vf font)
      (setf (font-vf copy) (copy-packets (font-vf font))))
    copy))

(defun remove-ligatures (font)
  "set_no_ligatures. LuaTeX's loop misses the character that was made last."
  (unless (texfont-ligatures-disabled font)
    (flet ((clear (char) (when char (setf (metric-ligatures char) '()))))
      (clear (font-left-boundary font))
      (clear (font-right-boundary font))
      (loop for code being the hash-keys of (font-chars font) using (hash-value char)
            unless (eql code (texfont-last-char font)) do (clear char)))
    (setf (texfont-ligatures-disabled font) t)))

(defun round-xn-over-d (x n d)
  (let ((rounded (floor (+ (* 2 (abs x) n) d) (* 2 d))))
    (if (minusp x) (- rounded) rounded)))

(defun letter-space-font (font number amount &key no-ligatures)
  "letter_space_font: a virtual font that adds AMOUNT thousandths of a quad to the characters of
FONT, which has the NUMBER. The space goes into the packets in scaled points where VF distances
belong, as in LuaTeX."
  (declare (type texfont font) (type (integer -1000 1000) amount))
  (let* ((copy (copy-texfont-data font))
         (quad (font-param copy 6))
         (half (if (minusp amount)
                   (- (round-xn-over-d quad (- amount) 2000))
                   (round-xn-over-d quad amount 2000))))
    (when no-ligatures (remove-ligatures copy))
    (setf (font-name copy) (format nil "~a~:[~;+~]~dls" (font-name font) (plusp amount) amount)
          (texfont-type copy) +virtual-font+)
    (loop for code from (font-bc copy) to (font-ec copy)
          for char = (find-char copy code)
          when char
            do (incf (metric-width char) (* 2 half))
               (setf (char-packet copy code)
                     (list (list :right half) (list :font number) (list :char code)
                           (list :right half))))
    copy))

(defun set-expand-limits (font stretch shrink step)
  "set_expand_params"
  (setf (texfont-max-stretch font) stretch
        (texfont-max-shrink font) shrink
        (texfont-step font) step))

(defun fix-expand-value (font expansion)
  "The multiple of the step of FONT nearest to EXPANSION, within its limits."
  (let* ((limit (if (minusp expansion) (texfont-max-shrink font) (texfont-max-stretch font)))
         (step (texfont-step font))
         (size (abs expansion))
         (fixed (cond ((> size limit) limit)
                      ((or (zerop size) (zerop (rem size step))) size)
                      (t (* step (round-xn-over-d size 1 step))))))
    (if (minusp expansion) (- fixed) fixed)))

;;; \tagcode

(defun tag-code (font code)
  (let ((char (find-char font code)))
    (if char (svref #(0 1 2 4) (metric-tag char)) -1)))

(defun set-tag-code (font code value)
  "Take away what the bits of -VALUE name: 1 ligatures and kerns, 2 the successor, 4 the extensible
recipe."
  (let ((char (find-char font code)) (bits (- (max -7 (min 0 value)))))
    (when char
      (when (or (and (logbitp 2 bits) (= (metric-tag char) +ext-tag+))
                (and (logbitp 1 bits) (= (metric-tag char) +list-tag+)))
        (setf (metric-tag char) +no-tag+))
      (when (logbitp 0 bits)
        (setf (metric-ligatures char) '()
              (metric-kerns char) '())))))
