(in-package :lisptex.math.tests)

;;; Fonts made from tables, defined here with MAKE-TABLE-FONT and in LuaTeX with font.define:
;;; OpenType math fonts with MATH constants, variants, parts and math kerns, and traditional
;;; fonts without constants.

(defparameter *table-font-kinds*
  '((11 "otK" 655360 :full) (12 "otL" 458752 :full) (13 "otM" 327680 :full)
    (14 "otN" 655360 :sparse) (15 "otO" 655360 :old) (16 "otP" 655360 :symbols)
    (17 "otQ" 524288 :plain))
  "Number, name, size and kind.")

(defun scaled-part (size thousandths)
  (round (* size thousandths) 1000))

(defun random-parts (size)
  "Parts of a recipe. An extender advances by more than it can overlap, or neither LuaTeX nor
we would ever reach a size by repeating it."
  (loop repeat (between 1 4)
        collect (let ((extender (pick 0 0 1)))
                  (list :glyph (between 0 129)
                        :start (scaled-part size (pick 0 0 50 150 -20))
                        :end (scaled-part size (pick 0 0 50 150 300))
                        :advance (scaled-part size (if (zerop extender)
                                                       (pick 0 300 500 800 1200)
                                                       (pick 300 500 800 1200)))
                        :extender extender))))

(defun random-math-kern (size)
  (loop for corner in '(:top-right :top-left :bottom-right :bottom-left)
        when (chance 0.7)
          append (list corner
                       (loop with height = (scaled-part size (between -200 300))
                             repeat (between 1 3)
                             append (list height (scaled-part size (between -150 150)))
                             do (incf height (scaled-part size (between 0 300)))))))

(defun hot-pairs (code size)
  "Kerns and ligatures of every type among the characters 65 to 68, which the generators pick
often, so that neighbours meet them. A ligature gives one of the characters 120 to 127, which
have no ligatures and are in none: a font may not send the ligature mechanism in circles."
  (let ((others (remove code '(65 66 67 68))))
    (list :kerns (list (cons (first others) (scaled-part size (pick -100 -50 50 100))))
          :ligatures (list (list* (second others) (pick 0 1 2 3) (between 120 127))
                           (list* (third others) (pick 5 6 7 11) (between 120 127))
                           (list* code (pick 0 1 2 5 6) (between 120 127))))))

(defun random-table-char (code size kind)
  (flet ((some-of (probability value) (if (chance probability) value 0)))
    (append
     (list :width (scaled-part size (pick 0 278 500 500 722 1000 (between 100 1200)))
           :height (scaled-part size (if (eq kind :symbols)
                                         (pick 431 683 750 (between 100 900))
                                         (pick 0 431 683 750 (between 0 900))))
           :depth (scaled-part size (pick 0 0 194 250 (between 0 400)))
           :italic (some-of 0.35 (scaled-part size (between -50 250))))
     (when (chance 0.15) (list :vert-italic (scaled-part size (between -50 200))))
     (when (and (member kind '(:full :sparse :old)) (chance 0.5))
       (list :top-accent (scaled-part size (between -100 700))))
     (unless (eq kind :plain)
       (append
        (when (and (< code 120) (chance 0.3)) (list :next (between (1+ code) (+ code 6))))
        (if (eq kind :symbols)
            (when (chance 0.2)
              (list :extensible (list (pick 0 (between 1 127)) (pick 0 0 (between 1 127))
                                      (pick 0 (between 1 127)) (pick 0 (between 1 127)))))
            (append
             (when (chance 0.25) (list :vert-variants (random-parts size)))
             (when (chance 0.2) (list :horiz-variants (random-parts size)))
             (when (chance 0.3) (list :mathkern (random-math-kern size)))))))
     (when (<= 65 code 68)
       (hot-pairs code size))
     (when (and (not (<= 65 code 68)) (chance 0.1))
       (list :kerns (remove-duplicates
                     (loop repeat (between 1 3)
                           collect (cons (between 0 127) (scaled-part size (between -100 100))))
                     :key #'car)))
     (when (and (not (<= 65 code 68)) (< code 120) (chance 0.12))
       (list :ligatures (remove-duplicates
                         (loop repeat (between 1 2)
                               collect (list* (between 0 119) (pick 0 0 1 2 3 5 6 7 11)
                                              (between 120 127)))
                         :key #'car))))))

(defun random-constants (size kind)
  (loop for name in (rest (math-constant-names))
        unless (and (eq kind :sparse) (chance 0.4))
          collect (cons name
                        (cond ((search "Percent" name) (pick 60 70 80 50))
                              ((search "Factor" name) (pick 0 500 1000 1200))
                              ((search "Thickness" name) (scaled-part size (pick 40 60 0)))
                              ((string= name "DisplayOperatorMinHeight")
                               (scaled-part size (pick 0 1300 1800)))
                              (t (scaled-part size (pick 0 50 150 250 400 677 (between -50 900))))))))

(defun random-table-font (name size kind)
  (list :name name :size size
        :parameters (loop repeat (ecase kind
                                   ((:full :sparse :old) (pick 7 8 22))
                                   (:symbols 22)
                                   (:plain 13))
                          for n from 1
                          collect (case n
                                    (1 (pick 0 16384))
                                    (6 size)
                                    (5 (scaled-part size 431))
                                    (t (scaled-part size (pick 0 40 100 250 333 400 (between 0 700))))))
        :math-constants (and (member kind '(:full :sparse :old)) (random-constants size kind))
        :old-math (eq kind :old)
        :no-math (eq kind :plain)
        :characters (loop for code from 0 below 130
                          unless (and (chance 0.04) (/= code 65))
                            collect (cons code (random-table-char code size kind)))))

(defparameter *table-fonts*
  (let ((*random-state* (sb-ext:seed-random-state 20261223)))
    (loop for (number name size kind) in *table-font-kinds*
          collect (list number (pick -1 65 100) (random-table-font name size kind))))
  "Number, \\skewchar and description of each font.")

(defun table-font-object (description)
  (make-table-font :name (getf description :name) :size (getf description :size)
                   :parameters (getf description :parameters)
                   :math-constants (getf description :math-constants)
                   :old-math (getf description :old-math)
                   :no-math (getf description :no-math)
                   :characters (getf description :characters)))

(defun lua-parts (parts stream)
  (write-string "{" stream)
  (dolist (part parts)
    (format stream "{glyph=~d,start=~d,['end']=~d,advance=~d,extender=~d},"
            (getf part :glyph) (getf part :start) (getf part :end) (getf part :advance)
            (getf part :extender)))
  (write-string "}" stream))

(defun lua-character (code description stream)
  (format stream "[~d]={" code)
  (loop for (key value) on description by #'cddr
        do (ecase key
             ((:width :height :depth :italic :next)
              (format stream "~(~a~)=~d," key value))
             (:vert-italic (format stream "vert_italic=~d," value))
             (:top-accent (format stream "top_accent=~d," value))
             (:extensible
              (destructuring-bind (top mid bot rep) value
                (format stream "extensible={top=~d,mid=~d,bot=~d,rep=~d}," top mid bot rep)))
             (:vert-variants (write-string "vert_variants=" stream) (lua-parts value stream)
              (write-string "," stream))
             (:horiz-variants (write-string "horiz_variants=" stream) (lua-parts value stream)
              (write-string "," stream))
             (:mathkern
              (write-string "mathkern={" stream)
              (loop for (corner pairs) on value by #'cddr
                    do (format stream "~a={~{{height=~d,kern=~d},~}},"
                               (substitute #\_ #\- (string-downcase corner)) pairs))
              (write-string "}," stream))
             (:kerns (format stream "kerns={~:{[~d]=~d,~}},"
                             (loop for (char . amount) in value collect (list char amount))))
             (:ligatures (format stream "ligatures={~:{[~d]={type=~d,char=~d},~}},"
                                 (loop for (char type . replacement) in value
                                       collect (list char type replacement))))))
  (format stream "},~%"))

(defun lua-font (description stream)
  (format stream "{name='~a',type='real',size=~d,designsize=~d,~%" (getf description :name)
          (getf description :size) (getf description :size))
  (format stream "parameters={~{~d,~}},~%" (getf description :parameters))
  (cond ((getf description :math-constants)
         (format stream "MathConstants={~:{~a=~d,~}},~%"
                 (loop for (name . value) in (getf description :math-constants)
                       collect (list name value)))
         (when (getf description :old-math) (format stream "oldmath=true,~%")))
        ((getf description :no-math) (format stream "nomath=true,~%")))
  (format stream "characters={~%")
  (loop for (code . character) in (getf description :characters)
        do (lua-character code character stream))
  (format stream "}}"))

(defun table-fonts-lua ()
  "Lua source that defines the fonts and names them for TeX."
  (with-output-to-string (s)
    (loop for (number nil description) in *table-fonts*
          do (format s "do local id = font.define(")
             (lua-font description s)
             (format s ")~%assert(id == ~d, 'font number ' .. id)~%tex.definefont('~a', id) end~%"
                     number (getf description :name)))))
