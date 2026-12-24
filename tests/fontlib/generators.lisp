(in-package :lisptex.fontlib.tests)

;;; Font tables as trees: (:TABLE (key . value) ...) with strings and integers as keys. A value is a
;;; number, a string, T, :FALSE, a table or (:LUA text). A program is a list of steps, each a list of
;;; strings and trees that are put one after the other.

(defun between (low high) (+ low (random (1+ (- high low)))))
(defun chance (probability) (< (random 1.0) probability))
(defmacro pick (&rest forms)
  (let ((n (length forms)))
    `(case (random ,n) ,@(loop for form in forms for i from 0 collect `(,i ,form)))))
(defun one-of (sequence) (elt sequence (random (length sequence))))

(defun lua-text (value)
  (etypecase value
    ((eql t) "true")
    ((eql :false) "false")
    (string (with-output-to-string (out)
              (write-char #\' out)
              (loop for char across value
                    do (if (or (find char "'\\") (< (char-code char) 32) (> (char-code char) 126))
                           (format out "\\~3,'0d" (char-code char))
                           (write-char char out)))
              (write-char #\' out)))
    (integer (format nil "~d" value))
    (float (format nil "~,4f" value))
    (cons (ecase (first value)
            (:lua (second value))
            (:table (format nil "{~{[~a]=~a~^, ~}}"
                            (loop for (key . value) in (rest value)
                                  collect (lua-text key) collect (lua-text value))))))))

(defun step-text (step)
  (format nil "~{~a~}" (mapcar (lambda (part) (if (stringp part) part (lua-text part))) step)))
(defun program-text (steps) (format nil "~{~a~%~}" (mapcar #'step-text steps)))

(defun table (&rest entries) (cons :table (remove nil entries)))
(defun items (values) (cons :table (loop for value in values for i from 1 collect (cons i value))))

(defun odd-value (value)
  "VALUE, or now and then something else in its place."
  (if (chance 0.97)
      value
      (pick "12" "x" 1.5 -2.5 t :false (table) (table '("a" . 1)) 3000000000 -1 0)))

(defmacro maybe (probability key value)
  `(and (chance ,probability) (cons ,key (odd-value ,value))))

(defmacro maybe-word (probability key value)
  "Like MAYBE. LuaTeX reads past its tables of words for numbers outside of them."
  `(and (chance ,probability)
        (cons ,key (if (chance 0.95) ,value (pick "x" 0 1 1.4 t :false (table))))))

(defun dimension () (pick 0 (between -100 100) (between -2000000 2000000) (between 0 700000)
                          (/ (between 0 9999999) 8.0)))

;;; Characters

(defparameter *codes* '(0 1 65 66 67 68 69 97 98 255 256 1000 8364 55295 57343 65535 65536 120000
                        1114111))
(defun code () (if (chance 0.7) (between 65 69) (one-of *codes*)))

(defun unicode-list ()
  (items (loop repeat (between 0 4) collect (pick (between 65 90) 55295 65535 65536 128512))))

(defun distinct (function count)
  "Up to COUNT entries (key . value) with different keys."
  (remove-duplicates (loop repeat count collect (funcall function)) :key #'car :test #'equal))

(defun kerns ()
  (cons :table
        (distinct (lambda ()
                    (cons (pick (code) (code) (code) (code) "right_boundary" (if (chance 0.1) -5 66)
                                (if (chance 0.1) "other" 67))
                          (odd-value (dimension))))
                  (between 0 5))))

(defun ligature ()
  "LuaTeX does not stop when ligatures of an unhappy type make each other, so results lie outside of
the left and right characters of ligatures."
  (table (maybe 0.97 "char" (between 70 75))
         (maybe-word 0.9 "type" (pick (one-of '("=:" "=:|" "|=:" "|=:|" "=:|>" "|=:>" "|=:|>" "|=:|>>"
                                           "bad"))
                                 (one-of '(0 1 2 3 5 6 7 11))))))

(defun ligatures ()
  (cons :table
        (distinct (lambda ()
                    (cons (pick (code) (between 65 69) "right_boundary" (if (chance 0.1) -5 66))
                          (if (chance 0.95) (ligature) (pick 1 "x"))))
                  (between 0 4))))

(defun parts ()
  (items (loop repeat (between 0 4)
               collect (table (maybe 0.95 "glyph" (code)) (maybe 0.5 "extender" (between 0 1))
                              (maybe 0.7 "start" (dimension)) (maybe 0.7 "end" (dimension))
                              (maybe 0.9 "advance" (dimension))))))

(defun math-kerns ()
  (flet ((corner (name)
           (maybe 0.6 name
                  (items (loop repeat (between 0 3)
                               collect (table (maybe 0.95 "height" (dimension))
                                              (maybe 0.95 "kern" (dimension))))))))
    (table (corner "top_left") (corner "top_right") (corner "bottom_left")
           (corner "bottom_right"))))

(defun extensible ()
  (flet ((piece () (pick 0 (code))))
    (table (maybe 0.6 "top" (piece)) (maybe 0.6 "bot" (piece)) (maybe 0.6 "mid" (piece))
           (maybe 0.6 "rep" (piece)))))

(defun command ()
  "A command of a virtual character. Left out is what makes LuaTeX write past the end of a packet:
empty strings, and {'font', 0} before a character."
  (items
   (pick (list "char" (code)) (list "char" (code)) (list "font" (between 1 3))
         (list "slot" (between 0 3) (code)) (list "push") (list "pop") (list "nop")
         (list "comment" "text") (list "rule" (dimension) (dimension)) (list "right" (dimension))
         (list "down" (dimension)) (list "special" "pdf: q")
         (list "pdf" "0 0 m") (list "pdf" (pick "page" "direct" "text" "raw" "origin" "font" "x" 2)
                                    "1 0 l")
         (list "pdf" "mode" (pick "page" "direct" "text" "raw" "origin" "font" "x"))
         (list "lua" (pick "x = 1" '(:lua "function() end")))
         (list "node" '(:lua "node.new('hlist')")))))

(defun commands () (items (loop repeat (between 0 6) collect (command))))

(defun character-tree (kind)
  (apply #'table
         (append
          (list (maybe 0.95 "width" (dimension)) (maybe 0.8 "height" (dimension))
                (maybe 0.8 "depth" (dimension)) (maybe 0.3 "italic" (dimension))
                (maybe 0.2 "expansion_factor" (between 0 1200))
                (maybe 0.2 "left_protruding" (between -200 1000))
                (maybe 0.2 "right_protruding" (between -200 1000))
                (maybe 0.1 "used" (pick t :false)) (maybe 0.3 "name" (pick "A" "alpha" 65))
                (maybe 0.4 "index" (between 0 70000))
                (maybe 0.3 "tounicode" (pick "0041" (between -1 1200000) (unicode-list) 55295))
                (maybe 0.5 "kerns" (kerns)) (maybe 0.4 "ligatures" (ligatures)))
          (when (eq kind :math)
            (list (maybe 0.4 "vert_italic" (dimension)) (maybe 0.4 "top_accent" (dimension))
                  (maybe 0.3 "bot_accent" (dimension)) (maybe 0.3 "next" (code))
                  (maybe 0.2 "extensible" (extensible)) (maybe 0.3 "vert_variants" (parts))
                  (maybe 0.2 "horiz_variants" (parts)) (maybe 0.4 "mathkern" (math-kerns))))
          (when (eq kind :virtual) (list (maybe 0.8 "commands" (commands)))))))

(defun characters (kind)
  (cons :table
        (append (distinct (lambda () (cons (code) (odd-value (character-tree kind)))) (between 0 9))
                (when (chance 0.3) (list (cons "left_boundary" (character-tree kind))))
                (when (chance 0.3) (list (cons "right_boundary" (character-tree kind))))
                (when (chance 0.02) (list (cons "70" (character-tree kind)))))))

;;; Fonts

(defun parameters ()
  (let ((names '("slant" "space" "space_stretch" "space_shrink" "x_height" "quad" "extra_space")))
    (if (chance 0.5)
        (cons :table (append (loop for name in names when (chance 0.8)
                                   collect (cons name (odd-value (dimension))))
                             (when (chance 0.3) (list (cons (between 8 24) (dimension))))
                             (when (chance 0.1) (list (cons "unknown" 1)))))
        (items (loop repeat (between 0 24) collect (odd-value (dimension)))))))

(defun math-constants ()
  (let ((names (subseq (math:math-constant-names) 0 63)))
    (cons :table (distinct (lambda ()
                             (let ((n (between 1 62)))
                               ;; One constant may not have both names: the order would matter.
                               (cons (if (evenp n) n (elt names n)) (dimension))))
                           (between 0 40)))))

(defun local-fonts ()
  (items (loop repeat (between 1 3)
               collect (pick (table (cons "id" (between 0 4))) (table (cons "id" "2"))
                             (table (cons "name" "cmr10"))
                             (table (cons "name" "cmti10") (cons "size" (between 100000 900000)))
                             (table (cons "name" "random"))
                             (if (chance 0.1) (table (cons "size" 3)) (table (cons "id" 1)))))))

(defun drop-names (tree)
  "LuaTeX dies of a font with a full name only."
  (if (assoc "name" (rest tree) :test #'equal)
      tree
      (cons :table (remove "fullname" (rest tree) :key #'car :test #'equal))))

(defun font-tree (&optional (kind (pick :plain :wide :math :virtual)))
  (drop-names (apply #'table
         (append
          (list (unless (chance 0.02) (cons "name" (pick "random" "fòo" "fÃ²o" "cmr10")))
                (maybe 0.3 "area" "some/") (maybe 0.4 "filename" "/a/b.otf")
                (maybe 0.4 "fullname" "Random") (maybe 0.4 "psname" "Random-PS")
                (maybe 0.2 "encodingname" "enc") (maybe 0.9 "size" (between 300000 1300000))
                (maybe 0.7 "designsize" (between 300000 1300000))
                (maybe 0.3 "checksum" (pick (between 0 100000) (between 0 4294967295)))
                (maybe 0.2 "slant" (between -3000 3000)) (maybe 0.2 "extend" (between -6000 6000))
                (maybe 0.2 "squeeze" (between -6000 6000)) (maybe 0.2 "width" (between -100 6000))
                (maybe 0.2 "mode" (between -1 5)) (maybe 0.3 "tounicode" (between 0 1))
                (maybe 0.2 "units_per_em" (pick 1000 2048)) (maybe 0.2 "direction" (between 0 3))
                (maybe 0.2 "streamprovider" (between 0 3)) (maybe 0.2 "subfont" (between 0 3))
                (maybe 0.1 "used" (pick t :false)) (maybe 0.2 "attributes" (pick "/Foo 1" ""))
                (maybe-word 0.3 "embedding" (pick "no" "subset" "full" "unknown" "bad" 2))
                (maybe-word 0.1 "writingmode" (pick "vertical" "horizontal" 1))
                (maybe-word 0.1 "identity" (pick "vertical" "horizontal" 1))
                (maybe-word 0.2 "cache" (pick "no" "yes" "renew")) (maybe 0.1 "hyphenchar" 45)
                (maybe 0.1 "skewchar" 66) (maybe 0.9 "parameters" (parameters))
                (maybe 0.1 "nomath" (pick t :false)) (maybe 0.1 "oldmath" (pick t :false))
                (when (chance 0.3) (cons "step" (between -1 60)))
                (when (chance 0.3) (cons "stretch" (between -10 1100)))
                (when (chance 0.3) (cons "shrink" (between -10 600)))
                (unless (chance 0.02) (cons "characters" (characters kind))))
          (case kind
            (:plain (list (maybe-word 0.5 "type" "real") (maybe-word 0.5 "format" (pick "type1" "type3"))
                          (maybe 0.2 "encodingbytes" (between 0 2))))
            (:wide (list (cons "type" "real") (cons "format" (pick "opentype" "truetype"))
                         (maybe 0.3 "encodingbytes" (between 0 2))
                         (maybe 0.3 "cidinfo" (table '("registry" . "Adobe")
                                                     '("supplement" . 1)))))
            (:math (list (maybe 0.9 "MathConstants" (math-constants))
                         (maybe-word 0.5 "format" "opentype")))
            (:virtual (list (cons "type" (pick "virtual" 1))
                            (cons "fonts" (local-fonts)))))))))

(defun addition ()
  "The argument of font.addcharacters."
  (let ((kind (pick :plain :math :virtual)))
    (table (cons "characters" (characters kind)) (maybe 0.1 "nomath" t)
           (when (or (eq kind :virtual) (chance 0.7))
             (cons "fonts" (local-fonts))))))

(defun codes-run () (items (loop repeat (between 1 8) collect (between 65 75))))

(defun later-step ()
  (let ((n (between 1 9)))
    (pick (list (format nil "call('getcopy', font.getcopy, pick(~d))" n))
          (list (format nil "call('getparameters', font.getparameters, pick(~d))" n))
          (list (format nil "run(pick(~d), " n) (codes-run) ", "
                (between 0 6000000) ", "
                (pick "exactly" "additional" "cal_expand_ratio" "subst_ex_font") ")")
          (list (format nil "run(pick(~d), " n) (codes-run) ", 0, 'additional')")
          (list (format nil "call('setexpansion', font.setexpansion, pick(~d), ~d, ~d, ~d)"
                        n (* 10 (between 0 20)) (* 10 (between 0 20)) 10))
          (list (format nil "call('setfont', font.setfont, pick(~d), " n) (font-tree) ")")
          (list (format nil "call('addcharacters', font.addcharacters, pick(~d), " n) (addition) ")")
          (list (format nil "call('frozen', font.frozen, pick(~d))" n))
          (list "write(tostring(font.max()))")
          (list (format nil "call('nextid', font.nextid~a)" (pick "" ", true" ", false"))))))

(defun program (kinds)
  "Define fonts and look at them. Every font is shown at the end."
  (append (loop repeat (between 1 2)
                collect (list "define(" (font-tree (one-of kinds)) ")"))
          (loop repeat (between 1 5) collect (later-step))
          (list (list "for i = 1, #F do call('font', font.getcopy, F[i]) end"))))

(defun changing-program ()
  "Define one font and give it other characters again and again, so that some leave and enter the range
from the first to the last."
  (append (list (list "define(" (font-tree) ")"))
          (loop repeat (between 2 6)
                collect (pick (list "call('setfont', font.setfont, F[1], " (font-tree) ")")
                              (list "call('addcharacters', font.addcharacters, F[1], " (addition) ")")
                              (list "run(F[1], " (codes-run) ", 0, 'additional')")
                              (list "call('font', font.getcopy, F[1])")))
          (list (list "call('font', font.getcopy, F[1])"))))

;;; Shrinking

(defun without-one (list)
  (loop for i from 0 below (length list)
        collect (append (subseq list 0 i) (nthcdr (1+ i) list))))

(defun simpler-values (value)
  (when (and (consp value) (eq (first value) :table))
    (append (mapcar (lambda (entries) (cons :table entries)) (without-one (rest value)))
            (loop for (key . inner) in (rest value) for i from 0
                  append (loop for simpler in (simpler-values inner)
                               collect (let ((copy (copy-list value)))
                                         (setf (nth (1+ i) copy) (cons key simpler))
                                         copy))))))

(defun allowed-step-p (step)
  (notany (lambda (part)
            (and (consp part) (eq :table (first part))
                 (assoc "fullname" (rest part) :test #'equal)
                 (not (assoc "name" (rest part) :test #'equal))))
          step))

(defun simpler-programs (steps)
  (remove-if-not
   (lambda (steps) (every #'allowed-step-p steps))
   (append (without-one steps)
          (loop for step in steps for i from 0
                append (loop for part in step for j from 0
                             append (loop for simpler in (simpler-values part)
                                          collect (let ((steps (copy-list steps))
                                                        (step (copy-list step)))
                                                    (setf (nth j step) simpler
                                                          (nth i steps) step)
                                                    steps)))))))
