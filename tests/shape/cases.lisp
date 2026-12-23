(in-package :lisptex.shape.tests)

;;; A case is a list of items and the state the passes read:
;;;   item: (glyph char font language left right uc-hyph subtype attribute)
;;;         (disc subtype penalty pre post replace attribute), the parts being lists of items
;;;         (other type subtype attribute field value ...)
;;; Attribute 0 of a node is ATTRIBUTE, or as TeX has it if that is NIL.

(defstruct (shape-case (:type list) (:conc-name case-))
  items head-p parameters languages attribute tail final-only)

(defparameter *languages*
  '(1 2 3 4)
  "Languages 1 to 3 have patterns, exceptions and their own hjcodes, 4 has nothing.")

(defparameter *patterns*
  '(nil
    "a1b b1c 1ffi f1f e1a .a2b 2h. c1d2 1- -1a d3e a1a b2a g1g f1i i1f l1l o1n e1r n1t s1t"
    "1b1 1c1 1d1 a1 e1 .b2 f1 i1 l1 -1"
    "2a1 h1 1g"
    nil))

(defparameter *exceptions*
  '(nil
    "ab-c a-bc-d{f-}{f}{ff}e ff-i d{x}{y}{ab}[3]c a=b a-b=c-d abcd-e aa{-}{}{} e{}{}{}{}{a}{b}c"
    "a-b a{b-}{c}{d}e a{b}{}{c}{}{d}{}e fi-fi a{-}{-}{bcdef}[2]g ab=cd-ef"
    nil
    nil))

(defparameter *hj-codes*
  '(nil
    nil
    ((97 . 97) (98 . 98) (99 . 99) (100 . 97) (101 . 101) (102 . 102) (103 . 2) (104 . 32)
     (105 . 105) (108 . 3) (65 . 97) (45 . 45))
    ((97 . 97) (98 . 98) (103 . 103) (104 . 104) (45 . 45) (100 . 1))
    nil)
  "Pairs of a character and its code, languages without any using the lccodes.")

(defparameter *parameters*
  '((:hyphen-penalty "hyphenpenalty" 50 0 -7 10000)
    (:ex-hyphen-penalty "exhyphenpenalty" 51 0 700)
    (:automatic-hyphen-penalty "automatichyphenpenalty" 52 0 -3)
    (:exception-penalty "exceptionpenalty" 0 5 10001)
    (:hyphen-penalty-mode "hyphenpenaltymode" 0 1 2 3 4 5 6 7 8 9)
    (:ex-hyphen-char "exhyphenchar" 45 45 45 45 98 0)
    (:automatic-hyphen-mode "automatichyphenmode" 0 0 1 2 3)
    (:compound-hyphen-mode "compoundhyphenmode" 0 1 1)
    (:hyphenation-bounds "hyphenationbounds" 0 1 2 3)
    (:first-valid-language "firstvalidlanguage" 1 1 1 0 3)
    (:discretionary-ligature-mode "discretionaryligaturemode" 0 0 1 2))
  "The keyword of a shaper, the TeX parameter and its values, the default first.")

(defparameter *language-parameters*
  '((:pre "prehyphenchar" 45 45 0 97 -1)
    (:post "posthyphenchar" 0 0 98)
    (:pre-ex "preexhyphenchar" 0 0 99 -1)
    (:post-ex "postexhyphenchar" 0 0 100)
    (:minimum "hyphenationmin" 0 -1 3 6)))

(defun default-values (table)
  (loop for (nil nil default) in table collect default))

(defun substitute-default (keyword value)
  "The default parameters with one other VALUE."
  (loop for (name nil default) in *parameters*
        collect (if (eq name keyword) value default)))

(defun random-values (table)
  (if (chance 0.3)
      (default-values table)
      (loop for (nil nil . values) in table
            collect (if (chance 0.4) (pick-from values) (first values)))))

(defparameter *real-words*
  '("difficult" "office" "ffi" "ff" "fi" "fl" "affine" "AVAT" "Toy" "Village" "waffle" "shuffle"
    "``quoted''" "!`hola?" "?`que?" "--" "---" "a--b" "----" "co-op" "x-ray" "well-known-fact"
    "kv" "ow" "hbk" "fjord" "Tee" "P." "f'" "f!" "a," "ILi" "-" "-f" "<<a>>" ",," "abc"))

(defparameter *real-letters* "ffffiiiillvvaaeonrtsATVWyk-----'`!,.")
(defparameter *dense-letters* "aaabbbccdefgh--")

(defun random-word (dense)
  (cond ((and (not dense) (chance 0.5)) (pick-from *real-words*))
        (t (let ((letters (if dense *dense-letters* *real-letters*)))
             (coerce (loop repeat (between 1 (pick 3 6 12)) collect (pick-from letters))
                     'string)))))

(defun random-attribute ()
  (pick nil nil nil nil 1 2))

(defstruct (style (:type list)) dense font language left right uc-hyph subtype attribute)

(defun random-style (font-count)
  (let ((dense (chance 0.6)))
    (make-style :dense dense
                :font (if dense
                          (between (1+ (length *real-fonts*)) font-count)
                          (between 1 (length *real-fonts*)))
                :language (pick 1 1 1 2 2 3 4 0)
                :left (pick 1 1 2 2 3 0 255) :right (pick 1 1 2 3 3 0 255)
                :uc-hyph (pick 1 1 0) :subtype 1 :attribute (random-attribute))))

(defun glyph-item (char style)
  (list* 'glyph (char-code char) (rest style)))

(defun word-items (word style)
  (map 'list (lambda (char) (glyph-item char style)) word))

(defun random-text-items (style limit)
  (let ((letters (if (style-dense style) *dense-letters* *real-letters*)))
    (loop repeat (random (1+ limit)) collect (glyph-item (pick-from letters) style))))

(defun random-part (style)
  (cond ((chance 0.4) '())
        ((chance 0.08) (append (random-text-items style 2) (list (random-other))
                               (random-text-items style 1)))
        (t (random-text-items style 3))))

(defun random-disc (style)
  (list 'disc (pick 0 0 1 1 2 3) (pick 0 50 10000)
        (if (chance 0.4) (list (glyph-item #\- style)) (random-part style))
        (random-part style) (random-part style) (random-attribute)))

(defparameter *others*
  '(("glue" 0) ("glue" 0) ("glue" 0) ("glue" 0) ("glue" 13) ("penalty" 0) ("kern" 0) ("kern" 0)
    ("kern" 1) ("kern" 2) ("kern" 3) ("hlist" 0) ("vlist" 0) ("rule" 0) ("dir" 0) ("dir" 1)
    ("whatsit" 8) ("math" 0) ("math" 1) ("ins" 0) ("adjust" 0) ("mark" 0) ("local_par" 0)
    ("boundary" 0) ("boundary" 1) ("boundary" 2) ("boundary" 3) ("boundary" 0) ("boundary" 3)
    ("unset" 0) ("margin_kern" 0)))

(defun random-other ()
  (list* 'other (append (pick-from *others*) (list (random-attribute)))))

(defun disturb (items style)
  "Put discretionaries and other nodes among the ITEMS of a word, and change some of them."
  (loop for item in items
        when (chance 0.12) collect (random-disc style)
        when (chance 0.04) collect (random-disc style)
        when (chance 0.05) collect (random-other)
        collect (if (chance 0.04)
                    (let ((change (random 5)) (item (copy-list item)))
                      (case change
                        (0 (setf (nth 3 item) (pick 0 1 2 3 4)))
                        (1 (setf (nth 7 item) (pick 0 0 2 4 12 20 5)))
                        (2 (setf (nth 8 item) (random-attribute)))
                        (3 (setf (nth 2 item) (pick 1 7)))
                        (4 (setf (nth 1 item) (pick 65 98 45 102))))
                      item)
                    item)
        when (and (char= #\- (code-char (nth 1 item))) (chance 0.1))
          collect (random-disc style)))

(defun readable-neighbours (items)
  "ITEMS with glue between a glyph whose language has weighted characters and a node too short for
the fields that LuaTeX looks up in the node after a break. It would find part of another node."
  (loop for (item next) on items
        collect item
        when (and (eq 'glyph (first item)) (member (nth 3 item) '(2 3))
                  (eq 'other (first next))
                  (member (second next) '("penalty" "boundary" "adjust" "whatsit")
                          :test #'string=))
          collect (list 'other "glue" 0 nil)))

(defun random-items (font-count)
  (loop repeat (between 1 (pick 1 3 6))
        for style = (random-style font-count)
        append (let ((items (word-items (random-word (style-dense style)) style)))
                 (if (chance 0.7) (disturb items style) items))
        append (if (chance 0.85) (list (list 'other "glue" 0 nil)) (list (random-other)))))

(defun random-case (font-count)
  (let ((items (random-items font-count)))
    (when (chance 0.5) (setf items (butlast items)))
    (make-shape-case :items (readable-neighbours (or items (list (random-other))))
                     :head-p (chance 0.9)
                     :parameters (random-values *parameters*)
                     :languages (loop for nil in *languages*
                                      collect (random-values *language-parameters*))
                     :attribute (pick nil nil 7)
                     :tail (if (chance 0.8) nil (between 0 (1- (max 1 (length items)))))
                     :final-only (chance 0.5))))

(defparameter *hyphenation-words*
  '("abc" "abcd" "abcde" "ffi" "dabc" "ebc" "abcdefg" "fifi" "aa" "abghi" "ghbagl" "llg" "Abcd"
    "bAgh" "abd" "ab" "difficult" "a" "gh"))

(defun random-hyphenation-items ()
  "Words with exceptions and patterns, explicit hyphens and all kinds of neighbours."
  (loop with style = (make-style :font (between 1 5) :language 1 :left 1 :right 1 :uc-hyph 1
                                 :subtype 1)
        repeat (between 1 5)
        do (when (chance 0.6)
             (setf style (copy-list style)
                   (style-language style) (pick 1 1 2 2 2 3 3 4 0)
                   (style-left style) (pick 1 1 1 2 3)
                   (style-right style) (pick 1 1 1 2 3)
                   (style-uc-hyph style) (pick 1 1 0)
                   (style-attribute style) (random-attribute)
                   (style-font style) (pick 1 1 2 3 *unhyphenated-font*)))
        append (word-items (if (chance 0.8) (pick-from *hyphenation-words*) (random-word t)) style)
        append (case (random 10)
                 ((0 1 2 3) (word-items "-" style))
                 (4 (word-items "--" style))
                 (5 (list (random-other)))
                 (6 (loop repeat (between 1 4) collect (list 'other "math" (random 2) nil)
                          append (word-items (pick "" "ab" "abc") style)))
                 ((7 8) (list (list 'other "glue" 0 nil))))))

(defun random-hyphenation-case (font-count)
  (let ((case (random-case font-count)))
    (setf (case-items case) (readable-neighbours (random-hyphenation-items))
          (case-tail case) nil)
    case))

(defun simpler-items (item)
  (ecase (first item)
    (glyph (remove item (list (glyph-item (code-char (nth 1 item))
                                          (list nil (nth 2 item) 1 1 1 1 1 nil))
                              (glyph-item (code-char (nth 1 item))
                                          (append (subseq item 1 8) (list nil)))
                              (substitute 1 0 item))
                   :test #'equal))
    (other (remove item (list '(other "glue" 0 nil) (append (subseq item 0 3) (list nil)))
                   :test #'equal))
    (disc (destructuring-bind (subtype penalty pre post replace attribute) (rest item)
            (append (when attribute
                      (list (list 'disc subtype penalty pre post replace nil)))
                    (unless (zerop penalty)
                      (list (list 'disc subtype 0 pre post replace attribute)))
                    (loop for part in (list pre post replace)
                          for i from 3
                          append (loop for simpler in (append (shorter-lists part)
                                                              (simpler-elements
                                                               part #'simpler-items))
                                       collect (append (subseq item 0 i) (list simpler)
                                                       (nthcdr (1+ i) item)))))))))

(defun towards-defaults (values table)
  (loop for value in values
        for default in (default-values table)
        for i from 0
        unless (eql value default)
          collect (append (subseq values 0 i) (list default) (nthcdr (1+ i) values))))

(defun simpler-cases (case)
  (flet ((changed (place value)
           (let ((copy (copy-list case)))
             (setf (nth place copy) value)
             copy)))
    (let ((tail (case-tail case)))
      (append
       (when tail (list (changed 5 nil)))
       (unless (case-head-p case) (list (changed 1 t)))
       (when (case-attribute case) (list (changed 4 nil)))
       (when (case-final-only case) (list (changed 6 nil)))
       (loop with items = (case-items case)
             for fewer in (append (shorter-lists items) (simpler-elements items #'simpler-items))
             when (and fewer (or (null tail) (< tail (length fewer))))
               collect (changed 0 fewer))
       (loop for simpler in (towards-defaults (case-parameters case) *parameters*)
             collect (changed 2 simpler))
       (loop for simpler in (simpler-elements
                             (case-languages case)
                             (lambda (values) (towards-defaults values *language-parameters*)))
             collect (changed 3 simpler))))))
