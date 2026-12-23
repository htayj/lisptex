(in-package :lisptex.pack.tests)

;;; Lists are lists of trees as in the tests of the nodes module, and a case is a property list
;;; of an operation, its arguments and the parameters that differ from their defaults.

(defun points (n) (* 65536 n))

(defun random-size ()
  (case (random 12)
    ((0 1) 0)
    (2 (between -3 3))
    (3 (if (chance 0.2) (pick arith:+max-dimen+ (- arith:+max-dimen+)) (points 100)))
    (t (between (points -3) (points 12)))))

(defun random-stretch ()
  (case (random 8) ((0 1 2) 0) (3 (between -300000 300000)) (4 (between 0 100))
    (t (between 0 400000))))

(defvar *disc-subtypes* 6 "How many of the subtypes of discretionaries to generate.")

(defparameter *finite* nil "Whether glue is mostly finite, so that boxes are bad.")

(defun random-order ()
  (if (chance (if *finite* 0.99 0.7)) 0 (between 1 4)))

(defun random-spacing ()
  `(("width" . ,(random-size)) ("stretch" . ,(random-stretch)) ("shrink" . ,(random-stretch))
    ("stretch_order" . ,(random-order)) ("shrink_order" . ,(random-order))))

(defun random-running ()
  (if (chance 0.3) +null-flag+ (random-size)))

(defun random-glyph ()
  `("glyph" 256 ("font" . ,(between 1 4))
            ("char" . ,(if (chance 0.05) (between 128 300) (between 0 127)))
            ,@(when (chance 0.15) `(("yoffset" . ,(between (points -9) (points 9)))))
            ,@(when (chance 0.1) `(("expansion_factor" . ,(between -50000 50000))))))

(defparameter *horizontal*
  '("glyph" "glyph" "glyph" "glyph" "glyph" "glue" "glue" "glue" "glue" "space" "leaders" "kern"
    "font_kern" "font_kern" "hlist" "vlist" "rule" "disc" "math" "math" "dir" "penalty" "ins"
    "mark" "adjust" "adjust" "margin_kern" "unset" "boundary"))
(defparameter *text* '("glyph" "glyph" "glyph" "font_kern" "font_kern" "space" "margin_kern" "disc"))
(defparameter *replacement* '("glyph" "glyph" "font_kern" "kern" "glue" "rule" "hlist" "disc"))
(defparameter *vertical*
  '("hlist" "hlist" "vlist" "rule" "glue" "glue" "glue" "leaders" "kern" "penalty" "mark" "ins"
    "unset"))

(defun random-box (type depth)
  `(,type ,(between 0 5) ("direction" . ,(random 4)) ("width" . ,(random-size))
          ("height" . ,(random-size)) ("depth" . ,(random-size)) ("shift" . ,(random-size))
          ,@(when (plusp depth)
              (let ((trees (random-items *horizontal* (random 3) (1- depth))))
                (and trees `(("head" . (:list ,@trees))))))))

(defun random-rule ()
  `("rule" 0 ("direction" . ,(random 4)) ("width" . ,(random-running))
           ("height" . ,(random-running)) ("depth" . ,(random-running))))

(defun random-items (types length depth)
  (loop repeat length collect (random-item (nth (random (length types)) types) depth)))

(defun random-item (type depth)
  (flet ((sublist (field types length)
           (when (plusp depth)
             (let ((trees (random-items types (random (1+ length)) (1- depth))))
               (and trees `((,field . (:list ,@trees))))))))
    (cond
      ((string= type "glyph") (random-glyph))
      ((string= type "glue") `("glue" ,(pick 0 0 (between 0 20)) ,@(random-spacing)))
      ((string= type "space") `("glue" ,(pick 13 14) ,@(random-spacing)))
      ((string= type "leaders")
       `("glue" ,(between 100 103) ,@(random-spacing)
                ("leader" . (:list ,(if (chance 0.5) (random-rule) (random-box "hlist" 0))))))
      ((string= type "kern") `("kern" ,(between 1 3) ("kern" . ,(random-size))))
      ((string= type "font_kern")
       `("kern" 0 ("kern" . ,(between (points -2) (points 2)))
                ,@(when (chance 0.1) `(("expansion_factor" . ,(between -3000 3000))))))
      ((member type '("hlist" "vlist") :test #'string=) (random-box type depth))
      ((string= type "rule") (random-rule))
      ((string= type "disc")
       `("disc" ,(random *disc-subtypes*) ,@(sublist "pre" *replacement* 2) ,@(sublist "post" *replacement* 2)
                ,@(sublist "replace" *replacement* 3)))
      ((string= type "math")
       `("math" ,(random 2) ("surround" . ,(random-size)) ,@(when (chance 0.6) (random-spacing))))
      ((string= type "dir") `("dir" ,(random 2) ("direction" . ,(random 4))))
      ((string= type "penalty") `("penalty" 0 ("penalty" . ,(between -100 100))))
      ((string= type "ins")
       `("ins" ,(random 200) ("height" . ,(random-size)) ("depth" . ,(random-size))
               ,@(sublist "head" *vertical* 2)))
      ((string= type "mark") `("mark" 0 ("class" . ,(random 5))))
      ((string= type "adjust") `("adjust" ,(random 2) ,@(sublist "head" *vertical* 3)))
      ((string= type "margin_kern")
       `("margin_kern" ,(random 2) ("width" . ,(between (points -2) (points 2)))
                       ("glyph" . (:list ,(random-glyph)))))
      ((string= type "unset")
       `("unset" 0 ("width" . ,(random-size)) ("height" . ,(random-size))
                 ("depth" . ,(random-size))))
      ((string= type "boundary") `("boundary" 1 ("value" . 3))))))

(defparameter *defaults*
  `(:hbadness 0 :hfuzz 0 :vbadness 0 :vfuzz 0 :overfullrule 0 :boxmaxdepth ,arith:+max-dimen+
    :adjustspacing 0 :mathsurroundmode 0 :glyphdimensionsmode 0 :textdirection 0 :bodydirection 0
    :showboxdepth 100 :showboxbreadth 1000 :hook 0 :direction -1 :size 0 :mode :additional
    :ratio 0 :sign 0 :order 0 :first 0 :end 100))

(defun setting (case key)
  (getf case key (getf *defaults* key)))

(defun random-parameters ()
  (list :hbadness (pick 0 0 99 100 1000 10000 (random 200) -1)
        :vbadness (pick 0 0 99 100 1000 10000 (random 200) -1)
        :hfuzz (pick 0 0 (random 65536) (points 5) -1)
        :vfuzz (pick 0 0 (random 65536) (points 5) -1)
        :overfullrule (pick 0 0 (points 5) (random 100000) -1)
        :boxmaxdepth (pick arith:+max-dimen+ 0 (random (points 3)) -5000)
        :adjustspacing (pick 0 1 2 2 2 3 -1)
        :mathsurroundmode (pick 0 0 1 6 7)
        :glyphdimensionsmode (pick 0 0 1 2 3)
        :textdirection (random 4) :bodydirection (random 4)
        :showboxdepth (pick 100 100 1 0) :showboxbreadth (pick 1000 1000 2 0)
        :hook (pick 0 0 0 0 1 2 3)))

(defun random-excess ()
  (pick 0 (between -100 100) (between (points -1) (points 1)) (between (points -8) (points 8))
        (between (points -50) (points 50))))

(defun within-dimensions (n)
  (max (- arith:+max-dimen+) (min arith:+max-dimen+ n)))

(defun random-case (operation)
  "SIZE is close to the natural size, as this module sees it, for the packing to be interesting."
  (let* ((*finite* (chance 0.6))
         ;; LuaTeX's ligature building crashes on half a pair of discretionaries.
         (*disc-subtypes* (if (eq operation :hbox) 4 6))
         (vertical (member operation '(:vpack :vbox :vtop)))
         (expanding (and (member operation '(:hpack :range)) (chance 0.4)))
         (list (random-items (cond (vertical *vertical*) (expanding *text*)
                                   ;; LuaTeX's hyphenation crashes on a list with only a boundary.
                                   ((eq operation :hbox)
                                    (remove "boundary" *horizontal* :test #'string=))
                                   (t *horizontal*))
                             (between 1 (if (chance 0.2) 12 6)) 3))
         (case (list* :operation operation :list list :direction (between -1 3)
                      :ratio (pick 1 2 (random 3000) (- (random 3000)))
                      :sign (random 3) :order (pick 0 0 (random 5))
                      :first (random 4) :end (random 9)
                      (random-parameters)))
         (excess (random-excess))
         (mode (cond (expanding (pick :cal-expand-ratio :cal-expand-ratio :subst-ex-font))
                     (t (pick :exactly :additional)))))
    (when (and (member operation '(:hbox :vbox :vtop)) (= (setting case :direction) -1))
      (setf case (list* :direction 0 case)))
    (list* :mode mode
           :size (within-dimensions
                  (if (eq mode :additional) excess (+ excess (natural-size case vertical))))
           case)))

(defun natural-size (case vertical)
  (let* ((case (list* :mode :additional :size 0 :hook 3 :hbadness 10000 :vbadness 10000 case))
         (box (pack-case (case-packer case) case vertical)))
    (if vertical (box-height box) (box-width box))))

(defun valid-tree-p (tree)
  (destructuring-bind (type subtype &rest fields) tree
    (and (every (lambda (field)
                  (or (not (consp (cdr field))) (every #'valid-tree-p (cddr field))))
                fields)
         (flet ((has (field) (assoc field fields :test #'string=)))
           (cond ((string= type "margin_kern") (has "glyph"))
                 ((string= type "glue") (or (< subtype 100) (has "leader")))
                 ((string= type "glyph") (and (= subtype 256) (has "font")))
                 (t t))))))

(defun with-setting (case key value)
  (let ((case (copy-list case)))
    (setf (getf case key) value)
    case))

(defun simpler-cases (case)
  (append
   (loop for list in (append (shorter-lists (getf case :list))
                             (simpler-elements (getf case :list) #'simpler-trees))
         when (and list (every #'valid-tree-p list)
                   (or (not (member (getf case :operation) '(:vpack :vbox :vtop)))
                       (notany (lambda (tree) (string= (first tree) "glyph")) list)))
           collect (with-setting case :list list))
   (loop for (key default) on *defaults* by #'cddr
         unless (eql (setting case key) default)
           unless (and (eq key :direction) (member (getf case :operation) '(:hbox :vbox :vtop)))
             collect (with-setting case key default))
   (loop for size in (simpler-integers (setting case :size))
         collect (with-setting case :size size))))
