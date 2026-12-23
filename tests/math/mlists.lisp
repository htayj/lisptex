(in-package :lisptex.math.tests)

;;; Generated math lists, as the trees of the nodes tests: (type subtype (field . value)...).
;;; A case is a property list: :MLIST (trees), :STYLE, :PENALTIES, and the settings that differ
;;; from plain TeX, :INTEGERS ((name . value)...), :PARAMETERS ((key style value)...) and
;;; :FAMILIES ((family size font)...).

(defparameter *depth* 3)
(defparameter *table-font-rate* 0.4)

(defun random-size ()
  (case (random 8)
    (0 0)
    (1 (between -5 5))
    (2 (* 65536 (between -12 30)))
    (t (between 0 2500000))))

(defun random-math-char ()
  (if (chance 0.15)
      (list (random 4) (between 65 68))
      (ordinary-math-char)))

(defun ordinary-math-char ()
  (let ((family (pick 0 0 1 1 1 2 2 3 3 (random 4))))
    (list family
          (case family
            (0 (pick 102 105 108 45 65 86 49 (between 0 127) (between 0 127)))
            (1 (pick 97 102 106 120 86 11 22 127 (between 0 127) (between 0 127)))
            (2 (pick 0 3 20 33 50 102 106 112 48 (between 0 127)))
            (t (pick 80 82 88 90 98 99 100 101 0 16 56 112 (between 0 127)))))))

(defun math-char-tree (&optional (type "math_char"))
  (destructuring-bind (family char) (random-math-char)
    (when (chance 0.02) (setf char (between 128 255)))
    (when (chance 0.01) (setf family (pick 4 7)))
    `(,type 0 ("fam" . ,family) ("char" . ,char))))

(defun glyph-tree ()
  `("glyph" 256 ("font" . ,(between 1 10)) ("char" . ,(between 0 127))))

(defun hlist-content ()
  (let ((nodes (loop repeat (random 4)
                     collect (case (random 6)
                               (0 `("kern" ,(pick 0 1) ("kern" . ,(random-size))))
                               (1 `("glue" 0 ("width" . ,(random-size))
                                             ("stretch" . ,(pick 0 65536))
                                             ("stretch_order" . ,(pick 0 2))))
                               (2 `("rule" 0 ("width" . ,(abs (random-size)))
                                             ("height" . ,(random-size))
                                             ("depth" . ,(random-size))))
                               (t (glyph-tree))))))
    (and nodes (cons :list nodes))))

(defun box-tree (&optional (type (pick "hlist" "hlist" "vlist")))
  (let ((content (if (string= type "hlist")
                     (hlist-content)
                     (and (chance 0.6) `(:list ,(box-tree "hlist"))))))
    `(,type ,(pick 0 2) ("direction" . 0)
            ("width" . ,(random-size)) ("height" . ,(random-size)) ("depth" . ,(random-size))
            ,@(when (chance 0.3) `(("shift" . ,(random-size))))
            ,@(when content `(("head" . ,content))))))

(defun sub-box-tree ()
  `("sub_box" 0
              ,@(case (random 12)
                  (0 '())
                  (1 `(("head" . (:list ,(glyph-tree)))))
                  (2 `(("head" . (:list ,(glyph-tree) ("kern" 0 ("kern" . ,(random-size)))))))
                  (t `(("head" . (:list ,(box-tree))))))))

(defun kernel-tree (depth)
  (cond ((or (<= depth 0) (chance 0.55)) (math-char-tree))
        ((chance 0.25) (sub-box-tree))
        ((chance 0.03) (math-char-tree "math_text_char"))
        (t `("sub_mlist" 0 ,@(let ((list (mlist-value (1- depth) 3)))
                               (and list `(("head" . ,list))))))))

(defun kernel-value (depth)
  `(:list ,(kernel-tree depth)))

(defun delimiter-tree ()
  (destructuring-bind (small-family small-char large-family large-char)
      (case (random 14)
        (0 '(0 0 0 0))
        (1 '(0 40 3 0))
        (2 '(0 91 3 2))
        (3 '(2 106 3 12))
        (4 '(2 102 3 8))
        (5 '(0 47 3 14))
        (6 '(2 112 3 112))
        (7 '(3 58 3 58))
        (8 '(0 0 3 62))
        (9 '(3 122 0 0))
        (10 '(3 98 3 98))
        (11 (list (random 4) (between 0 127) 0 0))
        (t (list (random 4) (between 0 127) (random 4) (between 0 127))))
    `("delim" 0 ("small_fam" . ,small-family) ("small_char" . ,small-char)
              ("large_fam" . ,large-family) ("large_char" . ,large-char))))

(defun delimiter-value ()
  `(:list ,(delimiter-tree)))

(defun scripts (depth)
  (append (when (chance 0.3) `(("sub" . ,(kernel-value (1- depth)))))
          (when (chance 0.3) `(("sup" . ,(kernel-value (1- depth)))))))

(defun random-options ()
  (pick 0 0 0 #x0a #x0c #x18 #x19 #x1a #x1c #x29 #x2a #x2b #x2c (random 64)))

(defun noad-tree (depth)
  (let ((subtype (pick 0 0 0 1 1 2 3 4 4 5 5 6 7 8 9 10 11 12)))
    `("noad" ,subtype
             ("nucleus" . ,(if (= subtype 12)
                               `(:list ("sub_box" 0 ("head" . (:list ,(box-tree "vlist")))))
                               (kernel-value depth)))
             ,@(scripts depth)
             ,@(when (chance 0.1) `(("options" . ,(random-options)))))))

(defun radical-tree (depth)
  (let ((subtype (between 0 7)))
    `("radical" ,subtype
                ("left" . ,(delimiter-value))
                ("nucleus" . ,(if (= subtype 7) '(:list ("sub_box" 0)) (kernel-value depth)))
                ,@(when (and (< subtype 3) (chance 0.4))
                    `(("degree" . ,(kernel-value (1- depth)))))
                ,@(when (chance 0.4) `(("width" . ,(random-size))))
                ,@(when (chance 0.4) `(("options" . ,(random-options))))
                ,@(scripts depth))))

(defun fraction-tree (depth)
  `("fraction" 0
               ("width" . ,(pick 1073741824 1073741824 0 26214 (random-size)))
               ("num" . ,(kernel-value depth))
               ("denom" . ,(kernel-value depth))
               ,@(when (chance 0.4) `(("left" . ,(delimiter-value))))
               ,@(when (chance 0.4) `(("right" . ,(delimiter-value))))
               ,@(when (chance 0.2) `(("middle" . ,(delimiter-value))))
               ,@(when (chance 0.2) `(("fam" . ,(random 4))))
               ,@(when (chance 0.3) `(("options" . ,(random-options))))))

(defun accent-tree (depth)
  (flet ((accent-char ()
           `(:list ,(if (chance 0.7)
                        (destructuring-bind (family char)
                            (pick '(0 94) '(0 126) '(0 22) '(1 126) '(3 98) '(3 101) '(3 99)
                                  '(2 0))
                          `("math_char" 0 ("fam" . ,family) ("char" . ,char)))
                        (math-char-tree)))))
    `("accent" ,(between 0 3)
               ("nucleus" . ,(kernel-value depth))
               ,@(when (chance 0.75) `(("top_accent" . ,(accent-char))))
               ,@(when (chance 0.25) `(("bot_accent" . ,(accent-char))))
               ,@(when (chance 0.15) `(("overlay_accent" . ,(accent-char))))
               ,@(when (chance 0.3) `(("fraction" . ,(pick 0 500 1000 1500 -5 (between 0 3000)))))
               ,@(scripts depth))))

(defun fence-tree (side)
  `("fence" ,side
            ,@(when (chance 0.9) `(("delim" . ,(delimiter-value))))
            ,@(when (chance 0.25) `(("height" . ,(random-size)) ("depth" . ,(random-size))))
            ,@(when (chance 0.3) `(("options" . ,(random-options))))
            ("class" . ,(pick -1 -1 -1 0 4 9 (between -1 12)))))

(defun fenced-trees (depth)
  "A left fence, a list and a right fence, with middle fences among them."
  (append (list (fence-tree 1))
          (loop repeat (random 4)
                append (if (chance 0.2)
                           (list (fence-tree 2))
                           (list (mlist-item (1- depth)))))
          (list (fence-tree 3))))

(defun glue-tree ()
  (let ((subtype (pick 0 98 99 99)))
    `("glue" ,subtype
             ("width" . ,(if (= subtype 98) 0 (random-size)))
             ,@(when (chance 0.5) `(("stretch" . ,(abs (random-size)))))
             ,@(when (chance 0.3) `(("stretch_order" . ,(between 0 4))))
             ,@(when (chance 0.5) `(("shrink" . ,(abs (random-size)))))
             ,@(when (chance 0.3) `(("shrink_order" . ,(between 0 4)))))))

(defun hot-run (&optional (subtypes '(0 0 0 8)))
  "Neighbouring ords of one family with the characters that kern and ligature in the table
fonts, or with letters of the Computer Modern fonts."
  (let ((family (random 4))
        (chars (pick '(65 66 67 68) '(65 66 67 68) '(102 105 108 102) '(65 86 87 84))))
    (loop repeat (between 2 4)
          collect `("noad" ,(apply #'pick subtypes)
                           ("nucleus" . (:list ("math_char" 0 ("fam" . ,family)
                                                              ("char" . ,(apply #'pick chars)))))))))

(defun mlist-item (depth)
  (if (chance 0.06)
      `("noad" 0 ("nucleus" . (:list ("sub_mlist" 0 ("head" . (:list ,@(hot-run)))))))
      (ordinary-item depth)))

(defun ordinary-item (depth)
  (case (random 30)
    ((0 1) (radical-tree depth))
    ((2 3) (fraction-tree depth))
    ((4 5) (accent-tree depth))
    (6 `("style" ,(between 0 7)))
    (7 `("choice" 0
                  ,@(loop for field in '("display" "text" "script" "scriptscript")
                          for list = (and (chance 0.8) (mlist-value (1- depth) 2))
                          when list collect (cons field list))))
    (8 (glue-tree))
    (9 `("kern" ,(pick 0 1 3 99) ("kern" . ,(random-size))))
    (10 `("penalty" ,(pick 0 5) ("penalty" . ,(pick 0 100 10000 -10000))))
    (11 `("rule" 0 ("width" . ,(abs (random-size))) ("height" . ,(random-size))
                   ("depth" . ,(random-size))))
    (12 (pick `("disc" 0) `("whatsit" ,(lisptex.nodes:whatsit-code "save_pos"))
              `("mark" 0) `("adjust" 0) `("ins" 0)))
    (13 `("noad" 9 ("nucleus" . (:list ("sub_mlist" 0 ("head" . (:list ,@(fenced-trees depth))))))
                 ,@(scripts depth)))
    (14 (fence-tree (pick 1 2 3 3)))
    (t (noad-tree depth))))

(defun mlist-value (depth length)
  (when (>= depth 0)
    (let ((items (loop repeat (random (1+ length)) collect (mlist-item depth))))
      (and items (cons :list items)))))

(defun random-integers ()
  (loop for (name . choices)
          in '(("mathitalicsmode" 1 2) ("mathscriptsmode" 1 2 3 4 5 6)
               ("mathnolimitsmode" 1 2 3 4 5 500) ("mathdelimitersmode" 1 2 4 8 16 31 7)
               ("mathrulesmode" 1) ("mathrulesfam" 1 2 3) ("mathrulethicknessmode" 1)
               ("mathscriptboxmode" 0 2 3) ("mathscriptcharmode" 0) ("mathpenaltiesmode" 1)
               ("mathdefaultsmode" 1) ("noligs" 1) ("nokerns" 1) ("mathdirection" 1)
               ("delimiterfactor" 0 500 1000 1200) ("delimitershortfall" 0 65536 -65536 655360)
               ("nulldelimiterspace" 0 655360 -3000) ("binoppenalty" 0 10000 -50)
               ("relpenalty" 0 10000 9999) ("prebinoppenalty" 0 150) ("prerelpenalty" 0 250))
        when (chance 0.08)
          collect (cons name (nth (random (length choices)) choices))))

(defparameter *dimension-names*
  '("delimitershortfall" "nulldelimiterspace" "scriptspace" "mathsurround"))

(defun random-parameter ()
  (let* ((keys (math-parameter-keys))
         (key (nth (random (length keys)) keys))
         (style (between 0 7)))
    (list key style
          (cond ((>= (math-parameter-code key) (math-parameter-code :ord-ord-spacing))
                 (pick :thin :med :thick
                       (list (between -9 18) (between 0 9) (between 0 9)
                             (pick 0 0 2) (pick 0 0 3))))
                ((eq key :radical-degree-raise) (between -50 150))
                ((member key '(:nolimit-sub-factor :nolimit-sup-factor)) (between 0 1500))
                (t (random-size))))))

(defun some-tree-p (predicate trees)
  "Whether PREDICATE holds of one of TREES or of a tree inside them."
  (some (lambda (tree)
          (or (funcall predicate tree)
              (loop for (nil . value) in (cddr tree)
                    thereis (and (consp value) (eq (first value) :list)
                                 (some-tree-p predicate (rest value))))))
        trees))

(defun limits-on-a-list-p (tree)
  (destructuring-bind (type subtype &rest fields) tree
    (and (string= type "noad") (member subtype '(1 2))
         (or (assoc "sub" fields :test #'string=) (assoc "sup" fields :test #'string=))
         (let ((nucleus (second (cdr (assoc "nucleus" fields :test #'string=)))))
           (and nucleus (string= (first nucleus) "sub_mlist") (cddr nucleus) t)))))

(defun widened-null-delimiter-p (tree)
  (destructuring-bind (type subtype &rest fields) tree
    (flet ((field (name) (cdr (assoc name fields :test #'string=))))
      (and (string= type "radical") (>= subtype 3)
           (/= 0 (or (field "width") 0))
           (every (lambda (entry) (eql 0 (cdr entry))) (cddr (second (field "left"))))))))

(defun depends-on-freed-memory-p (case)
  "Whether LuaTeX's result for CASE is not determined by CASE. Placing limits with an OpenType
font, make_op looks for fences in the list of the nucleus after freeing that list, and follows
the links of whatever nodes were freed before. And do_delimiter does not say whether it stacked
a delimiter that is all zeros, which the delimiters over and under a nucleus go on to ask when
they are given a width."
  (or (and (some (lambda (assignment) (>= (third assignment) 11)) (getf case :families))
           (some-tree-p #'limits-on-a-list-p (getf case :mlist)))
      (some-tree-p #'widened-null-delimiter-p (getf case :mlist))))

(defun random-case ()
  (loop for case = (random-case-1)
        unless (depends-on-freed-memory-p case) return case))

(defun random-case-1 ()
  (list :mlist (loop for list = (mlist-value *depth* 4)
                     when list return (rest list))
        :style (pick 0 0 1 2 2 3 4 5 6 7)
        :penalties (chance 0.5)
        :integers (random-integers)
        :parameters (loop repeat (if (chance 0.25) (between 1 4) 0)
                          collect (random-parameter))
        :families (random-families)))

(defun random-families ()
  (cond ((chance 0.05) (list (list (pick 0 1 2 3 4) (random 3) (between 0 17))))
        ((chance (- 1 *table-font-rate*)) '())
        (t
         (loop for family in '(0 1 2 3)
               when (chance 0.6)
                 append (if (chance 0.7)
                            (pick '(11 12 13) '(14 12 13) '(15 15 13) '(16 16 16) '(11 11 11))
                            (list (between 11 17) (between 11 17) (between 11 17)))
                   into fonts
                 and collect family into families
               finally (return (loop for family in families
                                     append (loop for size from 0 below 3
                                                  collect (list family size (pop fonts)))))))))

;;; Simplification

(defun box-tree-p (tree) (member (first tree) '("hlist" "vlist") :test #'string=))

(defun valid-kernel-p (value)
  (and (consp value) (= (length value) 2)
       (let ((tree (second value)))
         (and (member (first tree) '("math_char" "math_text_char" "sub_box" "sub_mlist")
                      :test #'string=)
              (valid-tree-p tree)))))

(defun valid-tree-p (tree)
  "Whether LuaTeX converts TREE without a fatal error or a read of unset memory."
  (destructuring-bind (type subtype &rest fields) tree
    (flet ((field (name) (cdr (assoc name fields :test #'string=)))
           (kernels (&rest names)
             (every (lambda (name)
                      (let ((value (cdr (assoc name fields :test #'string=))))
                        (or (null value) (valid-kernel-p value))))
                    names)))
      (cond ((string= type "noad")
             (and (<= 0 subtype 12) (field "nucleus") (kernels "nucleus" "sub" "sup")
                  (or (/= subtype 12)
                      (let ((nucleus (second (field "nucleus"))))
                        (and (string= (first nucleus) "sub_box")
                             (let ((head (tree-field nucleus "head")))
                               (and head (string= (first (second head)) "vlist"))))))))
            ((string= type "radical")
             (and (field "left") (field "nucleus") (kernels "nucleus" "sub" "sup" "degree")
                  (or (< subtype 3) (null (field "degree")))
                  (or (/= subtype 7)
                      (equal (field "nucleus") '(:list ("sub_box" 0))))))
            ((string= type "fraction") (and (field "num") (field "denom") (kernels "num" "denom")))
            ((string= type "accent") (and (field "nucleus") (kernels "nucleus" "sub" "sup")))
            ((string= type "sub_mlist") (valid-mlist-p (rest (field "head"))))
            ((string= type "choice")
             (every (lambda (name) (valid-mlist-p (rest (field name))))
                    '("display" "text" "script" "scriptscript")))
            ((string= type "style") (<= 0 subtype 7))
            ((member type '("glue" "kern" "penalty" "rule" "disc" "whatsit" "mark" "adjust" "ins"
                            "fence" "math_char" "math_text_char" "sub_box" "delim" "glyph"
                            "hlist" "vlist")
                     :test #'string=)
             t)))))

(defun mlist-node-p (tree)
  (member (first tree) '("noad" "radical" "fraction" "accent" "fence" "style" "choice" "glue"
                         "kern" "penalty" "rule" "disc" "whatsit" "mark" "adjust" "ins")
          :test #'string=))

(defun valid-mlist-p (trees)
  (every (lambda (tree) (and (mlist-node-p tree) (valid-tree-p tree))) trees))

(defun simpler-mlists (trees)
  (remove-if-not (lambda (candidate) (and candidate (valid-mlist-p candidate)))
                 (append (shorter-lists trees)
                         (loop for tree in trees
                               for (nil nil . fields) = tree
                               append (loop for (nil . value) in fields
                                            when (and (consp value) (consp (second value))
                                                      (string= (first (second value))
                                                               "sub_mlist"))
                                              collect (rest (tree-field (second value) "head"))))
                         (simpler-elements trees #'simpler-trees))))

(defun simpler-cases (case)
  (remove-if #'depends-on-freed-memory-p (simpler-cases-1 case)))

(defun simpler-cases-1 (case)
  (flet ((with (key value)
           (let ((copy (copy-list case)))
             (setf (getf copy key) value)
             copy)))
    (append (loop for key in '(:integers :parameters :families)
                  append (loop for fewer in (shorter-lists (getf case key))
                               collect (with key fewer)))
            (loop for simpler in (simpler-mlists (getf case :mlist))
                  collect (with :mlist simpler))
            (when (getf case :penalties) (list (with :penalties nil)))
            (unless (= (getf case :style) 2) (list (with :style 2))))))
