(in-package :lisptex.math.tests)

;;; Formulas as TeX source, typeset by LuaTeX in \hbox{$...$} and shown with \showbox. Beside
;;; the source each generator gives the math list TeX's scanner makes of it, as trees.

(defparameter *class-subtypes* #(0 1 4 5 6 7 8 0))

(defun hex (n) (format nil "\"~x" n))

(defun formula-char ()
  (destructuring-bind (family char) (ordinary-math-char)
    (values family char)))

(defun char-kernel ()
  "A character given by \\Umathchar where a math field is scanned."
  (multiple-value-bind (family char) (formula-char)
    (values (format nil "\\Umathchar~a~a~a " (hex (random 8)) (hex family) (hex char))
            `("math_char" 0 ("fam" . ,family) ("char" . ,char)))))

(defun flattened-nucleus (trees)
  "The nucleus that replaces a braced group of TREES, if \\mathflattenmode=1 flattens it."
  (and (= (length trees) 1)
       (destructuring-bind (type subtype &rest fields) (first trees)
         (and (string= type "noad") (= subtype 0)
              (null (assoc "sub" fields :test #'string=))
              (null (assoc "sup" fields :test #'string=))
              (second (cdr (assoc "nucleus" fields :test #'string=)))))))

(defun group-kernel (depth)
  "A braced group where a math field is scanned. The third value is the accent noad that
replaces an ord noad whose nucleus this is."
  (multiple-value-bind (tex trees) (group-content (1- depth))
    (values (format nil "{~a}" tex)
            (or (flattened-nucleus trees)
                `("sub_mlist" 0 ,@(when trees `(("head" . (:list ,@trees))))))
            (and (= (length trees) 1) (string= (first (first trees)) "accent")
                 (first trees)))))

(defun kernel (depth)
  (if (or (<= depth 0) (chance 0.5)) (char-kernel) (group-kernel depth)))

(defun atom-item ()
  (multiple-value-bind (family char) (formula-char)
    (let ((class (random 8)))
      (values (format nil "\\Umathchar~a~a~a " (hex class) (hex family) (hex char))
              (list `("noad" ,(svref *class-subtypes* class)
                             ("nucleus" . (:list ("math_char" 0 ("fam" . ,family)
                                                                ("char" . ,char))))))))))

(defun group-item (depth)
  (multiple-value-bind (tex kernel accent) (group-kernel depth)
    (values tex (list (or accent `("noad" 0 ("nucleus" . (:list ,kernel))))))))

(defun class-item (depth)
  (destructuring-bind (command subtype)
      (pick '("mathord" 0) '("mathop" 1) '("mathop" 1) '("mathbin" 4) '("mathrel" 5)
            '("mathopen" 6) '("mathclose" 7) '("mathpunct" 8) '("mathinner" 9)
            '("underline" 10) '("overline" 11))
    (multiple-value-bind (tex kernel accent) (kernel depth)
      (let ((limits (and (= subtype 1) (pick nil nil '("limits" 2) '("nolimits" 3)
                                             '("displaylimits" 1)))))
        (values (format nil "\\~a~a~@[\\~a ~]" command tex (first limits))
                (list (if (and accent (= subtype 0))
                          accent
                          `("noad" ,(if limits (second limits) subtype)
                                   ("nucleus" . (:list ,kernel))))))))))

(defun delimiter-code ()
  (destructuring-bind (type subtype &rest fields) (delimiter-tree)
    (declare (ignore type subtype))
    (flet ((field (name) (cdr (assoc name fields :test #'string=))))
      (let ((small-family (field "small_fam")) (small-char (field "small_char"))
            (large-family (field "large_fam")) (large-char (field "large_char")))
        (values (format nil "\\delimiter~a "
                        (hex (+ (ash (random 8) 24) (ash small-family 20) (ash small-char 12)
                                (ash large-family 8) large-char)))
                `("delim" 0 ("small_fam" . ,small-family) ("small_char" . ,small-char)
                          ("large_fam" . ,large-family) ("large_char" . ,large-char)))))))

(defun small-delimiter ()
  "A delimiter as \\Uradical and its relatives scan it."
  (destructuring-bind (family char) (pick '(3 112) '(3 113) '(3 122) '(3 98) '(2 112) '(0 40)
                                          (random-math-char))
    (values (format nil "~a~a " (hex family) (hex char))
            `("delim" 0 ("small_fam" . ,family) ("small_char" . ,char)
                      ("large_fam" . 0) ("large_char" . 0)))))

(defun fence (command side)
  (multiple-value-bind (delimiter-tex delimiter) (delimiter-code)
    (if (chance 0.3)
        (let* ((height (and (chance 0.5) (random-size)))
               (depth (and (chance 0.5) (random-size)))
               (option (pick nil '("axis" #x0a) '("noaxis" #x0c) '("exact" #x18)))
               (class (and (chance 0.3) (random 7))))
          (values (format nil "\\U~a ~@[height ~dsp ~]~@[depth ~dsp ~]~@[~a ~]~@[class ~d ~]~a"
                          command height depth (first option) class delimiter-tex)
                  `("fence" ,side ("delim" . (:list ,delimiter))
                            ("height" . ,(or height 0)) ("depth" . ,(or depth 0))
                            ("options" . ,(if option (second option) 0))
                            ("class" . ,(if class (svref *class-subtypes* class) -1)))))
        (values (format nil "\\~a~a" command delimiter-tex)
                `("fence" ,side ("delim" . (:list ,delimiter)) ("class" . -1))))))

(defun fenced-item (depth)
  (let ((tex (make-string-output-stream)) (trees '()))
    (flet ((add (source new)
             (write-string source tex)
             (setf trees (append trees new))))
      (multiple-value-bind (source tree) (fence "left" 1) (add source (list tree)))
      (loop repeat (random 3)
            do (multiple-value-call #'add (items (1- depth) 2))
               (when (chance 0.3)
                 (multiple-value-bind (source tree) (fence "middle" 2) (add source (list tree)))))
      (multiple-value-bind (source tree) (fence "right" 3) (add source (list tree))))
    (values (get-output-stream-string tex)
            (list `("noad" 9 ("nucleus" . (:list ("sub_mlist" 0 ("head" . (:list ,@trees))))))))))

(defun radical-item (depth)
  (destructuring-bind (command subtype)
      (pick '("Uradical" 1) '("Uradical" 1) '("Uroot" 2) '("Uunderdelimiter" 3)
            '("Uoverdelimiter" 4) '("Udelimiterunder" 5) '("Udelimiterover" 6)
            '("Uhextensible" 7))
    (let ((width (and (chance 0.3) (random-size)))
          (option (pick nil nil '("left" #x19) '("middle" #x1a) '("right" #x1c))))
      (multiple-value-bind (delimiter-tex delimiter) (small-delimiter)
        (let ((prefix (format nil "\\~a ~@[width ~dsp ~]~@[~a ~]~a" command width (first option)
                              delimiter-tex))
              (fields `(("left" . (:list ,delimiter))
                        ,@(when width `(("width" . ,width)))
                        ,@(when option `(("options" . ,(second option)))))))
          (case subtype
            (7 (values prefix (list `("radical" 7 ,@fields ("nucleus" . (:list ("sub_box" 0)))))))
            (2 (multiple-value-bind (degree-tex degree) (kernel (1- depth))
                 (multiple-value-bind (tex nucleus) (kernel depth)
                   (values (format nil "~a~a~a" prefix degree-tex tex)
                           (list `("radical" 2 ,@fields ("degree" . (:list ,degree))
                                               ("nucleus" . (:list ,nucleus))))))))
            (t (multiple-value-bind (tex nucleus) (kernel depth)
                 (values (format nil "~a~a" prefix tex)
                         (list `("radical" ,subtype ,@fields
                                           ("nucleus" . (:list ,nucleus)))))))))))))

(defun accent-char ()
  (destructuring-bind (family char)
      (pick '(0 94) '(0 126) '(0 22) '(1 126) '(3 98) '(3 101) '(3 99) '(0 0) (random-math-char))
    (values (format nil "~a~a~a " (hex (random 8)) (hex family) (hex char))
            (unless (and (zerop family) (zerop char))
              `(:list ("math_char" 0 ("fam" . ,family) ("char" . ,char)))))))

(defun accent-item (depth)
  (let ((source (make-string-output-stream)) (fields '()) (subtype 0))
    (flet ((accent (field)
             (multiple-value-bind (tex char) (accent-char)
               (write-string tex source)
               (when char (push (cons field char) fields))))
           (fixed (bits)
             (when (chance 0.4)
               (write-string "fixed " source)
               (incf subtype bits))))
      (write-string "\\Umathaccent " source)
      (ecase (random 6)
        (0 (write-string "fixed " source) (setf subtype 1) (accent "top_accent"))
        (1 (write-string "both " source)
         (fixed 1) (accent "top_accent") (fixed 2) (accent "bot_accent"))
        (2 (write-string "bottom " source) (fixed 2) (accent "bot_accent"))
        (3 (write-string "top " source) (fixed 1) (accent "top_accent"))
        (4 (write-string "overlay " source) (fixed 1) (accent "overlay_accent"))
        (5 (accent "top_accent")))
      (when (chance 0.3)
        (let ((fraction (pick 0 500 1000 1500 (between 0 3000))))
          (format source "fraction ~d " fraction)
          (push (cons "fraction" fraction) fields)))
      (multiple-value-bind (tex nucleus) (kernel depth)
        (values (format nil "~a~a" (get-output-stream-string source) tex)
                (list `("accent" ,subtype ("nucleus" . (:list ,nucleus)) ,@(reverse fields))))))))

(defun choice-item (depth)
  (let ((sources '()) (fields '()))
    (dolist (field '("display" "text" "script" "scriptscript"))
      (multiple-value-bind (tex trees) (items (1- depth) 2)
        (push tex sources)
        (when trees (push (cons field (cons :list trees)) fields))))
    (values (format nil "\\mathchoice~{{~a}~}" (reverse sources))
            (list `("choice" 0 ,@(reverse fields))))))

(defun plain-item ()
  (case (random 7)
    (0 (let ((style (between 0 7)))
         (values (format nil "\\~a " (svref *style-commands* style)) (list `("style" ,style)))))
    (1 (let ((amount (between -9 18)))
         (values (format nil "\\mkern~dmu " amount) (list `("kern" 99 ("kern" . ,(* amount 65536)))))))
    (2 (let ((amount (random-size)))
         (values (format nil "\\kern~dsp " amount) (list `("kern" 1 ("kern" . ,amount))))))
    (3 (let ((width (between -9 18)) (stretch (between 0 9)) (shrink (between 0 9)))
         (values (format nil "\\mskip~dmu plus ~dmu minus ~dmu " width stretch shrink)
                 (list `("glue" 99 ("width" . ,(* width 65536)) ("stretch" . ,(* stretch 65536))
                                   ("shrink" . ,(* shrink 65536)))))))
    (4 (let ((width (random-size)))
         (values (format nil "\\hskip~dsp " width) (list `("glue" 0 ("width" . ,width))))))
    (5 (let ((penalty (pick 0 100 10000 -10000)))
         (values (format nil "\\penalty~d " penalty) (list `("penalty" 0 ("penalty" . ,penalty))))))
    (t (values "\\nonscript " (list `("glue" 98))))))

(defun scripted (tex trees depth)
  "Add scripts to an item that takes them. A script the item already has, as an accent that
replaced its braces may, goes to a new empty noad after TeX's complaint."
  (if (and (= (length trees) 1)
           (member (first (first trees)) '("noad" "radical" "accent") :test #'string=))
      (let ((source tex) (done '()) (current (first trees)))
        (dolist (script (if (chance 0.5) '(("_" "sub") ("^" "sup")) '(("^" "sup") ("_" "sub"))))
          (when (chance 0.4)
            (multiple-value-bind (script-tex kernel) (kernel (1- depth))
              (setf source (format nil "~a~a~a" source (first script) script-tex))
              (when (assoc (second script) (cddr current) :test #'string=)
                (push current done)
                (setf current `("noad" 0 ("nucleus" . (:list ("sub_mlist" 0))))))
              (setf current (append current (list (cons (second script) `(:list ,kernel))))))))
        (values source (reverse (cons current done))))
      (values tex trees)))

(defun run-item ()
  (let ((trees (hot-run '(0))))
    (values (format nil "~{~a~}"
                    (loop for (nil subtype (nil nil (nil nil (nil . family) (nil . char)))) in trees
                          collect (format nil "\\Umathchar~a~a~a " (hex (if (= subtype 8) 6 0))
                                          (hex family) (hex char))))
            trees)))

(defun item (depth)
  (if (chance 0.06)
      (run-item)
      (plain-or-built-item depth)))

(defun plain-or-built-item (depth)
  (multiple-value-bind (tex trees)
      (if (<= depth 0)
          (if (chance 0.8) (atom-item) (plain-item))
          (case (random 20)
            ((0 1 2) (group-item depth))
            ((3 4 5) (class-item depth))
            ((6 7) (fenced-item depth))
            ((8 9) (radical-item depth))
            ((10 11) (accent-item depth))
            (12 (choice-item depth))
            ((13 14) (plain-item))
            (t (atom-item))))
    (scripted tex trees depth)))

(defun items (depth length)
  (let ((sources '()) (trees '()))
    (loop repeat (random (1+ length))
          do (multiple-value-bind (tex new) (item depth)
               (push tex sources)
               (setf trees (append trees new))))
    (values (format nil "~{~a~}" (reverse sources)) trees)))

(defun fraction-content (depth)
  (multiple-value-bind (numerator-tex numerator) (items depth 2)
    (multiple-value-bind (denominator-tex denominator) (items depth 2)
      (destructuring-bind (command thickness delimited middle)
          (pick '("over" 1073741824 nil nil) '("over" 1073741824 nil nil) '("atop" 0 nil nil)
                '("above" :dimension nil nil) '("overwithdelims" 1073741824 t nil)
                '("atopwithdelims" 0 t nil) '("abovewithdelims" :dimension t nil)
                '("Uskewed" 0 nil t) '("Uskewedwithdelims" 0 t t))
        (let ((source (make-string-output-stream)) (fields '()))
          (format source "~a\\~a " numerator-tex command)
          (flet ((delimiter (field)
                   (multiple-value-bind (tex tree) (delimiter-code)
                     (write-string tex source)
                     (push (cons field `(:list ,tree)) fields))))
            (when middle (delimiter "middle"))
            (when delimited (delimiter "left") (delimiter "right")))
          (let ((option (cond ((eq thickness :dimension)
                               (pick nil nil '("exact" #x18) '("norule" #x2c)))
                              (middle (pick nil nil '("exact" #x18) '("noaxis" #x0c))))))
            (when option
              (format source "~a " (first option))
              (push (cons "options" (second option)) fields)))
          (when (eq thickness :dimension)
            (setf thickness (pick 0 26214 (random-size)))
            (format source "~dsp " thickness))
          (write-string denominator-tex source)
          (values (get-output-stream-string source)
                  (list `("fraction" 0 ("width" . ,thickness)
                                     ("num" . (:list ("sub_mlist" 0 ,@(when numerator
                                                                         `(("head" . (:list ,@numerator)))))))
                                     ("denom" . (:list ("sub_mlist" 0 ,@(when denominator
                                                                           `(("head" . (:list ,@denominator)))))))
                                     ,@(reverse fields)))))))))

(defun group-content (depth)
  (if (and (>= depth 0) (chance 0.2))
      (fraction-content depth)
      (items depth 3)))

(defun random-formula ()
  (loop for formula = (random-formula-1)
        unless (depends-on-freed-memory-p formula) return formula))

(defun random-formula-1 ()
  (multiple-value-bind (tex trees) (loop
                                     (multiple-value-bind (tex trees) (group-content *depth*)
                                       (when trees (return (values tex trees)))))
    (list :tex tex :mlist trees
          :integers (append (remove "noligs" (random-integers) :key #'car :test #'string=)
                            (when (chance 0.3)
                              (list (cons "mathsurround" (random-size))))
                            (when (chance 0.3)
                              (list (cons "mathsurroundmode" (between 0 6)))))
          :surround-skip (and (chance 0.3)
                              (list (pick 0 (random-size)) (pick 0 65536) (pick 0 32768)))
          :parameters (loop repeat (if (chance 0.2) (between 1 3) 0) collect (random-parameter))
          :families (random-families))))

(defun simpler-formulas (formula)
  (remove-if #'depends-on-freed-memory-p (simpler-formulas-1 formula)))

(defun simpler-formulas-1 (formula)
  (flet ((with (key value)
           (let ((copy (copy-list formula)))
             (setf (getf copy key) value)
             copy)))
    (append (loop for key in '(:integers :parameters :families)
                  append (loop for fewer in (shorter-lists (getf formula key))
                               collect (with key fewer)))
            (when (getf formula :surround-skip) (list (with :surround-skip nil))))))

(defun formula-line (formula number)
  (format nil "\\immediate\\write-1{<<CASE ~d>>}\\setbox0\\hbox{~a~@[\\mathsurroundskip=~{~dsp plus ~dsp minus ~dsp~} ~]$~a$}\\showbox0 \\noindent\\par"
          number (case-assignments formula) (getf formula :surround-skip) (getf formula :tex)))

(defun shown-fonts ()
  (cons '(0 "nullfont" "nullfont" 0 0)
        (append (loop for (number name identifier) in *font-files*
                      for size = (font-at-size (find-font (test-fonts) number))
                      collect (list number name identifier size size))
                (loop for (number nil description) in *table-fonts*
                      collect (list number (getf description :name) (getf description :name)
                                    (getf description :size) (getf description :size))))))

(defun luatex-formulas (formulas)
  "The display of each formula. LuaTeX stops at the hundredth error of a paragraph: such a
formula gets :GAVE-UP, and those after it come from a new run."
  (when formulas
    (let* ((log (run-reference
                 (format nil "\\input setup.tex~%\\showboxdepth=100 \\showboxbreadth=10000~%~{~a~%~}"
                         (loop for formula in formulas
                               for i from 1
                               collect (formula-line formula i)))
                 "setup.tex" (plain-setup)
                 "fonts.lua" (table-fonts-lua)))
           (displays (lisptex.nodes.tests::displays-in-log log (length formulas)))
           (missing (position nil displays)))
      (if (and missing (search "100 errors" log))
          (append (subseq displays 0 missing) (list :gave-up)
                  (luatex-formulas (subseq formulas (1+ missing))))
          displays))))

(defun kern-glyphs (state list)
  "LuaTeX's kerning pass over the list of a finished box. It does not go into boxes, and it
takes the glyphs of a formula although mlist.c protects them. So does the ligature pass before
it, which is not done here: the second value says whether it would have found a ligature."
  (let ((left nil) (ligature nil))
    (do-nodes (node list (values list ligature))
      (cond ((= (node-id node) +glyph+)
             (when (and left (= (glyph-font left) (glyph-font node)))
               (let ((font (find-font (math-state-fonts state) (glyph-font left))))
                 (when (and font (char-has-ligatures-p font (glyph-char left))
                            (char-ligature font (glyph-char left) (glyph-char node)))
                   (setf ligature t))
                 (when (and font (char-has-kerns-p font (glyph-char left)))
                   (let ((amount (char-kern font (glyph-char left) (glyph-char node))))
                     (when (/= amount 0)
                       (let ((kern (new-kern amount)))
                         (couple-nodes left kern)
                         (couple-nodes kern node)))))))
             (setf left node))
            (t (setf left nil))))))

(defun our-formula (formula)
  (let ((state (plain-state)))
    (apply-settings state formula)
    (let ((skip (getf formula :surround-skip)))
      (when skip
        (setf (math-state-surround-skip state) (apply #'mu-spec skip))))
    (recall-last-character state)
    (with-collected-errors (state errors)
      (let* ((list (unwind-protect
                        (inline-math state (build-value (cons :list (getf formula :mlist))))
                     (note-last-character state)))
             (ligature (nth-value 1 (kern-glyphs state list)))
             (box (pack:hpack (math-state-packer state) list))
             (*fonts* (shown-fonts)))
        (multiple-value-prog1
            (values (if ligature
                        :ligature
                        (lisptex.nodes.tests::logged-box box :depth 100 :breadth 10000))
                    (length errors))
          (flush-node-list box))))))

(defvar *ligatured* 0
  "How many formulas were not compared because the engine's ligature pass would change them.")

(defun formulas-agree-p (formulas)
  (with-fresh-fonts
    (all-formulas-agree-p formulas)))

(defun all-formulas-agree-p (formulas)
  (loop for formula in formulas
        for theirs in (luatex-formulas formulas)
        always (multiple-value-bind (ours errors)
                   (handler-case (our-formula formula)
                     (error (e) (values (format nil "~a" e) 0)))
                 (or (cond ((eq theirs :gave-up)
                            (when (>= errors 90)
                              (start-new-run)
                              t))
                           ((eq ours :ligature) (incf *ligatured*))
                           (t (equal ours theirs)))
                     (progn (setf *difference* (list :formula formula :luatex theirs
                                                     :lisptex ours :errors errors))
                            nil)))))

(p:define-test formulas-typeset-as-in-luatex
  (let ((*ligatured* 0))
    (agrees #'formulas-agree-p
            (make-instance 'batch-generator :make #'random-formula :simplify #'simpler-formulas
                                            :size *batch-size*)
            :trials (trials))
    (p:true (< *ligatured* (* 0.02 (trials) *batch-size*))
            "too many formulas were left out for their ligatures")))
