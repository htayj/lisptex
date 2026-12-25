(in-package :lisptex.pack)

(defun char-expansion-room (packer glyph limit sign)
  (let ((fonts (packer-fonts packer)) (font (glyph-font glyph)) (char (glyph-char glyph)))
    (if (plusp limit)
        (let ((factor (char-expansion fonts font char)))
          (if (plusp factor)
              (let* ((width (char-dimensions fonts font char))
                     (expanded (arith:round-xn-over-d width (+ 1000 (* sign limit)) 1000))
                     (room (* sign (- expanded width))))
                (if (plusp room) (arith:round-xn-over-d room factor 1000) 0))
              0))
        0)))

(defun stretch-limit (packer glyph)
  (nth-value 0 (font-expansion (packer-fonts packer) (glyph-font glyph))))

(defun shrink-limit (packer glyph)
  (nth-value 1 (font-expansion (packer-fonts packer) (glyph-font glyph))))

(defun char-stretch (packer glyph)
  (char-expansion-room packer glyph (stretch-limit packer glyph) 1))

(defun char-shrink (packer glyph)
  (char-expansion-room packer glyph (shrink-limit packer glyph) -1))

(defun kern-expansion-room (packer kern limit sign)
  "Only a kern between two glyphs, the first being the one packed last, can change."
  (let ((width (kern-width kern)) (left (packer-previous-char packer)) (right (node-next kern)))
    (if (and (/= width 0) (glyph-p left) (eq (node-next left) kern) (glyph-p right))
        (flet ((average (a b) (values (truncate (+ a b) 2)))
               (factor (glyph)
                 (char-expansion (packer-fonts packer) (glyph-font glyph) (glyph-char glyph))))
          (let ((limit (average (funcall limit packer left) (funcall limit packer right))))
            (if (zerop limit)
                0
                (let ((room (* sign (- (arith:round-xn-over-d width (+ 1000 (* sign limit)) 1000)
                                       width)))
                      (factor (average (factor left) (factor right))))
                  (if (= factor 1000) room (arith:round-xn-over-d room factor 1000))))))
        0)))

(defun kern-stretch (packer kern)
  (kern-expansion-room packer kern #'stretch-limit 1))

(defun kern-shrink (packer kern)
  (kern-expansion-room packer kern #'shrink-limit -1))

(defun nearest-step (amount limit step)
  "fix_expand_value: the multiple of STEP nearest to AMOUNT within LIMIT."
  (let* ((magnitude (abs amount))
         (nearest (cond ((> magnitude limit) limit)
                        ((zerop magnitude) 0)
                        ((plusp (rem magnitude step))
                         (* step (arith:round-xn-over-d magnitude 1 step)))
                        (t magnitude))))
    (if (minusp amount) (- nearest) nearest)))

(defun expand-glyph (packer glyph ratio)
  (let* ((fonts (packer-fonts packer))
         (factor (char-expansion fonts (glyph-font glyph) (glyph-char glyph))))
    (multiple-value-bind (stretch shrink step) (font-expansion fonts (glyph-font glyph))
      (flet ((expand (limit)
               (setf (glyph-expansion glyph)
                     (* 1000 (nearest-step
                              (arith:ext-xn-over-d (int32 (* ratio factor)) limit 1000000)
                              limit step)))))
        (cond ((zerop factor))
              ((and (plusp stretch) (plusp ratio)) (expand stretch))
              ((and (plusp shrink) (minusp ratio)) (expand shrink)))))))

(defun expand-glyphs (packer node ratio)
  "do_subst_font: expand the glyph NODE, or the glyphs in the lists of a discretionary, by RATIO
thousandths of what their fonts allow."
  (typecase node
    (glyph (expand-glyph packer node ratio))
    (disc
     (flet ((expand-list (head)
              (do-nodes (item head)
                (when (glyph-p item)
                  (check-char packer item)
                  (expand-glyph packer item ratio)))))
       (expand-list (disc-pre node))
       (expand-list (disc-post node))
       (expand-list (disc-replace node))))
    (t (pack-error "font expansion: invalid node type"))))

(defun margin-width (packer node side)
  "char_pw: how far NODE sticks out at SIDE, :LEFT or :RIGHT. Records it as the outermost
character of that side."
  (let ((glyph (and (glyph-p node) node)))
    (if (eq side :left)
        (setf (packer-leftmost-char packer) glyph)
        (setf (packer-rightmost-char packer) glyph))
    (if glyph
        (let* ((fonts (packer-fonts packer)) (font (glyph-font glyph))
               (code (char-protrusion fonts font (glyph-char glyph) side)))
          (if (zerop code) 0 (arith:round-xn-over-d (font-quad fonts font) code 1000)))
        0)))

(defvar *character-language-data* 0
  "What LuaTeX's new_char gives a character made behind the scenes: make_lang_data of the current
\\uchyph, language and hyphen minima. The host binds it around line breaking.")

(defun new-margin-kern (width glyph side)
  (unless (glyph-p glyph)
    (pack-error "margin kerning: invalid pointer to marginal char node"))
  (let ((kern (new-node +margin-kern+ (if (eq side :left) 0 1))))
    (setf (margin-kern-width kern) width
          (margin-kern-glyph kern) (new-character (glyph-font glyph) (glyph-char glyph)
                                                  *character-language-data*))
    kern))

(defun margin-side (kern)
  (if (zerop (node-subtype kern)) :left :right))
