(in-package :lisptex.math)

(defun delimiter-height (state max-depth max-height axis)
  "get_delimiter_height: the size \\left and \\right ask for."
  (let* ((delta2 (if axis
                     (i+ max-depth (math-axis-size state (math-state-current-size state)))
                     max-depth))
         (delta1 (i- (i+ max-height max-depth) delta2)))
    (when (> delta2 delta1)
      (setf delta1 delta2))
    (let ((delta (i* (truncate delta1 500) (math-state-delimiter-factor state)))
          (shortfall (i- (i+ delta1 delta1) (math-state-delimiter-shortfall state))))
      (if (< delta shortfall) shortfall delta))))

(defun effective-advance (state font part horizontal)
  "The advance of PART, or the size of its glyph if it has none. Only that can be negative."
  (let ((advance (part-advance part)))
    (if (zerop advance)
        (if horizontal
            (char-width state font (part-glyph part))
            (height-plus-depth state font (part-glyph part)))
        advance)))

(defun stack-length (measures copies font)
  "The natural length of a stack with COPIES of each extender. MEASURES holds for each part its
advance, the most it may overlap the part before, its end overlap and whether it is an extender.
A copy overlaps what precedes it by no more than the end overlap of that."
  (let ((length 0) (previous-overlap 0))
    (loop for (advance overlap end extender) in measures
          for count = (if extender copies 1)
          when (plusp count)
            do (when (minusp advance)
                 (fatal "bad extensible character in font ~d" font))
               (incf length (+ (- advance (min overlap previous-overlap))
                               (* (1- count) (- advance (min overlap end)))))
               (setf previous-overlap end))
    (int32 length)))

(defun make-extensible (state font char size min-overlap horizontal attributes)
  "A box of the parts of extensible CHAR, at least SIZE long if the recipe can repeat parts."
  (let* ((box (null-box state))
         (parts (variants-of state font char horizontal))
         (extenders 0) (fixed 0) (with-extenders -1)
         (min-overlap (max min-overlap 0)))
    (retype-node box (if horizontal +hlist+ +vlist+))
    (when attributes
      (reset-attributes box attributes))
    (dolist (part parts)
      (unless (char-exists-p state font (part-glyph part))
        (math-error-with-help
         state
         '("Each glyph part in an extensible item should exist in the font."
           "I will give up trying to find a suitable size for now. Fix your font!")
         "Variant part doesn't exist.")
        (setf (box-width box) (math-state-null-delimiter-space state))
        (return-from make-extensible box))
      (if (plusp (part-extender part)) (incf extenders) (incf fixed))
      (when (or (minusp (part-start part)) (minusp (part-end part)) (minusp (part-advance part)))
        (math-error-with-help
         state
         '("All measurements in extensible items should be positive."
           "To get around this problem, I have changed the font metrics."
           "Fix your font!")
         "Extensible recipe has negative fields.")
        (setf (part-start part) (max 0 (part-start part))
              (part-end part) (max 0 (part-end part))
              (part-advance part) (max 0 (part-advance part)))))
    (when (zerop fixed)
      (math-error-with-help
       state
       '("Each extensible recipe should have at least one non-repeatable part."
         "To get around this problem, I have changed the first part to be"
         "non-repeatable. Fix your font!")
       "Extensible recipe has no fixed parts.")
      (when parts (setf (part-extender (first parts)) 0))
      (setf fixed 1)
      (decf extenders))
    (let ((measures (loop for part in parts
                          collect (list (effective-advance state font part horizontal)
                                        (min (part-start part) min-overlap)
                                        (part-end part)
                                        (plusp (part-extender part)))))
          (natural 0))
      (loop while (and (< natural size) (plusp extenders))
            do (incf with-extenders)
               (let ((longer (stack-length measures with-extenders font)))
                 (when (and (plusp with-extenders) (<= longer natural))
                   (fatal "extensible character ~d in font ~d does not grow with its extenders"
                          char font))
                 (setf natural longer))))
    (let ((natural 0) (stretch 0) (previous-overlap 0))
      (dolist (part parts)
        (loop repeat (if (zerop (part-extender part)) 1 (max with-extenders 0))
              do (let* ((d (min (part-start part) previous-overlap))
                        (c (min d min-overlap)))
                   (when (plusp d)
                     (stack-glue-into-box box (- d) (- c))
                     (setf stretch (i+ stretch (- d c))
                           natural (i- natural d)))
                   (setf natural (i+ natural (stack-into-box state box font (part-glyph part)))
                         previous-overlap (part-end part)))))
      (when (and (> size natural) (plusp stretch))
        (let ((d (min (- size natural) stretch)))
          (setf (box-glue-order box) 0
                (box-glue-sign box) 1
                (box-glue-set box) (/ (coerce d 'single-float) (coerce stretch 'single-float))
                natural (i+ natural d))))
      (cond (horizontal
             (setf (box-width box) natural
                   (node-subtype box) +math-h-extensible-list+))
            (t
             (setf (box-height box) natural
                   (node-subtype box) +math-v-extensible-list+))))
    box))

(defun delimiter-box (state font char size min-overlap horizontal attributes)
  "get_delim_box: the make_extensible callback, or MAKE-EXTENSIBLE."
  (let* ((hook (math-state-make-extensible-hook state))
         (box (and hook (funcall hook font char size min-overlap horizontal attributes))))
    (cond ((null box) (make-extensible state font char size min-overlap horizontal attributes))
          ((box-node-p box) box)
          (t (fatal "invalid extensible character ~d created for font ~d, [h|v]list expected"
                    char font)))))

(defun delimiter-shift (state box flat same parts-done shift size)
  (unless (or flat
              (and (/= same 0) (delimiter-mode-p state +delimiter-mode-same-nos+))
              (and (not parts-done) (delimiter-mode-p state +delimiter-mode-char-nos+))
              (delimiter-mode-p state +delimiter-mode-no-shift+))
    (setf (box-shift box) (half (i- (box-height box) (box-depth box))))
    (when shift
      (setf (box-shift box) (i- (box-shift box) (math-axis-size state size))))))

(defun find-delimiter-char (state delimiter size target flat)
  "Search the small and then the large character of DELIMITER and their successors for one of
TARGET size. Return the font and character, whether to build it from parts, and the character
the last search started from."
  (let ((font 0) (char 0) (widest 0) (steps 0) (start 0))
    (flet ((try (family first)
             (setf start first)
             (when (or (/= family 0) (/= first 0))
               (let ((candidate-font (family-font state family size)))
                 (when (/= candidate-font 0)
                   (let ((candidate first))
                     (loop
                       (incf steps)
                       (unless (char-exists-p state candidate-font candidate)
                         (return))
                       (let ((extent (if flat
                                         (char-width state candidate-font candidate)
                                         (height-plus-depth state candidate-font candidate)))
                             (tag (tag-of state candidate-font candidate)))
                         (when (> extent widest)
                           (setf font candidate-font
                                 char candidate
                                 widest extent)
                           (when (and (>= extent target)
                                      (or (new-math-font-p state candidate-font) (/= tag 3)))
                             (return-from find-delimiter-char (values font char nil start))))
                         (when (= tag 3)
                           (return-from find-delimiter-char
                             (values candidate-font candidate t start)))
                         (when (> steps 10000)
                           (math-error-with-help
                            state
                            '("You managed to create a seemingly endless charlist chain in the current"
                              "font. I have counted until 10000 already and still have not escaped, soI will jump out of the loop all by myself now. Fix your font!")
                            "Math error: endless loop in charlist (U+~(~4,'0x~) in ~a)"
                            candidate
                            (font-label (font-object state candidate-font)))
                           (return-from find-delimiter-char (values font char nil start)))
                         (unless (= tag 2)
                           (return))
                         (setf candidate (successor-of state candidate-font candidate))))))))))
      (try (delim-small-fam delimiter) (delim-small-char delimiter))
      (try (delim-large-fam delimiter) (delim-large-char delimiter)))
    (values font char nil start)))

(defun do-delimiter (state delimiter size target flat style shift &key (same 0))
  "A box with the variant of DELIMITER that is at least TARGET high and deep, or wide if FLAT,
built from parts if needed, and centred on the axis if SHIFT. DELIMITER is flushed. SAME is the
same-size mark of a fence. Return the box, whether it was built from parts, and its italic
correction."
  (when (and delimiter
             (zerop (delim-small-fam delimiter)) (zerop (delim-large-fam delimiter))
             (zerop (delim-small-char delimiter)) (zerop (delim-large-char delimiter)))
    (let ((box (null-box state)))
      (setf (node-subtype box) +math-v-delimiter-list+)
      (unless flat
        (setf (box-width box) (math-state-null-delimiter-space state)))
      (setf (attributed-attr box) (take-attributes delimiter))
      (flush-node delimiter)
      (return-from do-delimiter (values box nil 0))))
  (multiple-value-bind (font char do-parts start)
      (if delimiter
          (find-delimiter-char state delimiter size target flat)
          (values 0 0 nil 0))
    (let ((attributes (and delimiter (take-attributes delimiter)))
          (box nil) (stack nil) (italic 0) (parts-done nil)
          (same (if delimiter same 0)))
      (when delimiter (flush-node delimiter))
      (cond ((/= font 0)
             (cond ((and do-parts (variants-of state font char flat))
                    (setf parts-done t
                          box (delimiter-box state font char target
                                             (required state :connector-overlap-min style)
                                             flat attributes)
                          italic (if (do-new-math-p state font)
                                     (char-vert-italic state font start)
                                     (char-italic state font start))
                          stack t))
                   (t
                    (setf box (char-box state font char attributes)
                          italic (char-italic state font char)))))
            (t
             (setf box (null-box state))
             (reset-attributes box attributes)
             (cond (flat
                    (setf (box-width box) 0
                          (node-subtype box) +math-h-delimiter-list+))
                   (t
                    (setf (box-width box) (math-state-null-delimiter-space state)
                          (node-subtype box) +math-v-delimiter-list+)))))
      (delimiter-shift state box flat same parts-done shift size)
      (release-attributes attributes)
      (values box stack italic))))
