(in-package :lisptex.math)

(declaim (inline reset-attributes))
(defun reset-attributes (node attributes)
  (assign-attributes node attributes)
  node)

(defun take-attributes (node)
  "Remove the attribute list from NODE without releasing it: the caller now holds the reference."
  (prog1 (attributed-attr node)
    (setf (attributed-attr node) nil)))

(defun text-direction (state)
  (pack:packer-text-direction (math-state-packer state)))

(defun null-box (state)
  (new-null-box (text-direction state)))

(defun hpack-natural (state list)
  (pack:hpack (math-state-packer state) list))

(defun vpack-natural (state list)
  (pack:vpack (math-state-packer state) list :max-depth arith:+max-dimen+
                                             :direction (math-state-direction state)))

(defun math-kern (width attributes &optional (subtype 0))
  (reset-attributes (new-kern width subtype) attributes))

(defun char-node-p (node)
  (and node (= (node-id node) +glyph+)))

(defun box-node-p (node)
  (and node (<= (node-id node) +vlist+)))

(defun list-tail (node)
  (tail-of-list node))

(defun append-node (list node)
  "Put NODE after the last node of LIST, which may be empty; return the list."
  (cond ((null list) node)
        (t (couple-nodes (list-tail list) node)
           list)))

(defun try-couple-nodes (a b)
  (if b
      (couple-nodes a b)
      (setf (node-next a) nil)))

(defun math-glyph (font char attributes)
  (let ((glyph (new-glyph font char)))
    (setf (node-subtype glyph) +protected-glyph+)
    (reset-attributes glyph attributes)))

(defun math-clone (kernel)
  "A flat copy of a nucleus, sharing its list."
  (when kernel
    (let ((clone (new-node (node-id kernel) 0)))
      (reset-attributes clone (node-attr kernel))
      (if (= (node-id kernel) +math-char+)
          (setf (kernel-fam clone) (kernel-fam kernel)
                (kernel-char clone) (kernel-char kernel))
          (setf (kernel-list clone) (kernel-list kernel)))
      clone)))

(defun fraction-rule (state thickness attributes subtype size family)
  (let ((rule (if (/= 0 (math-state-rules-mode state))
                  (let ((rule (new-rule subtype)))
                    (setf (rule-index rule) size
                          (rule-transform rule) (family-font state family size))
                    rule)
                  (new-rule +normal-rule+))))
    (setf (rule-direction rule) (math-state-direction state)
          (rule-height rule) thickness
          (rule-depth rule) 0)
    (reset-attributes rule attributes)))

(defun overbar (state box gap thickness height attributes subtype size family)
  "A vlist of BOX under a kern, a rule and another kern."
  (let ((above (math-kern gap attributes))
        (rule (fraction-rule state thickness attributes subtype size family))
        (top (math-kern height attributes)))
    (couple-nodes above box)
    (couple-nodes rule above)
    (couple-nodes top rule)
    (reset-attributes (vpack-natural state top) attributes)))

(defun char-box (state font char attributes)
  "A box holding one character, as wide as the character and its italic correction unless the
font is an OpenType one."
  (let ((box (null-box state)))
    (setf (box-width box) (if (do-new-math-but-not-p state font)
                              (char-width state font char)
                              (i+ (char-width state font char) (char-italic state font char)))
          (box-height box) (char-height state font char)
          (box-depth box) (char-depth state font char)
          (node-subtype box) +math-char-list+)
    (reset-attributes box attributes)
    (setf (box-list box) (math-glyph font char attributes))
    box))

(defun stack-into-box (state box font char)
  "Put a character on top of a vertical BOX or at the end of a horizontal one. Return what it
adds to the size."
  (let ((piece (char-box state font char (node-attr box))))
    (cond ((= (node-id box) +vlist+)
           (try-couple-nodes piece (box-list box))
           (setf (box-list box) piece
                 (box-height box) (box-height piece))
           (when (< (box-width box) (box-width piece))
             (setf (box-width box) (box-width piece)))
           (height-plus-depth state font char))
          (t
           (setf (box-list box) (append-node (box-list box) piece))
           (when (< (box-height box) (box-height piece))
             (setf (box-height box) (box-height piece)))
           (when (< (box-depth box) (box-depth piece))
             (setf (box-depth box) (box-depth piece)))
           (char-width state font char)))))

(defun zero-glue ()
  (new-node +glue+ 0))

(defun stack-glue-into-box (box minimum maximum)
  (let ((glue (zero-glue)))
    (setf (spacing-width glue) minimum
          (spacing-stretch glue) (i- maximum minimum))
    (when (node-attr box)
      (reset-attributes glue (node-attr box)))
    (cond ((= (node-id box) +vlist+)
           (try-couple-nodes glue (box-list box))
           (setf (box-list box) glue))
          (t (setf (box-list box) (append-node (box-list box) glue))))))

(defun ss-glue ()
  (let ((glue (zero-glue)))
    (setf (spacing-stretch glue) arith:+unity+
          (spacing-stretch-order glue) 2
          (spacing-shrink glue) arith:+unity+
          (spacing-shrink-order glue) 2)
    glue))

(defun rebox (state box width)
  "Centre the contents of BOX in a box of WIDTH."
  (cond ((and (/= (box-width box) width) (box-list box))
         (when (= (node-id box) +vlist+)
           (let ((wrapped (hpack-natural state box)))
             (reset-attributes wrapped (node-attr box))
             (setf box wrapped)))
         (let ((list (box-list box))
               (attributes (node-attr box))
               (left (ss-glue))
               (right (ss-glue)))
           (reset-attributes left attributes)
           (reset-attributes right attributes)
           (when (and (char-node-p list) (null (node-next list)))
             (let ((natural (char-width state (glyph-font list) (glyph-char list))))
               (when (/= natural (box-width box))
                 (couple-nodes list (math-kern (i- (box-width box) natural) attributes)))))
           (setf (box-list box) nil)
           (flush-node box)
           (couple-nodes left list)
           (couple-nodes (list-tail list) right)
           (let ((result (pack:hpack (math-state-packer state) left :size width :mode :exactly)))
             (reset-attributes result attributes))))
        (t (setf (box-width box) width)
           box)))

(defun fetch (state kernel)
  "Set the current font and character from a math character, reporting what is missing."
  (let* ((char (kernel-char kernel))
         (family (kernel-fam kernel))
         (font (family-font state family (math-state-current-size state))))
    (setf (math-state-current-char state) char
          (math-state-current-font state) font)
    (cond ((zerop font)
           (math-error-with-help
            state
            '("Somewhere in the math formula just ended, you used the"
              "stated character from an undefined font family. For example,"
              "plain TeX doesn't allow \\it or \\sl in subscripts. Proceed,"
              "and I'll try to forget that I needed that character.")
            "\\~a~d is undefined (character ~d)"
            (case (math-state-current-size state)
              (#.+text-size+ "textfont")
              (#.+script-size+ "scriptfont")
              (t "scriptscriptfont"))
            family char))
          ((not (char-exists-p state font char))
           (let ((warning (math-state-char-warning state)))
             (when warning (funcall warning font char)))))
    (values font char)))

(defun current-char-exists-p (state)
  (char-exists-p state (math-state-current-font state) (math-state-current-char state)))

(defun set-current-size (state style)
  (setf (math-state-current-size state) (style-size style)))

(defun clean-box (state kernel style current-style subtype)
  "Put a noad field into a box with no shift, converting it in STYLE."
  (let ((list nil) (mlist nil) (convert t))
    (cond ((null kernel)
           (setf list (null-box state)
                 (node-subtype list) +math-list-list+
                 convert nil))
          (t
           (case (node-id kernel)
             (#.+math-char+
              (setf mlist (new-node +noad+ +ord-noad+)
                    (noad-nucleus mlist) (math-clone kernel)))
             (#.+sub-box+
              (setf list (kernel-list kernel)
                    convert nil))
             (#.+sub-mlist+ (setf mlist (kernel-list kernel)))
             (t
              (setf list (null-box state)
                    (node-subtype list) +math-list-list+
                    convert nil)))))
    (when convert
      (setf list (mlist-to-hlist state mlist style nil))
      (set-current-size state current-style))
    (let ((box (if (and list (not (char-node-p list)) (null (node-next list))
                        (box-node-p list) (zerop (box-shift list)))
                   list
                   (hpack-natural state list))))
      (when (and (not (eq box list)) list)
        (reset-attributes box (node-attr list)))
      (setf (node-subtype box) subtype)
      (let ((first (box-list box)))
        (when (char-node-p first)
          (let ((second (node-next first)))
            (when (and second (null (node-next second)) (not (char-node-p second))
                       (= (node-id second) +kern+))
              (flush-node second)
              (setf (node-next first) nil)))))
      box)))
