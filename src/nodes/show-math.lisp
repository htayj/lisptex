(in-package :lisptex.nodes)

(defconstant +math-style-command+ 57)

(defparameter *style-names*
  #("displaystyle" "crampeddisplaystyle" "textstyle" "crampedtextstyle" "scriptstyle"
    "crampedscriptstyle" "scriptscriptstyle" "crampedscriptscriptstyle"))

(defun options-set-p (options wanted)
  (= (logand options wanted) wanted))

(defun put-options (printer options names)
  "NAMES are (bits . text); nothing is shown unless the bit that marks explicit options is set."
  (when (options-set-p options 8)
    (put-text printer " [ ")
    (loop for (bits . text) in names
          when (options-set-p options (logior bits 8)) do (put-text printer text))
    (put-text printer "]")))

(defun put-hexadecimal (printer integer)
  "TeX's print_qhex. Negative numbers give characters below 0, as in LuaTeX."
  (let ((digits '()))
    (loop do (multiple-value-bind (rest digit) (truncate integer 16)
               (push (code-char (+ digit (if (< digit 10) 48 55))) digits)
               (setf integer rest))
          until (zerop integer))
    (put-string printer "\"")
    (put-string printer digits)))

(defun show-family-character (printer kernel)
  (put-escaped printer "fam")
  (put-integer printer (if kernel (kernel-fam kernel) 0))
  (put-string printer " ")
  (put-code printer (if kernel (kernel-char kernel) 0)))

(defun show-delimiter (printer delim)
  "For a missing delimiter LuaTeX shows the static memory at address 0, which holds a glue type.
For a real one it reads past the end of the node and may print options, a height, a depth or a
class out of whatever follows in memory; those are left out here."
  (cond
    ((null delim) (put-text printer "depth=") (put-scaled printer (* 39 arith:+unity+))
     (put-text printer " ") (put-hexadecimal printer 0))
    (t
     (let ((small-fam (delim-small-fam delim)) (small-char (delim-small-char delim))
           (large-fam (delim-large-fam delim)) (large-char (delim-large-char delim)))
       (cond ((minusp small-fam) (put-integer printer -1))
             ((and (< small-fam 16) (< large-fam 16) (< small-char 256) (< large-char 256))
              (put-hexadecimal printer (+ (* (+ (* small-fam 256) small-char) #x1000)
                                          (* large-fam 256) large-char)))
             ((or (and (zerop large-fam) (zerop large-char))
                  (> small-char 65535) (> large-char 65535))
              (put-hexadecimal printer small-fam)
              (put-hexadecimal printer small-char)))))))

(defun show-subsidiary (printer node char)
  (cond ((>= (length (printer-nesting printer)) (printer-depth printer))
         (when node (put-text printer " []")))
        (node
         (nested (printer char)
           (type-case (node-id node)
             ("math_char"
              (put-new-line printer)
              (show-family-character printer node))
             ("sub_box" (show-node-list printer (kernel-list node)))
             ("sub_mlist"
              (cond ((kernel-list node) (show-node-list printer (kernel-list node)))
                    (t (put-new-line printer) (put-text printer "{}")))))))))

(defun show-simple-noad (printer noad)
  (let ((subtype (node-subtype noad)))
    (if (> subtype 12)
        (put-text printer "<unknown noad type!>")
        (put-escaped printer (svref #("mathord" "mathop" "mathop" "mathop" "mathbin" "mathrel"
                                      "mathopen" "mathclose" "mathpunct" "mathinner" "underline"
                                      "overline" "vcenter")
                                    subtype)))
    (case subtype
      (2 (put-escaped printer "limits"))
      (3 (put-escaped printer "nolimits")))))

(defun show-radical (printer noad)
  (put-escaped printer (case (node-subtype noad)
                         (2 "Uroot") (3 "Uunderdelimiter") (4 "Uoverdelimiter")
                         (5 "Udelimiterunder") (6 "Udelimiterover") (7 "Uhextensible")
                         (t "radical")))
  (show-delimiter printer (radical-left noad))
  (when (radical-degree noad)
    (show-subsidiary printer (radical-degree noad) #\/))
  (unless (zerop (noad-width noad))
    (put-text printer "width=")
    (put-scaled printer (noad-width noad))
    (put-text printer " "))
  (put-options printer (noad-options noad)
               '((#x10 . "exact ") (#x11 . "left ") (#x12 . "middle ") (#x14 . "right "))))

(defun show-accent (printer noad)
  (let ((top (accent-top noad)) (bottom (accent-bottom noad)))
    (put-escaped printer (cond ((and top bottom) "Umathaccent both")
                               (top "Umathaccent")
                               (bottom "Umathaccent bottom")
                               (t "Umathaccent overlay")))
    (unless (zerop (accent-fraction noad))
      (put-text printer " fraction=")
      (put-integer printer (accent-fraction noad))
      (put-text printer " "))
    (flet ((show (accent fixed)
             (when accent
               (when fixed (put-text printer " fixed "))
               (show-family-character printer accent)))
           (need (accent)
             (unless accent (node-error "This can't happen (display_accent_noad)"))))
      (case (node-subtype noad)
        (0 (if (or top bottom)
               (progn (show top nil) (show bottom nil))
               (show-family-character printer (accent-overlay noad))))
        (1 (need top) (show top t) (show bottom nil))
        (2 (need bottom) (show top nil) (show bottom t))
        (3 (need top) (need bottom) (show top t) (show bottom t))))))

(defun show-fraction (printer noad)
  (flet ((show-side (name delim)
           (when (and delim
                      (not (and (zerop (delim-small-fam delim)) (zerop (delim-small-char delim))
                                (zerop (delim-large-fam delim)) (zerop (delim-large-char delim)))))
             (put-text printer name)
             (show-delimiter printer delim))))
    (put-escaped printer "fraction, thickness ")
    (if (= (fraction-thickness noad) +default-thickness+)
        (put-text printer "= default")
        (put-scaled printer (fraction-thickness noad)))
    (show-side ", left-delimiter " (fraction-left noad))
    (show-side ", right-delimiter " (fraction-right noad))
    (show-subsidiary printer (fraction-numerator noad) #\\)
    (show-subsidiary printer (fraction-denominator noad) #\/)))

(defun show-choice (printer choice)
  (put-escaped printer "mathchoice")
  (macrolet ((show-part (char reader)
               `(nested (printer ,char) (show-node-list printer (,reader choice)))))
    (show-part #\D choice-display)
    (show-part #\T choice-text)
    (show-part #\S choice-script)
    (show-part #\s choice-script-script)))

(defun show-style (printer style)
  (let ((subtype (node-subtype style)))
    (if (< subtype (length *style-names*))
        (put-escaped printer (svref *style-names* subtype))
        (put-text printer (format nil "[unknown command code! (~d, ~d)]" +math-style-command+
                                  subtype)))))

(defun show-scripts (printer noad)
  (show-subsidiary printer (noad-nucleus noad) #\.)
  (show-subsidiary printer (noad-sup noad) #\^)
  (show-subsidiary printer (noad-sub noad) #\_))

(defun show-math-node (printer node)
  (type-case (node-id node)
    ("style" (show-style printer node))
    ("choice" (show-choice printer node))
    ("noad" (show-simple-noad printer node) (show-scripts printer node))
    ("radical" (show-radical printer node) (show-scripts printer node))
    ("accent" (show-accent printer node) (show-scripts printer node))
    ("fence"
     (put-escaped printer (case (node-subtype node) (1 "left") (3 "right") (t "middle")))
     (show-delimiter printer (fence-delim node)))
    ("fraction" (show-fraction printer node))
    (t (put-text printer "Unknown node type!"))))
