(in-package #:lisptex.engine)

;;; Math mode (texmath.c, and the math entries of maincontrol.c). The conversion of a finished
;;; math list is LISPTEX.MATH's; this file scans formulas into math lists and puts the results
;;; into the surrounding lists.

(define-constants
  +token-every-math-text+ 8 +token-every-display-text+ 9
  +ord-noad+ 0 +op-noad+ 1 +op-limits-noad+ 2 +op-no-limits-noad+ 3 +bin-noad+ 4 +rel-noad+ 5
  +open-noad+ 6 +close-noad+ 7 +punct-noad+ 8 +inner-noad+ 9 +under-noad+ 10 +over-noad+ 11
  +vcenter-noad+ 12
  +left-noad-side+ 1 +middle-noad-side+ 2 +right-noad-side+ 3 +no-noad-side+ 4
  +noad-option-axis+ #x0a +noad-option-no-axis+ #x0c +noad-option-exact+ #x18
  +noad-option-left+ #x19 +noad-option-middle+ #x1a +noad-option-right+ #x1c
  +noad-option-no-sub-script+ #x29 +noad-option-no-super-script+ #x2a
  +noad-option-no-rule+ #x2c
  +above-code+ 0 +over-code+ 1 +atop-code+ 2 +skewed-code+ 3 +delimited-code+ 4
  +before-display-penalty+ 6 +after-display-penalty+ 7 +equation-number-penalty+ 8
  +equation-list+ 6 +equation-number-list+ 7
  +math-parameter-count+ 113)

(define-symbol-macro m-style (ls-math-style cur-list))
(define-symbol-macro dir-math-save (ls-math-dir cur-list))
(define-symbol-macro incompleat-noad (ls-incompleat-noad cur-list))
(define-symbol-macro delim-ptr (ls-delim cur-list))

(defun sup-sup-style (style)
  (mt:sup-style (mt:sup-style style)))

;;; The state LISPTEX.MATH converts with. The table of equivalents owns the math parameters and
;;; the family fonts, with their save stack; the state is brought up to date from it before a
;;; conversion, and what fixup_math_parameters and finalize_math_parameters set in the state is
;;; written back as assignments.

(defmethod mt:find-font ((table engine-font-table) number)
  (and (valid-font-p number) (/= number 0) (font-metrics number)))

(defmethod mt:font-skew-char ((table engine-font-table) number)
  (if (valid-font-p number) (ef-skew-char (font-entry number)) -1))

(defvar *math-glue-specs* (make-hash-table :test 'eq :weakness :key)
  "The glue specification node that stands for a glue value in the math state.")

(defun math-spec-node (glue)
  (or (gethash glue *math-glue-specs*)
      (setf (gethash glue *math-glue-specs*) (glue-spec-node glue))))

(defun math-error-hook (message help)
  (apply #'error-with message help))

(defun math-letter-p (char)
  (= (cat-code-of char) +letter-cmd+))

(defun sync-math-families (state)
  (dotimes (family 256)
    (dotimes (size 3)
      (let ((font (tb:family-font eqtb family size)))
        (unless (= font (mt:family-font state family size))
          (setf (mt:family-font state family size) font))))))

(defun sync-math-parameters (state)
  (dotimes (parameter +math-parameter-count+)
    (dotimes (style 8)
      (let ((value (tb:math-param eqtb parameter style)))
        (setf (mt:math-parameter state parameter style)
              (if (glue-p value) (math-spec-node value) value))))))

(defun sync-math-settings (state)
  (macrolet ((ints (&rest pairs)
               `(setf ,@(loop for (slot code) on pairs by #'cddr
                              append `((,slot state) (int-par ,code)))))
             (dimens (&rest pairs)
               `(setf ,@(loop for (slot code) on pairs by #'cddr
                              append `((,slot state) (dimen-par ,code))))))
    (ints mt:math-state-delimiter-factor +delimiter-factor-code+
          mt:math-state-direction +math-direction-code+
          mt:math-state-bin-op-penalty +bin-op-penalty-code+
          mt:math-state-rel-penalty +rel-penalty-code+
          mt:math-state-pre-bin-op-penalty +pre-bin-op-penalty-code+
          mt:math-state-pre-rel-penalty +pre-rel-penalty-code+
          mt:math-state-italics-mode +math-italics-mode-code+
          mt:math-state-scripts-mode +math-scripts-mode-code+
          mt:math-state-nolimits-mode +math-nolimits-mode-code+
          mt:math-state-delimiters-mode +math-delimiters-mode-code+
          mt:math-state-rules-mode +math-rules-mode-code+
          mt:math-state-rules-fam +math-rules-fam-code+
          mt:math-state-rule-thickness-mode +math-rule-thickness-mode-code+
          mt:math-state-script-box-mode +math-script-box-mode-code+
          mt:math-state-script-char-mode +math-script-char-mode-code+
          mt:math-state-penalties-mode +math-penalties-mode-code+
          mt:math-state-defaults-mode +math-defaults-mode-code+
          mt:math-state-flatten-mode +math-flatten-mode-code+
          mt:math-state-old-math +mathoption-int-base-code+
          mt:math-state-disable-lig +disable-lig-code+
          mt:math-state-disable-kern +disable-kern-code+
          mt:math-state-surround-mode +math-skip-mode-code+)
    (dimens mt:math-state-delimiter-shortfall +delimiter-shortfall-code+
            mt:math-state-null-delimiter-space +null-delimiter-space-code+
            mt:math-state-script-space +script-space-code+
            mt:math-state-surround +math-surround-code+))
  (setf (mt:math-state-thin-mu-skip state) (math-spec-node (glue-par +thin-mu-skip-code+))
        (mt:math-state-med-mu-skip state) (math-spec-node (glue-par +med-mu-skip-code+))
        (mt:math-state-thick-mu-skip state) (math-spec-node (glue-par +thick-mu-skip-code+))
        (mt:math-state-surround-skip state) (math-spec-node (glue-par +math-skip-code+))))

(defun make-extensible-callback (font char size overlap horizontal attributes)
  (multiple-value-bind (ok result)
      (call-list-callback
       "make_extensible" nil
       (lambda (state)
         (lua:lua-push-integer state font)
         (lua:lua-push-integer state char)
         (lua:lua-push-integer state size)
         (lua:lua-push-integer state overlap)
         (lua:lua-push-boolean state (and horizontal t))
         (push-node-value state attributes)
         6)
       1
       (lambda (state) (list (stack-node state -1))))
    (and ok (first result))))

(defun current-math-state ()
  "The math state with the current equivalents."
  (let ((state (or math-state
                   (setf math-state
                         (mt:make-math-state packer
                                             :error-hook #'math-error-hook
                                             :char-warning #'char-warning
                                             :letter-p #'math-letter-p)))))
    (current-packer)
    (setf (mt:math-state-make-extensible-hook state)
          (and (callback-function-p "make_extensible") #'make-extensible-callback))
    (sync-math-settings state)
    (sync-math-families state)
    (sync-math-parameters state)
    state))

(defun store-math-parameters (state globalp)
  "Assign every parameter that the state now holds with another value than the equivalents."
  (let ((tracing (int-par +tracing-assigns-code+)))
    (setf (int-par +tracing-assigns-code+) 0)
    (unwind-protect
         (dotimes (parameter +math-param-ord-ord-spacing+)
           (dotimes (style 8)
             (let ((value (mt:math-parameter state parameter style)))
               (unless (eql value (tb:math-param eqtb parameter style))
                 (tb:set-math-param eqtb parameter style value globalp)))))
      (setf (int-par +tracing-assigns-code+) tracing))))

(defmethod host-math-family-changed ((host environment) table family size font level)
  (declare (ignore table))
  (let ((state (current-math-state)))
    (setf (mt:family-font state family size) font)
    (store-math-parameters state (<= level +level-one+))))

(defmacro with-math-errors (&body body)
  `(handler-case (progn ,@body)
     (mt:math-fatal-error (condition)
       (let* ((text (mt:math-error-message condition))
              (prefix "This can't happen (")
              (start (length prefix)))
         (if (and (> (length text) start) (string= prefix text :end2 start))
             (confusion (subseq text start (1- (length text))))
             (normal-error "math" text))))))

(defun math-style-name (style)
  (svref #("display" "crampeddisplay" "text" "crampedtext" "script" "crampedscript"
           "scriptscript" "crampedscriptscript")
         style))

(defun mlist-to-hlist-callback (mlist style penalties)
  (multiple-value-bind (ok result)
      (call-list-callback
       "mlist_to_hlist" "mlist to hlist"
       (lambda (state)
         (push-node-value state mlist)
         (lua:lua-push-string state (math-style-name style))
         (lua:lua-push-boolean state (and penalties t))
         3)
       1
       (lambda (state) (list (stack-node state -1))))
    (and ok (first result))))

(defun run-mlist-to-hlist (mlist penalties style)
  "run_mlist_to_hlist; returns the horizontal list."
  (when mlist
    (let ((state (current-math-state)))
      (mt:finalize-math-parameters state)
      (store-math-parameters state t)
      (setf (mt:math-state-mlist-to-hlist-hook state)
            (case (callback-defined "mlist_to_hlist")
              ((nil) nil)
              (:function #'mlist-to-hlist-callback)
              (t :disabled)))
      (with-math-errors
        (mt:run-mlist-to-hlist state mlist style penalties)))))

(defun math-parameter-error (name style)
  (error-with (format nil "Math error: parameter \\Umath~A\\~Astyle is not set"
                      name (math-style-name style))
              "Sorry, but I can't typeset math unless various parameters have"
              "been set. This is normally done by loading special math fonts"
              "into the math family slots. Your font set is lacking at least"
              "the parameter mentioned earlier."))

(defun math-quad-style (style)
  (let ((value (tb:math-param eqtb +math-param-quad+ style)))
    (cond ((eql value mt:+undefined-math-parameter+)
           (math-parameter-error "quad" style)
           0)
          (t value))))

;;; Entering and leaving math

(defun unsave-math ()
  (tb:unsave eqtb)
  (decf (tb:save-ptr eqtb))
  (nd:flush-node-list text-dir-ptr)
  (setf text-dir-ptr (tb:saved-value eqtb 0)))

(defun flush-math ()
  (nd:flush-node-list (nd:node-next cur-head))
  (nd:flush-node-list incompleat-noad)
  (setf (nd:node-next cur-head) nil
        cur-tail cur-head
        incompleat-noad nil))

(defun new-noad ()
  (nd:new-node nd:+noad+ +ord-noad+))

(defun new-kernel (&optional (id nd:+math-char+))
  (nd:new-node id 0))

(defun new-sub-box (box)
  (let ((p (new-noad))
        (q (new-kernel nd:+sub-box+)))
    (setf (nd:noad-nucleus p) q
          (nd:kernel-list q) box)
    p))

(defun new-style (style)
  (setf m-style style)
  (nd:new-node nd:+style+ style))

(defun new-save-level-math (group)
  (tb:set-saved-record eqtb 0 +saved-textdir+ 0 text-dir-ptr)
  (setf text-dir-ptr (new-dir (int-par +math-direction-code+)))
  (incf (tb:save-ptr eqtb))
  (tb:new-save-level eqtb group)
  (let ((direction (int-par +math-direction-code+)))
    (tb:eq-word-define eqtb (+ +int-base+ +body-direction-code+) direction)
    (tb:eq-word-define eqtb (+ +int-base+ +par-direction-code+) direction)
    (tb:eq-word-define eqtb (+ +int-base+ +text-direction-code+) direction)))

(defun push-math (group style)
  (when (/= (int-par +math-direction-code+) (int-par +text-direction-code+))
    (setf dir-math-save t))
  (push-nest)
  (setf mode (- +mmode+)
        incompleat-noad nil
        m-style style)
  (new-save-level-math group))

(defun enter-ordinary-math ()
  (push-math +math-shift-group+ +text-style+)
  (tb:eq-word-define eqtb (+ +int-base+ +cur-fam-code+) -1)
  (when (equiv +every-math-loc+)
    (begin-token-list (equiv +every-math-loc+) +token-every-math-text+)))

(defun init-math ()
  (cond ((= cur-cmd +math-shift-cmd+)
         (get-token)
         (cond ((and (= cur-cmd +math-shift-cmd+) (> mode 0))
                (enter-display-math))
               (t (back-input)
                  (enter-ordinary-math))))
        ((and (= cur-cmd +math-shift-cs-cmd+) (eql cur-chr +display-style+) (> mode 0))
         (enter-display-math))
        ((and (= cur-cmd +math-shift-cs-cmd+) (eql cur-chr +text-style+))
         (enter-ordinary-math))
        (t (you-cant))))

(defun start-eq-no ()
  (tb:set-saved-record eqtb 0 +saved-eqno+ 0 cur-chr)
  (incf (tb:save-ptr eqtb))
  (enter-ordinary-math))

(defun actual-box-width (box base-width)
  "The width of the last line as \\predisplaysize wants it: no glue setting enters it."
  (labels ((walk (p initial)
             (let ((w (- ar:+max-dimen+))
                   (v initial))
               (loop while p
                     do (let ((d 0) (found nil))
                          (cond
                            ((glyph-node-p p)
                             (setf d (char-width (nd:glyph-font p) (nd:glyph-char p))
                                   found t))
                            (t
                             (let ((id (nd:node-id p)))
                               (cond
                                 ((or (= id nd:+hlist+) (= id nd:+vlist+))
                                  (setf d (nd:box-width p) found t))
                                 ((= id nd:+rule+)
                                  (setf d (nd:rule-width p) found t))
                                 ((= id nd:+margin-kern+)
                                  (setf d (nd:margin-kern-width p)))
                                 ((= id nd:+kern+)
                                  (setf d (nd:kern-width p)))
                                 ((= id nd:+disc+)
                                  (cond ((nd:disc-replace p)
                                         (setf d (walk (nd:disc-replace p) 0))
                                         (when (or (<= d (- ar:+max-dimen+))
                                                   (>= d ar:+max-dimen+))
                                           (setf d 0)))
                                        (t (setf d 0)))
                                  (setf found t))
                                 ((and (= id nd:+math+) (nd:glue-zero-p p))
                                  (setf d (nd:math-surround p)))
                                 ((or (= id nd:+math+) (= id nd:+glue+))
                                  (setf d (nd:spacing-width p))
                                  (let ((sign (nd:box-glue-sign box))
                                        (order (nd:box-glue-order box)))
                                    (cond ((= sign 1)
                                           (when (and (= order (nd:spacing-stretch-order p))
                                                      (/= (nd:spacing-stretch p) 0))
                                             (setf v ar:+max-dimen+)))
                                          ((= sign 2)
                                           (when (and (= order (nd:spacing-shrink-order p))
                                                      (/= (nd:spacing-shrink p) 0))
                                             (setf v ar:+max-dimen+)))))
                                  (when (>= (nd:node-subtype p) +a-leaders+)
                                    (setf found t)))))))
                          (cond ((not found)
                                 (when (< v ar:+max-dimen+)
                                   (setf v (i32 (+ v d)))))
                                ((< v ar:+max-dimen+)
                                 (setf v (i32 (+ v d))
                                       w v))
                                (t (setf w ar:+max-dimen+)
                                   (return))))
                        (setf p (nd:node-next p)))
               w)))
    (walk (nd:box-list box) (i32 (+ (nd:box-shift box) base-width)))))

(defun swap-hang-indent ()
  "The hanging indentation as \\shapemode wants it. LuaTeX's macro negates the parameter itself,
without a save stack entry, so that the paragraph after the display sees the other sign."
  (when (member (int-par +shape-mode-code+) '(1 3 -1 -3))
    (setf (dimen-par +hang-indent-code+) (- (dimen-par +hang-indent-code+))))
  (dimen-par +hang-indent-code+))

(defun swap-parshape-indent (indentation width)
  (if (member (int-par +shape-mode-code+) '(2 3 -2 -3))
      (i32 (- (dimen-par +hsize-code+) width indentation))
      indentation))

(defun opposite-directions-p (a b)
  (or (and (= a 0) (= b 1)) (and (= a 1) (= b 0))))

(defun enter-display-math ()
  (let ((w 0) (l 0) (s 0))
    (cond ((eq cur-head cur-tail)
           (pop-nest)
           (setf w (- ar:+max-dimen+)))
          ((or (and (eq (nd:node-next cur-head) cur-tail)
                    (= (nd:node-id cur-tail) nd:+local-par+)
                    (null (nd:node-next cur-tail)))
               (and (= (int-par +math-empty-display-mode-code+) 1)
                    (only-dirs-p (nd:node-next cur-head))))
           (nd:flush-node-list (nd:node-next cur-head))
           (pop-nest)
           (setf w (- ar:+max-dimen+)))
          (t
           (line-break t +math-shift-group+)
           (setf w (actual-box-width
                    just-box
                    (i32 (* (values (ar:x-over-n (font-parameter (cur-font) 6) 1000))
                            (int-par +math-pre-display-gap-factor-code+)))))))
    (let ((shape (equiv +par-shape-loc+))
          (hang-indent (dimen-par +hang-indent-code+))
          (hang-after (int-par +hang-after-code+)))
      (cond ((or (null shape) (< (length (shape-values shape)) 2))
             (cond ((and (/= hang-indent 0)
                         (or (and (>= hang-after 0) (> (+ prev-graf 2) hang-after))
                             (< (1+ prev-graf) (- hang-after))))
                    (let ((used (swap-hang-indent)))
                      (setf l (i32 (- (dimen-par +hsize-code+) (abs used)))
                            s (if (> used 0) used 0))))
                   (t (setf l (dimen-par +hsize-code+)
                            s 0))))
            (t
             (let* ((values (shape-values shape))
                    (n (floor (length values) 2))
                    (k (if (>= (+ prev-graf 2) n) n (+ prev-graf 2))))
               (setf s (svref values (* 2 (1- k)))
                     l (svref values (1+ (* 2 (1- k))))
                     s (swap-parshape-indent s l))))))
    (let ((reversed (opposite-directions-p (int-par +math-direction-code+)
                                           (int-par +par-direction-code+))))
      (push-math +math-shift-group+ +display-style+)
      (setf mode +mmode+)
      (tb:eq-word-define eqtb (+ +int-base+ +cur-fam-code+) -1)
      (tb:eq-word-define eqtb (+ +dimen-base+ +pre-display-size-code+) w)
      (tb:eq-word-define eqtb (+ +dimen-base+ +display-width-code+) l)
      (tb:eq-word-define eqtb (+ +dimen-base+ +display-indent-code+) s)
      (tb:eq-word-define eqtb (+ +int-base+ +pre-display-direction-code+) (if reversed -1 0)))
    (when (equiv +every-display-loc+)
      (begin-token-list (equiv +every-display-loc+) +token-every-display-text+))
    (when (= (nest-ptr) 1)
      (checked-page-filter "before_display")
      (build-page))))

;;; Math characters

(defun scan-delimiter-code (kind with-class)
  "do_scan_extdef_del_code: class, small family and character, large family and character."
  (let ((class 0) (small-family 0) (small 0) (large-family 0) (large 0))
    (flet ((invalid ()
             (error-with "Invalid delimiter code"
                         "I'm going to use 0 instead of that illegal code value.")))
      (ecase kind
        (:tex
         (scan-int)
         (when with-class
           (setf class (truncate cur-val #x1000000)
                 cur-val (logand cur-val #xFFFFFF)))
         (when (> cur-val #xFFFFFF)
           (invalid)
           (setf cur-val 0))
         (setf small-family (truncate cur-val #x100000)
               small (truncate (rem cur-val #x100000) #x1000)
               large-family (truncate (logand cur-val #xFFF) #x100)
               large (rem cur-val #x100)))
        (:umath
         (when with-class
           (scan-int)
           (setf class cur-val))
         (scan-int)
         (setf small-family cur-val)
         (scan-char-num)
         (setf small cur-val)
         (when (or (< small-family 0) (> small-family 255))
           (invalid)
           (setf small-family 0 small 0)))))
    (values class small-family small large-family large)))

(defun scan-delimiter-as-mathchar (kind)
  (multiple-value-bind (class family character) (scan-delimiter-code kind t)
    (values class family character)))

(defun mathchar-from-integer (value kind)
  (ecase kind
    (:tex (values (truncate value #x1000) (truncate (rem value #x1000) #x100)
                  (rem value #x100)))
    (:umath (let ((family (logand (truncate value #x200000) #x7FF)))
              (values (rem family 8) (truncate family 8) (logand value #x1FFFFF))))))

(defun family-in-range-p (family)
  (<= 0 family 255))

(defun expand-active-character ()
  "A character whose math code is \"8000 stands for the active character."
  (setf cur-cs (tk:active-cs env cur-chr t)
        cur-cmd (eq-type cur-cs)
        cur-chr (equiv cur-cs))
  (x-token)
  (back-input))

(defun current-math-family (class family)
  "The family of a character with the given class and family, under \\fam and \\variablefam."
  (let ((cur-fam (int-par +cur-fam-code+))
        (var-fam (int-par +var-fam-code+)))
    (cond ((and (= class +math-use-current-family-code+) (family-in-range-p cur-fam)) cur-fam)
          ((and (= family var-fam) (family-in-range-p var-fam)) cur-fam)
          (t family))))

(defun start-math-group (p style)
  (back-input)
  (scan-left-brace)
  (tb:set-saved-record eqtb 0 +saved-math+ 0 p)
  (incf (tb:save-ptr eqtb))
  (push-math +math-group+ style)
  t)

(defun scan-math-style (p style)
  (skip-spaces-and-relax-x)
  (start-math-group p style))

(defun scan-math (p style)
  "Fill the kernel P from what comes next. True if a subformula was begun instead."
  (let ((class 0) (family 0) (character 0))
    (flet ((code (c f ch) (setf class c family f character ch)))
      (loop
        (skip-spaces-and-relax-x)
        (when (= cur-cmd +char-num-cmd+)
          (scan-char-num)
          (setf cur-chr cur-val
                cur-cmd +char-given-cmd+))
        (cond
          ((or (= cur-cmd +letter-cmd+) (= cur-cmd +other-char-cmd+)
               (= cur-cmd +char-given-cmd+))
           (multiple-value-call #'code (tb:math-code eqtb cur-chr))
           (cond ((= class 8) (expand-active-character))
                 (t (return))))
          ((= cur-cmd +math-char-num-cmd+)
           (multiple-value-call #'code
             (scan-mathchar (case cur-chr
                              (0 :tex)
                              (1 :umath)
                              (2 :umathnum)
                              (t (confusion "scan_math")))))
           (return))
          ((= cur-cmd +math-given-cmd+)
           (multiple-value-call #'code (mathchar-from-integer cur-chr :tex))
           (return))
          ((= cur-cmd +xmath-given-cmd+)
           (multiple-value-call #'code (mathchar-from-integer cur-chr :umath))
           (return))
          ((= cur-cmd +delim-num-cmd+)
           (multiple-value-call #'code
             (scan-delimiter-as-mathchar (case cur-chr
                                           (0 :tex)
                                           (1 :umath)
                                           (t (confusion "scan_math")))))
           (return))
          (t (return-from scan-math (start-math-group p style))))))
    (nd:retype-node p nd:+math-char+)
    (setf (nd:kernel-char p) character
          (nd:kernel-fam p) (current-math-family class family))
    nil))

(defun class-noad-type (class)
  (case class
    (0 +ord-noad+) (1 +op-noad+) (2 +bin-noad+) (3 +rel-noad+) (4 +open-noad+)
    (5 +close-noad+) (6 +punct-noad+)
    (t nil)))

(defun set-math-char (class family character)
  (cond
    ((= class 8) (expand-active-character))
    (t
     (let ((p (new-noad))
           (q (new-kernel))
           (cur-fam (int-par +cur-fam-code+))
           (var-fam (int-par +var-fam-code+)))
       (setf (nd:noad-nucleus p) q
             (nd:kernel-char q) character
             (nd:kernel-fam q) family)
       (cond ((= class +math-use-current-family-code+)
              (when (family-in-range-p cur-fam)
                (setf (nd:kernel-fam q) cur-fam))
              (setf (nd:node-subtype p) +ord-noad+))
             ((and (= family var-fam) (family-in-range-p var-fam))
              (when (family-in-range-p cur-fam)
                (setf (nd:kernel-fam q) cur-fam)))
             (t (let ((type (class-noad-type class)))
                  (when type (setf (nd:node-subtype p) type)))))
       (tail-append p)))))

(defun math-char-in-text (class family character)
  (if (= class 8)
      (expand-active-character)
      (tail-append (new-char (tb:family-font eqtb (logand family 255) 0) character))))

(defun scanned-mathchar ()
  (scan-mathchar (case cur-chr (0 :tex) (1 :umath) (t :umathnum))))

(defun run-math-char-num ()
  (multiple-value-call (if (= (abs mode) +mmode+) #'set-math-char #'math-char-in-text)
    (scanned-mathchar)))

(defun run-math-given ()
  (multiple-value-call (if (= (abs mode) +mmode+) #'set-math-char #'math-char-in-text)
    (mathchar-from-integer cur-chr :tex)))

(defun run-xmath-given ()
  (multiple-value-call (if (= (abs mode) +mmode+) #'set-math-char #'math-char-in-text)
    (mathchar-from-integer cur-chr :umath)))

(defun run-letter-mmode ()
  (multiple-value-call #'set-math-char (tb:math-code eqtb cur-chr)))

(defun run-char-num-mmode ()
  (scan-char-num)
  (setf cur-chr cur-val)
  (run-letter-mmode))

(defun run-delim-num ()
  (multiple-value-call #'set-math-char
    (scan-delimiter-as-mathchar (if (eql cur-chr 0) :tex :umath))))

;;; Atoms

(defun math-left-brace ()
  (tail-append (new-noad))
  (let ((q (new-kernel)))
    (setf (nd:noad-nucleus cur-tail) q)
    (back-input)
    (scan-math q m-style)))

(defun math-math-comp ()
  (tail-append (new-noad))
  (setf (nd:node-subtype cur-tail) cur-chr)
  (let ((q (new-kernel)))
    (setf (nd:noad-nucleus cur-tail) q)
    (scan-math q (if (eql cur-chr +over-noad+) (mt:cramped-style m-style) m-style))))

(defun math-limit-switch ()
  (cond ((and (not (eq cur-head cur-tail))
              (= (nd:node-id cur-tail) nd:+noad+)
              (<= +op-noad+ (nd:node-subtype cur-tail) +op-no-limits-noad+))
         (setf (nd:node-subtype cur-tail) cur-chr))
        (t (error-with "Limit controls must follow a math operator"
                       "I'm ignoring this misplaced \\limits or \\nolimits command."))))

(defun scan-delimiter (p kind)
  "Fill the delimiter node P, which may be NIL. KIND is :TEX after \\radical, :UMATH after
\\Uradical and its relatives, :NONE where a delimiter token or \\delimiter is expected."
  (let ((small-family 0) (small 0) (large-family 0) (large 0))
    (flet ((code (class sf sc lf lc)
             (declare (ignore class))
             (setf small-family sf small sc large-family lf large lc)))
      (ecase kind
        (:tex (multiple-value-call #'code (scan-delimiter-code :tex t)))
        (:umath (multiple-value-call #'code (scan-delimiter-code :umath nil)))
        (:none
         (skip-spaces-and-relax-x)
         (cond ((or (= cur-cmd +letter-cmd+) (= cur-cmd +other-char-cmd+))
                (multiple-value-call #'code 0 (tb:del-code eqtb cur-chr)))
               ((= cur-cmd +delim-num-cmd+)
                (multiple-value-call #'code
                  (scan-delimiter-code (case cur-chr
                                         (0 :tex)
                                         (1 :umath)
                                         (t (confusion "scan_delimiter1")))
                                       t)))
               (t (setf small-family -1))))))
    (when p
      (when (< small-family 0)
        (back-input)
        (error-with "Missing delimiter (. inserted)"
                    "I was expecting to see something like `(' or `\\{' or"
                    "`\\}' here. If you typed, e.g., `{' instead of `\\{', you"
                    "should probably delete the `{' by typing `1' now, so that"
                    "braces don't get unbalanced. Otherwise just proceed"
                    "Acceptable delimiters are characters whose \\delcode is"
                    "nonnegative, or you can use `\\delimiter <delimiter code>'.")
        (setf small-family 0 small 0 large-family 0 large 0))
      (setf (nd:delim-small-fam p) small-family
            (nd:delim-small-char p) small
            (nd:delim-large-fam p) large-family
            (nd:delim-large-char p) large))))

(defun new-delimiter ()
  (nd:new-node nd:+delim+ 0))

(defun math-radical ()
  (let* ((code cur-chr)
         (options 0)
         (defaults (> (int-par +math-defaults-mode-code+) 0))
         (used-style (mt:cramped-style m-style)))
    (tail-append (nd:new-node nd:+radical+ code))
    (let ((radical cur-tail))
      (setf (nd:radical-left radical) (new-delimiter))
      (loop
        (cond ((scan-keyword "width")
               (scan-normal-dimen)
               (setf (nd:noad-width radical) cur-val))
              ((scan-keyword "left") (setf options (logior options +noad-option-left+)))
              ((scan-keyword "middle") (setf options (logior options +noad-option-middle+)))
              ((scan-keyword "right") (setf options (logior options +noad-option-right+)))
              (t (return))))
      (setf (nd:noad-options radical) options)
      (scan-delimiter (nd:radical-left radical) (if (eql code 0) :tex :umath))
      (case code
        (3 (when defaults (setf used-style (mt:sub-style m-style))))
        (4 (when defaults (setf used-style (mt:sup-style m-style))))
        (5 (when defaults (setf used-style m-style)))
        ((0 1 2 6 7))
        (t (confusion "math_radical")))
      (cond ((eql code 7)
             (setf (nd:noad-nucleus radical) (new-kernel nd:+sub-box+)))
            ((eql code 2)
             (let ((q (new-kernel)))
               (setf (nd:node-next q) radical
                     (nd:radical-degree radical) q)
               (unless (scan-math q (sup-sup-style m-style))
                 (setf (nd:node-next q) nil)
                 (let ((nucleus (new-kernel)))
                   (setf (nd:noad-nucleus radical) nucleus)
                   (scan-math nucleus used-style)))))
            (t
             (let ((nucleus (new-kernel)))
               (setf (nd:noad-nucleus radical) nucleus)
               (scan-math nucleus used-style)))))))

(defun accent-character (class family character)
  (unless (and (= character 0) (= family 0))
    (let ((q (new-kernel)))
      (setf (nd:kernel-char q) character
            (nd:kernel-fam q) (current-math-family class family))
      q)))

(defun math-ac ()
  (when (= cur-cmd +accent-cmd+)
    (error-with "Please use \\mathaccent for accents in math mode"
                "I'm changing \\accent to \\mathaccent here; wish me luck."
                "(Accents are not the same in formulas as they are in text.)"))
  (tail-append (nd:new-node nd:+accent+ 0))
  (let ((accent cur-tail)
        (top nil) (bottom nil) (overlay nil))
    (flet ((umath () (multiple-value-list (scan-mathchar :umath)))
           (fixed (value) (when (scan-keyword "fixed") (setf (nd:node-subtype accent) value))))
      (cond
        ((eql cur-chr 0) (setf top (multiple-value-list (scan-mathchar :tex))))
        ((eql cur-chr 1)
         (cond ((scan-keyword "fixed")
                (setf (nd:node-subtype accent) 1
                      top (umath)))
               ((scan-keyword "both")
                (fixed 1)
                (setf top (umath))
                (when (scan-keyword "fixed")
                  (incf (nd:node-subtype accent) 2))
                (setf bottom (umath)))
               ((scan-keyword "bottom")
                (fixed 2)
                (setf bottom (umath)))
               ((scan-keyword "top")
                (fixed 1)
                (setf top (umath)))
               ((scan-keyword "overlay")
                (fixed 1)
                (setf overlay (umath)))
               (t (setf top (umath))))
         (when (scan-keyword "fraction")
           (scan-int)
           (setf (nd:accent-fraction accent) cur-val)))
        (t (confusion "mathaccent"))))
    (when top (setf (nd:accent-top accent) (apply #'accent-character top)))
    (when bottom (setf (nd:accent-bottom accent) (apply #'accent-character bottom)))
    (when overlay (setf (nd:accent-overlay accent) (apply #'accent-character overlay)))
    (let ((q (new-kernel)))
      (setf (nd:noad-nucleus accent) q)
      (scan-math q (mt:cramped-style m-style)))))

(defun append-italic-correction-mmode ()
  (tail-append (nd:new-kern 0)))

(defun run-vcenter ()
  (scan-spec +vcenter-group+)
  (normal-paragraph)
  (push-nest)
  (setf mode (- +vmode+)
        prev-depth +ignore-depth+)
  (when (equiv +every-vbox-loc+)
    (begin-token-list (equiv +every-vbox-loc+) +token-every-vbox-text+)))

(defun math-vcenter-group (box)
  (let ((q (new-noad))
        (r (new-kernel nd:+sub-box+)))
    (setf (nd:node-subtype q) +vcenter-noad+
          (nd:noad-nucleus q) r
          (nd:kernel-list r) box)
    q))

(defun run-math-style ()
  (tail-append (new-style cur-chr)))

(defun run-non-script ()
  (tail-append (glue-node *zero-glue* +cond-math-glue+)))

(defun append-choices ()
  (tail-append (nd:new-node nd:+choice+ 0))
  (incf (tb:save-ptr eqtb))
  (tb:set-saved-record eqtb -1 +saved-choices+ 0 0)
  (push-math +math-choice-group+ +display-style+)
  (scan-left-brace))

(defun build-choices ()
  (let ((previous-style m-style))
    (unsave-math)
    (let ((p (fin-mlist nil))
          (part (tb:saved-value eqtb -1)))
      (case part
        (0 (setf (nd:choice-display cur-tail) p))
        (1 (setf (nd:choice-text cur-tail) p))
        (2 (setf (nd:choice-script cur-tail) p))
        (t (setf (nd:choice-script-script cur-tail) p)
           (decf (tb:save-ptr eqtb))
           (return-from build-choices)))
      (tb:set-saved-record eqtb -1 +saved-choices+ 0 (1+ part))
      (push-math +math-choice-group+ (+ previous-style 2))
      (scan-left-brace))))

(defun setup-math-style ()
  (tail-append (new-noad))
  (let ((q (new-kernel)))
    (setf (nd:noad-nucleus cur-tail) q)
    (scan-math-style q (mt:num-style m-style))))

(defun run-math-choice ()
  (if (eql cur-chr 0)
      (append-choices)
      (setup-math-style)))

(defun scripts-allowed-p (node)
  (<= nd:+noad+ (nd:node-id node) nd:+accent+))

(defun empty-noad ()
  (let ((p (new-noad)))
    (setf (nd:noad-nucleus p) (new-kernel nd:+sub-mlist+))
    p))

(defun sub-sup (no-script)
  (when (or (eq cur-tail cur-head) (not (scripts-allowed-p cur-tail)))
    (tail-append (empty-noad)))
  (cond
    ((or (= cur-cmd +sup-mark-cmd+) (eql cur-chr +sup-mark-cmd+))
     (when (nd:noad-sup cur-tail)
       (tail-append (empty-noad))
       (error-with "Double superscript"
                   "I treat `x^1^2' essentially like `x^1{}^2'."))
     (when no-script
       (setf (nd:noad-options cur-tail)
             (logior (nd:noad-options cur-tail) +noad-option-no-super-script+)))
     (let ((q (new-kernel)))
       (setf (nd:noad-sup cur-tail) q)
       (scan-math q (mt:sup-style m-style))))
    ((or (= cur-cmd +sub-mark-cmd+) (eql cur-chr +sub-mark-cmd+))
     (when (nd:noad-sub cur-tail)
       (tail-append (empty-noad))
       (error-with "Double subscript"
                   "I treat `x_1_2' essentially like `x_1{}_2'."))
     (when no-script
       (setf (nd:noad-options cur-tail)
             (logior (nd:noad-options cur-tail) +noad-option-no-sub-script+)))
     (let ((q (new-kernel)))
       (setf (nd:noad-sub cur-tail) q)
       (scan-math q (mt:sub-style m-style))))))

(defun math-fraction ()
  (let* ((c cur-chr)
         (kind (mod c +delimited-code+))
         (options 0))
    (cond
      (incompleat-noad
       (when (>= c +delimited-code+)
         (scan-delimiter nil :none)
         (scan-delimiter nil :none))
       (when (= kind +above-code+)
         (scan-normal-dimen))
       (error-with "Ambiguous; you need another { and }"
                   "I'm ignoring this fraction specification, since I don't"
                   "know whether a construction like `x \\over y \\over z'"
                   "means `{x \\over y} \\over z' or `x \\over {y \\over z}'."))
      (t
       (let ((fraction (nd:new-node nd:+fraction+ 0))
             (numerator (new-kernel nd:+sub-mlist+)))
         (when (nd:node-next cur-head)
           (setf (nd:node-prev (nd:node-next cur-head)) nil))
         (setf incompleat-noad fraction
               (nd:fraction-numerator fraction) numerator
               (nd:kernel-list numerator) (nd:node-next cur-head)
               (nd:node-next cur-head) nil
               cur-tail cur-head
               m-style (mt:cramped-style m-style))
         (when (= kind +skewed-code+)
           (setf (nd:fraction-middle fraction) (new-delimiter))
           (scan-delimiter (nd:fraction-middle fraction) :none))
         (when (>= c +delimited-code+)
           (setf (nd:fraction-left fraction) (new-delimiter)
                 (nd:fraction-right fraction) (new-delimiter))
           (scan-delimiter (nd:fraction-left fraction) :none)
           (scan-delimiter (nd:fraction-right fraction) :none))
         (cond
           ((= kind +above-code+)
            (loop
              (cond ((scan-keyword "exact")
                     (setf options (logior options +noad-option-exact+)))
                    ((scan-keyword "norule")
                     (setf options (logior options +noad-option-no-rule+)))
                    (t (return))))
            (setf (nd:noad-options fraction) options)
            (scan-normal-dimen)
            (setf (nd:fraction-thickness fraction) cur-val))
           ((= kind +over-code+)
            (setf (nd:fraction-thickness fraction) nd:+default-thickness+))
           ((= kind +atop-code+)
            (setf (nd:fraction-thickness fraction) 0))
           (t
            (loop
              (cond ((scan-keyword "exact")
                     (setf options (logior options +noad-option-exact+)))
                    ((scan-keyword "noaxis")
                     (setf options (logior options +noad-option-no-axis+)))
                    (t (return))))
            (setf (nd:noad-options fraction) options
                  (nd:fraction-thickness fraction) 0))))))))

(defun link-nodes (a b)
  (if b
      (nd:couple-nodes a b)
      (setf (nd:node-next a) nil)))

(defun fin-mlist (p)
  "The finished math list of the current level, which is popped. P is a fence that ends it."
  (let ((q nil)
        (fraction incompleat-noad))
    (cond
      (fraction
       (if (nd:fraction-denominator fraction)
           (nd:retype-node (nd:fraction-denominator fraction) nd:+sub-mlist+)
           (setf (nd:fraction-denominator fraction) (new-kernel nd:+sub-mlist+)))
       (let ((list (nd:node-next cur-head)))
         (when list (setf (nd:node-prev list) nil))
         (setf (nd:kernel-list (nd:fraction-denominator fraction)) list))
       (cond
         ((null p) (setf q fraction))
         (t
          (let ((numerator (nd:fraction-numerator fraction)))
            (setf q (nd:kernel-list numerator))
            (when (or (null q) (/= (nd:node-id q) nd:+fence+)
                      (/= (nd:node-subtype q) +left-noad-side+) (null delim-ptr))
              (confusion "right"))
            (let ((rest (nd:node-next delim-ptr)))
              (when rest (setf (nd:node-prev rest) nil))
              (setf (nd:kernel-list numerator) rest))
            (nd:couple-nodes delim-ptr fraction)
            (nd:couple-nodes fraction p)))))
      (t
       (link-nodes cur-tail p)
       (setf q (nd:node-next cur-head))
       (when q (setf (nd:node-prev q) nil))))
    (setf (nd:node-next cur-head) nil)
    (pop-nest)
    q))

(defun flatten-noad-p (noad)
  (let ((mode (int-par +math-flatten-mode-code+))
        (subtype (nd:node-subtype noad)))
    (cond ((= subtype +ord-noad+) (logbitp 0 mode))
          ((= subtype +bin-noad+) (logbitp 1 mode))
          ((= subtype +rel-noad+) (logbitp 2 mode))
          ((= subtype +punct-noad+) (logbitp 3 mode))
          ((= subtype +inner-noad+) (logbitp 4 mode))
          (t nil))))

(defun move-attributes (from to)
  (nd:assign-attributes to (nd:node-attr from))
  (nd:assign-attributes from nil))

(defun close-math-group ()
  (let ((old-style m-style))
    (unsave-math)
    (decf (tb:save-ptr eqtb))
    (let ((kernel (tb:saved-value eqtb 0)))
      (nd:retype-node kernel nd:+sub-mlist+)
      (let ((p (fin-mlist nil)))
        (setf (nd:kernel-list kernel) p)
        (when (and p (null (nd:node-next p)))
          (cond
            ((= (nd:node-id p) nd:+noad+)
             (when (and (null (nd:noad-sub p)) (null (nd:noad-sup p)) (nd:noad-nucleus p)
                        (flatten-noad-p p))
               (let ((nucleus (nd:noad-nucleus p)))
                 (nd:retype-node kernel (nd:node-id nucleus))
                 (cond ((= (nd:node-id nucleus) nd:+math-char+)
                        (setf (nd:kernel-fam kernel) (nd:kernel-fam nucleus)
                              (nd:kernel-char kernel) (nd:kernel-char nucleus)
                              (nd:kernel-list kernel) nil))
                       (t
                        (setf (nd:kernel-list kernel) (nd:kernel-list nucleus)
                              (nd:kernel-list nucleus) nil)))
                 (move-attributes nucleus kernel)
                 (nd:flush-node p))))
            ((= (nd:node-id p) nd:+accent+)
             (when (and (not (eq cur-tail cur-head))
                        (= (nd:node-id cur-tail) nd:+noad+)
                        (eq kernel (nd:noad-nucleus cur-tail))
                        (= (nd:node-subtype cur-tail) +ord-noad+))
               (let ((q cur-head)
                     (old cur-tail))
                 (loop until (eq (nd:node-next q) old)
                       do (setf q (nd:node-next q)))
                 (setf (nd:kernel-list kernel) nil)
                 (nd:couple-nodes q p)
                 (setf (nd:noad-nucleus old) nil
                       (nd:noad-sub old) nil
                       (nd:noad-sup old) nil
                       (nd:node-next old) nil)
                 (move-attributes old p)
                 (nd:flush-node old)
                 (setf cur-tail p))))))
        (let ((radical (nd:node-next kernel)))
          (when radical
            (let ((q (new-kernel)))
              (setf (nd:noad-nucleus radical) q
                    (nd:node-next kernel) nil)
              (scan-math q old-style))))))))

(defun math-left-right ()
  ;; LuaTeX freezes \right just after defining \Uvextensible, which leaves the location of
  ;; \Umiddle in cur_val: the \right that off_save inserts acts as \Umiddle.
  (let ((side (if (eql cur-cs +frozen-right+) (+ 10 +middle-noad-side+) cur-chr))
        (height 0) (depth 0) (options 0) (class -1))
    (when (> side 10)
      (decf side 10)
      (loop
        (cond ((scan-keyword "height") (scan-normal-dimen) (setf height cur-val))
              ((scan-keyword "depth") (scan-normal-dimen) (setf depth cur-val))
              ((scan-keyword "axis") (setf options (logior options +noad-option-axis+)))
              ((scan-keyword "noaxis") (setf options (logior options +noad-option-no-axis+)))
              ((scan-keyword "exact") (setf options (logior options +noad-option-exact+)))
              ((scan-keyword "class")
               (scan-int)
               (let ((type (class-noad-type cur-val)))
                 (when type (setf class type))))
              (t (return)))))
    (cond
      ((and (/= side +no-noad-side+) (/= side +left-noad-side+)
            (/= (cur-group) +math-left-group+))
       (cond ((= (cur-group) +math-shift-group+)
              (scan-delimiter nil :none)
              (if (= side +middle-noad-side+)
                  (error-with "Extra \\middle"
                              "I'm ignoring a \\middle that had no matching \\left.")
                  (error-with "Extra \\right"
                              "I'm ignoring a \\right that had no matching \\left.")))
             (t (off-save))))
      (t
       (let ((p (nd:new-node nd:+fence+ side))
             (q nil))
         (setf (nd:fence-delim p) (new-delimiter)
               (nd:noad-height p) height
               (nd:noad-depth p) depth
               (nd:noad-options p) options
               (nd:fence-class p) class
               (nd:noad-italic p) 0
               (nd:fence-same-size p) 0)
         (scan-delimiter (nd:fence-delim p) :none)
         (flet ((inner (list)
                  (tail-append (new-noad))
                  (setf (nd:node-subtype cur-tail) +inner-noad+)
                  (let ((r (new-kernel nd:+sub-mlist+)))
                    (setf (nd:noad-nucleus cur-tail) r
                          (nd:kernel-list r) list))))
           (when (= side +no-noad-side+)
             (inner p)
             (return-from math-left-right))
           (cond ((= side +left-noad-side+) (setf q p))
                 (t (setf q (fin-mlist p))
                    (unsave-math)))
           (cond ((/= side +right-noad-side+)
                  (push-math +math-left-group+ m-style)
                  (nd:couple-nodes cur-head q)
                  (setf cur-tail p
                        delim-ptr p))
                 (t (inner q)))))))))

;;; The end of a formula

(defun check-second-math-shift ()
  (get-x-token)
  (when (/= cur-cmd +math-shift-cmd+)
    (back-input)
    (error-with "Display math should end with $$"
                "The `$' that I just saw supposedly matches a previous `$$'."
                "So I shall assume that you typed `$$' both times.")))

(defun check-display-math-end ()
  (unless (eql cur-chr +cramped-display-style+)
    (error-with "Display math should end with \\Ustopdisplaymath"
                "I shall assume that you typed that.")))

(defun check-inline-math-end ()
  (unless (eql cur-chr +cramped-text-style+)
    (error-with "Inline math should end with \\Ustopmath"
                "I shall assume that you typed that.")))

(defun check-display-end ()
  (loop
    (cond ((= cur-cmd +math-shift-cmd+)
           (check-second-math-shift)
           (return))
          ((and (/= 0 (int-par +suppress-mathpar-error-code+)) (= cur-cmd +par-end-cmd+))
           (get-x-token))
          (t (check-display-math-end)
             (return)))))

(defun resume-after-display ()
  (unless (= (cur-group) +math-shift-group+)
    (confusion "display"))
  (unsave-math)
  (setf prev-graf (+ prev-graf 3))
  (push-nest)
  (setf mode +hmode+
        space-factor 1000)
  (tail-append (make-local-par-node +penalty-par-code+))
  (get-x-token)
  (unless (= cur-cmd +spacer-cmd+)
    (back-input))
  (when (= (nest-ptr) 1)
    (checked-page-filter "after_display")
    (build-page)))

(defun inject-display-skip (code)
  (when (> code 0)
    (case (int-par +math-display-skip-mode-code+)
      (2 (unless (glue-zero-p (glue-par code))
           (tail-append (param-glue code))))
      (3)
      (t (tail-append (param-glue code))))))

(defun equation-box (list &optional (size 0) (pack-mode :additional))
  (let ((box (with-pack-errors (pk:hpack (current-packer) list :size size :mode pack-mode))))
    (setf last-badness (pk:packer-last-badness packer)
          (nd:node-subtype box) +equation-list+)
    (unless (nd:node-attr box) (nd:build-attribute-list box))
    box))

(defun finish-displayed-math (l eqno-box p)
  (let* ((swap-dir (< (int-par +pre-display-direction-code+) 0))
         (math-ltr (= (int-par +math-direction-code+) 0))
         (eq-box nil)
         (adjust-tail nil) (pre-adjust-tail nil)
         (total-shrink nil)
         (eq-w 0) (eqno-w 0) (eqno-width 0) (eqno-w2 0)
         (line-w (dimen-par +display-width-code+))
         (line-s (dimen-par +display-indent-code+))
         (d 0) (g1 0) (g2 0))
    (when (and eqno-box swap-dir)
      (setf l (not l)))
    (current-packer)
    (setf (pk:packer-adjust-tail packer) adjust-head
          (pk:packer-pre-adjust-tail packer) pre-adjust-head)
    (unwind-protect
         (setf eq-box (equation-box p))
      (setf adjust-tail (pk:packer-adjust-tail packer)
            pre-adjust-tail (pk:packer-pre-adjust-tail packer)
            (pk:packer-adjust-tail packer) nil
            (pk:packer-pre-adjust-tail packer) nil))
    (setf p (nd:box-list eq-box)
          total-shrink (copy-seq (pk:packer-total-shrink packer))
          eq-w (nd:box-width eq-box))
    (when eqno-box
      (setf eqno-w (nd:box-width eqno-box)
            eqno-width eqno-w
            eqno-w2 (i32 (+ eqno-w (ar:round-xn-over-d (int-par +math-eqno-gap-step-code+)
                                                        (math-quad-style +text-style+) 1000)))
            (nd:node-subtype eqno-box) +equation-number-list+))
    (when (> (+ eq-w eqno-w2) line-w)
      (flet ((repack (size)
               (setf (nd:box-list eq-box) nil)
               (nd:flush-node eq-box)
               (setf eq-box (equation-box p size :exactly))))
        (cond ((and (/= eqno-w 0)
                    (or (<= (+ (- eq-w (aref total-shrink 0)) eqno-w2) line-w)
                        (/= (aref total-shrink 1) 0) (/= (aref total-shrink 2) 0)
                        (/= (aref total-shrink 3) 0) (/= (aref total-shrink 4) 0)))
               (repack (i32 (- line-w eqno-w2))))
              (t (setf eqno-w 0)
                 (when (> eq-w line-w)
                   (repack line-w)))))
      (setf eq-w (nd:box-width eq-box)))
    (setf d (ar:half (- line-w eq-w)))
    (when (and (> eqno-w 0) (< d (* 2 eqno-w)))
      (setf d (ar:half (- line-w eq-w eqno-w)))
      (when (and p (not (glyph-node-p p)) (= (nd:node-id p) nd:+glue+))
        (setf d 0)))
    (tail-append (nd:new-penalty (int-par +pre-display-penalty-code+) +before-display-penalty+))
    (cond ((if (<= (int-par +math-eq-dir-mode-code+) 0)
               (or (<= (+ d line-s) (dimen-par +pre-display-size-code+)) l)
               (or (<= (+ d line-s) (dimen-par +pre-display-size-code+))
                   (if dir-math-save (not l) l)))
           (setf g1 +above-display-skip-code+
                 g2 +below-display-skip-code+))
          (t (setf g1 +above-display-short-skip-code+
                   g2 +below-display-short-skip-code+)))
    (cond ((and eqno-box l (= eqno-w 0))
           (setf (nd:box-shift eqno-box) 0)
           (append-to-vlist eqno-box "equation_number")
           (tail-append (nd:new-penalty +inf-penalty+ +equation-number-penalty+)))
          (t (inject-display-skip g1)))
    (cond ((/= eqno-w 0)
           (let* ((r (nd:new-kern (i32 (- line-w eq-w eqno-w d))))
                  (wide (i32 (+ (nd:kern-width r) eqno-w)))
                  (s (nd:new-kern (if (eq (and l t) math-ltr) wide d))))
             (cond (l
                    (nd:couple-nodes eqno-box r)
                    (nd:couple-nodes r eq-box)
                    (nd:couple-nodes eq-box s)
                    (setf eq-box eqno-box))
                   (t
                    (nd:couple-nodes s eq-box)
                    (nd:couple-nodes eq-box r)
                    (nd:couple-nodes r eqno-box)
                    (setf eq-box s)))
             (setf eq-box (equation-box eq-box)
                   (nd:box-shift eq-box) line-s)))
          (t (setf (nd:box-shift eq-box) (i32 (+ line-s d)))))
    (append-to-vlist eq-box "equation")
    (when (and eqno-box (= eqno-w 0) (not l))
      (tail-append (nd:new-penalty +inf-penalty+ +equation-number-penalty+))
      (setf (nd:box-shift eqno-box) (i32 (- (+ line-s line-w) eqno-width)))
      (append-to-vlist eqno-box "equation_number")
      (setf g2 0))
    (unless (eq adjust-tail adjust-head)
      (append-list adjust-head adjust-tail))
    (unless (eq pre-adjust-tail pre-adjust-head)
      (append-list pre-adjust-head pre-adjust-tail))
    (tail-append (nd:new-penalty (int-par +post-display-penalty-code+) +after-display-penalty+))
    (inject-display-skip g2)
    (resume-after-display)))

(defun math-surround-node (subtype)
  (let ((node (nd:new-math (dimen-par +math-surround-code+) subtype))
        (skip (glue-par +math-skip-code+))
        (skip-mode (int-par +math-skip-mode-code+)))
    (flet ((use-skip ()
             (fill-spacing node skip)
             (setf (nd:math-surround node) 0)))
      (case skip-mode
        (0 (unless (glue-zero-p skip) (use-skip)))
        ((3 6) (use-skip))
        (1 (if (= subtype 0) (use-skip) (setf (nd:math-surround node) 0)))
        (2 (if (= subtype 1) (use-skip) (setf (nd:math-surround node) 0)))
        (5 (setf (nd:math-surround node) 0))))
    node))

(defun after-math ()
  (let* ((m mode)
         (p (fin-mlist nil))
         (a nil)
         (l nil))
    (when (and (= cur-cmd +math-shift-cs-cmd+)
               (or (eql cur-chr +text-style+) (eql cur-chr +display-style+)))
      (you-cant))
    (when (= mode (- m))
      (check-display-end)
      (let ((list (run-mlist-to-hlist p nil +text-style+)))
        (setf a (with-pack-errors (pk:hpack (current-packer) list)))
        (setf last-badness (pk:packer-last-badness packer))
        (unless (nd:node-attr a) (nd:build-attribute-list a)))
      (unsave-math)
      (decf (tb:save-ptr eqtb))
      (when (eql (tb:saved-value eqtb 0) 1)
        (setf l t))
      (setf m mode
            p (fin-mlist nil)))
    (cond
      ((< m 0)
       (when (= cur-cmd +math-shift-cs-cmd+)
         (check-inline-math-end))
       (tail-append (math-surround-node 0))
       (when dir-math-save
         (tail-append (new-dir (int-par +math-direction-code+))))
       (let ((list (run-mlist-to-hlist p (> mode 0) +text-style+)))
         (when list
           (nd:couple-nodes cur-tail list)
           (setf cur-tail (nd:tail-of-list list))))
       (when dir-math-save
         (tail-append (new-dir (int-par +math-direction-code+)))
         (setf (nd:node-subtype cur-tail) +cancel-dir+))
       (setf dir-math-save nil)
       (tail-append (math-surround-node 1))
       (setf space-factor 1000)
       (unsave-math))
      (t
       (when (null a)
         (if (= cur-cmd +math-shift-cmd+)
             (check-second-math-shift)
             (check-display-math-end)))
       (finish-displayed-math l a (run-mlist-to-hlist p nil +display-style+))))))

(defun finish-display-alignment (p q saved-prev-depth)
  (do-assignments)
  (check-display-end)
  (pop-nest)
  (tail-append (nd:new-penalty (int-par +pre-display-penalty-code+) +before-display-penalty+))
  (inject-display-skip +above-display-skip-code+)
  (when p
    (nd:couple-nodes cur-tail p)
    (setf cur-tail q))
  (tail-append (nd:new-penalty (int-par +post-display-penalty-code+) +after-display-penalty+))
  (inject-display-skip +below-display-skip-code+)
  (setf prev-depth saved-prev-depth)
  (resume-after-display))

(defun run-eq-no ()
  (when (privileged)
    (if (= (cur-group) +math-shift-group+)
        (start-eq-no)
        (off-save))))

(defun run-math-shift ()
  (if (= (cur-group) +math-shift-group+)
      (after-math)
      (off-save)))

(defun insert-dollar-sign-par-end ()
  (when (zerop (int-par +suppress-mathpar-error-code+))
    (insert-dollar-sign)))

(defun run-non-math-math ()
  (back-input)
  (new-graf t))

(defun print-math-style ()
  (print-int (if (= (abs mode) +mmode+) m-style -1)))

;;; The math functions of the node library

(defun lua-mlist-to-hlist (mlist penalties style)
  (and mlist
       (with-math-errors
         (mt:mlist-to-hlist (current-math-state) mlist style (and penalties t)))))

(defun lua-family-font (family size)
  (if (and (<= 0 family 255) (<= 0 size 2))
      (tb:family-font eqtb family size)
      0))

(defun lua-make-extensible (font char size overlap horizontal attributes)
  (with-math-errors
    (mt:make-extensible (current-math-state) font char size overlap horizontal attributes)))

;;; Main control comes here for every command that only math mode knows.

(defun math-command ()
  (let ((cmd cur-cmd))
    (cond
      ((= cmd +math-char-num-cmd+) (run-math-char-num))
      ((= cmd +math-given-cmd+) (run-math-given))
      ((= cmd +xmath-given-cmd+) (run-xmath-given))
      ((or (= cmd +letter-cmd+) (= cmd +other-char-cmd+) (= cmd +char-given-cmd+))
       (run-letter-mmode))
      ((= cmd +char-num-cmd+) (run-char-num-mmode))
      ((= cmd +delim-num-cmd+) (run-delim-num))
      ((= cmd +left-brace-cmd+) (math-left-brace))
      ((= cmd +eq-no-cmd+) (run-eq-no))
      ((= cmd +math-comp-cmd+) (math-math-comp))
      ((= cmd +limit-switch-cmd+) (math-limit-switch))
      ((= cmd +radical-cmd+) (math-radical))
      ((or (= cmd +accent-cmd+) (= cmd +math-accent-cmd+)) (math-ac))
      ((= cmd +vcenter-cmd+) (run-vcenter))
      ((= cmd +math-style-cmd+) (run-math-style))
      ((= cmd +non-script-cmd+) (run-non-script))
      ((= cmd +math-choice-cmd+) (run-math-choice))
      ((= cmd +above-cmd+) (math-fraction))
      ((or (= cmd +sub-mark-cmd+) (= cmd +sup-mark-cmd+) (= cmd +super-sub-script-cmd+))
       (sub-sup nil))
      ((= cmd +no-super-sub-script-cmd+) (sub-sup t))
      ((= cmd +left-right-cmd+) (math-left-right))
      ((or (= cmd +math-shift-cmd+) (= cmd +math-shift-cs-cmd+)) (run-math-shift))
      ((= cmd +ital-corr-cmd+) (append-italic-correction-mmode))
      (t (confusion "math command")))))
