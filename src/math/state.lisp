(in-package :lisptex.math)

(define-condition math-error (warning)
  ((message :initarg :message :reader math-error-message)
   (help :initarg :help :initform '() :reader math-error-help))
  (:report (lambda (c s) (write-string (math-error-message c) s)))
  (:documentation "An error LuaTeX reports with tex_error and then recovers from."))

(define-condition math-fatal-error (error)
  ((message :initarg :message :reader math-error-message))
  (:report (lambda (c s) (write-string (math-error-message c) s)))
  (:documentation "A confusion or a formatted_error of LuaTeX, which stop the run."))

(defun fatal (control &rest arguments)
  (error 'math-fatal-error :message (apply #'format nil control arguments)))

(defun confusion (where)
  (fatal "This can't happen (~a)" where))

(defun signal-math-error (message help)
  (warn 'math-error :message message :help help))

(defun initex-letter-p (char)
  (or (<= 65 char 90) (<= 97 char 122)))

(defstruct (math-state (:constructor %make-math-state))
  "The equivalents mlist.c reads: math parameters by style, family fonts, integer and dimension
parameters, and its global variables. The owner of the equivalents table keeps it up to date."
  (packer nil :type pack:packer)
  (parameters (make-array (list +parameter-count+ 8) :initial-element +undefined-math-parameter+)
   :type (simple-array t (* 8)))
  (families (make-array (list 256 3) :element-type 'halfword :initial-element 0)
   :type (simple-array halfword (256 3)))
  (thin-mu-skip nil :type (or null node))
  (med-mu-skip nil :type (or null node))
  (thick-mu-skip nil :type (or null node))
  (delimiter-factor 0 :type halfword)
  (delimiter-shortfall 0 :type halfword)
  (null-delimiter-space 0 :type halfword)
  (script-space 0 :type halfword)
  (direction 0 :type halfword)
  (bin-op-penalty 0 :type halfword)
  (rel-penalty 0 :type halfword)
  (pre-bin-op-penalty 0 :type halfword)
  (pre-rel-penalty 0 :type halfword)
  (italics-mode 0 :type halfword)
  (scripts-mode 0 :type halfword)
  (nolimits-mode 0 :type halfword)
  (delimiters-mode 0 :type halfword)
  (rules-mode 0 :type halfword)
  (rules-fam 0 :type halfword)
  (rule-thickness-mode 0 :type halfword)
  (script-box-mode 1 :type halfword)
  (script-char-mode 1 :type halfword)
  (penalties-mode 0 :type halfword)
  (defaults-mode 0 :type halfword)
  (flatten-mode 1 :type halfword)
  (old-math 0 :type halfword)
  (disable-lig 0 :type halfword)
  (disable-kern 0 :type halfword)
  (surround 0 :type halfword)
  (surround-mode 0 :type halfword)
  (surround-skip nil :type (or null node))
  (error-hook #'signal-math-error :type function)
  (char-warning nil :type (or null function))
  (letter-p #'initex-letter-p :type function)
  (make-extensible-hook nil :type (or null function))
  (mlist-to-hlist-hook nil :type (or null function (eql :disabled)))
  (current-size 0 :type (integer 0 2))
  (current-font 0 :type halfword)
  (current-char 0 :type halfword)
  (same-sizes (make-hash-table :test 'eq) :type hash-table))

(defun make-math-state (packer &rest settings)
  "A state with LuaTeX's initial math spacing and no fonts. SETTINGS are slot initargs."
  (let ((state (apply #'%make-math-state :packer packer settings)))
    (initialize-math-spacing state)
    state))

(defun math-state-fonts (state)
  (pack:packer-fonts (math-state-packer state)))

(defun math-error (state control &rest arguments)
  (funcall (math-state-error-hook state) (apply #'format nil control arguments) '()))

(defun math-error-with-help (state help control &rest arguments)
  (funcall (math-state-error-hook state) (apply #'format nil control arguments) help))

;;; Parameters

(declaim (inline get-math-parameter))
(defun get-math-parameter (state code style)
  (aref (math-state-parameters state) code style))

(defun math-parameter (state parameter style)
  "The value of a \\Umath parameter: an integer, +UNDEFINED-MATH-PARAMETER+, or for the spacing
parameters 0, a code of \\thinmuskip (16), \\medmuskip (17) or \\thickmuskip (18), or a glue
specification node."
  (get-math-parameter state (math-parameter-code parameter) style))

(defun (setf math-parameter) (value state parameter style)
  (setf (aref (math-state-parameters state) (math-parameter-code parameter) style) value))

(defmacro parameter (state key style)
  `(get-math-parameter ,state ,(parameter-code key) ,style))

(defmacro define-parameter (state key style value)
  `(setf (aref (math-state-parameters ,state) ,(parameter-code key) ,style) ,value))

(defparameter *parameter-help*
  '("Sorry, but I can't typeset math unless various parameters have"
    "been set. This is normally done by loading special math fonts"
    "into the math family slots. Your font set is lacking at least"
    "the parameter mentioned earlier."))

(defun parameter-error (state name style)
  (math-error-with-help state *parameter-help*
                        "Math error: parameter \\Umath~a\\~astyle is not set"
                        name (style-name style)))

(defun parameter-or-error (state code name style)
  (let ((value (get-math-parameter state code style)))
    (cond ((eql value +undefined-math-parameter+)
           (parameter-error state name style)
           0)
          (t value))))

(defmacro required (state key style)
  "get_math_param_or_error, whose message names the parameter by its C identifier."
  `(parameter-or-error ,state ,(parameter-code key)
                       ,(substitute #\_ #\- (string-downcase key)) ,style))

(defmacro optional (state key style)
  `(let ((value (parameter ,state ,key ,style)))
     (if (eql value +undefined-math-parameter+) 0 value)))

(defun math-quad-style (state style)
  (let ((value (parameter state :quad style)))
    (cond ((eql value +undefined-math-parameter+)
           (parameter-error state "quad" style)
           0)
          (t value))))

(defun math-quad-size (state size)
  (parameter state :quad (size-style size)))

(defun math-axis-size (state size)
  (let* ((style (size-style size))
         (value (parameter state :axis style)))
    (cond ((eql value +undefined-math-parameter+)
           (parameter-error state "axis" style)
           0)
          (t value))))

;;; Fonts by number

(declaim (inline family-font))
(defun family-font (state family size)
  "fam_fnt. A family outside 0..255 reads as the null font."
  (if (<= 0 family 255)
      (aref (math-state-families state) family size)
      0))

(declaim (inline font-object))
(defun font-object (state font)
  (and (/= font 0) (find-font (math-state-fonts state) font)))

(defmacro define-font-reader (name (&rest arguments) default &body body)
  "A function of a state, a font number and ARGUMENTS, with OBJECT bound to the font in BODY."
  `(defun ,name (state font ,@arguments)
     (let ((object (font-object state font)))
       (if object
           (progn ,@body)
           (progn ,@(loop for argument in arguments collect `(progn ,argument))
                  ,default)))))

(define-font-reader char-exists-p (char) nil (char-present-p object char))
(define-font-reader char-width (char) 0 (values (char-metrics object char)))
(define-font-reader char-height (char) 0 (nth-value 1 (char-metrics object char)))
(define-font-reader char-depth (char) 0 (nth-value 2 (char-metrics object char)))
(define-font-reader char-italic (char) 0 (nth-value 3 (char-metrics object char)))
(define-font-reader char-vert-italic (char) 0 (char-vertical-italic object char))
(define-font-reader char-accent-point (char) 0 (char-top-accent object char))
(define-font-reader tag-of (char) 0 (char-tag object char))
(define-font-reader successor-of (char) 0 (char-successor object char))
(define-font-reader variants-of (char horizontal) nil (char-variants object char horizontal))
(define-font-reader has-kern-p (char) nil (char-has-kerns-p object char))
(define-font-reader has-lig-p (char) nil (char-has-ligatures-p object char))
(define-font-reader kern-between (left right) 0 (char-kern object left right))
(define-font-reader ligature-between (left right) nil (char-ligature object left right))
(define-font-reader math-kerns-of (char corner) nil (char-math-kerns object char corner))
(define-font-reader font-param (n) 0 (font-parameter object n))
(define-font-reader font-param-count () 7 (font-parameter-count object))
(define-font-reader math-constant-count () 0 (font-math-constant-count object))
(define-font-reader old-math-font-p () nil (font-old-math-p object))
(define-font-reader font-size-of () 0 (font-at-size object))

(defun height-plus-depth (state font char)
  (i+ (char-height state font char) (char-depth state font char)))

(defun math-constant (state font code)
  "font_MATH_par: the value, or +UNDEFINED-MATH-PARAMETER+."
  (let ((object (font-object state font)))
    (or (and object (font-math-constant object code)) +undefined-math-parameter+)))

(defun new-math-font-p (state font)
  "is_new_mathfont"
  (and (plusp (math-constant-count state font)) (zerop (math-state-old-math state))))

(defun old-math-font-with-p (state font count)
  "is_old_mathfont"
  (and (zerop (math-constant-count state font)) (>= (font-param-count state font) count)))

(defun do-new-math-p (state font)
  (and (plusp (math-constant-count state font))
       (not (old-math-font-p state font))
       (zerop (math-state-old-math state))))

(defun do-new-math-but-not-p (state font)
  (and (<= (math-state-italics-mode state) 1) (do-new-math-p state font)))

(defun x-height (state font) (font-param state font 5))
(defun font-space (state font) (font-param state font 2))

(defun skew-char (state font)
  (font-skew-char (math-state-fonts state) font))

(defun delimiter-mode-p (state bit)
  (= (logand (math-state-delimiters-mode state) bit) bit))
