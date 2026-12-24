(in-package #:lisptex.engine)

;;; The font table (texfont.c, texdeffont.c, dofont.c). Metrics are LISPTEX.FONTS fonts; the
;;; engine adds what TeX can change after loading.

(defstruct (efont (:conc-name ef-))
  (font nil :type fn:font)
  (name "" :type string)
  (hyphen-char 45)
  (skew-char -1)
  (used nil)
  (left-protrusions nil)
  (right-protrusions nil)
  (expansions nil))

(defclass engine-font-table (pk:font-table) ())

(defun initialize-fonts ()
  (setf (fill-pointer fonts) 0
        font-table (make-instance 'engine-font-table))
  (add-font-entry (fn:make-font :name "nullfont") "nullfont"))

(defun add-font-entry (font name)
  (let ((id (fill-pointer fonts)))
    (vector-push-extend (make-efont :font font :name name) fonts)
    (pk:add-font font-table id font)
    id))

(defun valid-font-p (f)
  (and (integerp f) (<= 0 f) (< f (fill-pointer fonts))))

(defun font-entry (f)
  (aref fonts (if (valid-font-p f) f 0)))

(defun font-metrics (f)
  (ef-font (font-entry f)))

(defun font-name-of (f) (ef-name (font-entry f)))
(defun font-size-of (f) (fn:font-size (font-metrics f)))
(defun font-design-size-of (f) (fn:font-design-size (font-metrics f)))
(defun font-params-count (f) (1- (length (fn:font-params (font-metrics f)))))
(defun font-parameter (f n) (fn:font-param (font-metrics f) n))

(defun set-font-params-count (f n)
  (let* ((font (font-metrics f))
         (old (fn:font-params font)))
    (when (/= (1+ n) (length old))
      (let ((new (make-array (1+ n) :initial-element 0)))
        (replace new old)
        (setf (fn:font-params font) new)))))

(defun set-font-parameter (f n value)
  (let ((font (font-metrics f)))
    (when (< 0 n (length (fn:font-params font)))
      (setf (svref (fn:font-params font) n) value))))

(defun char-metric (f c)
  (and (valid-font-p f) (fn:find-char (font-metrics f) c)))

(defun char-exists-p (f c)
  (and (char-metric f c) t))

(defun char-width (f c) (let ((m (char-metric f c))) (if m (fn:metric-width m) 0)))
(defun char-height (f c) (let ((m (char-metric f c))) (if m (fn:metric-height m) 0)))
(defun char-depth (f c) (let ((m (char-metric f c))) (if m (fn:metric-depth m) 0)))
(defun char-italic (f c) (let ((m (char-metric f c))) (if m (fn:metric-italic m) 0)))

(defun cur-font ()
  (equiv +cur-font-loc+))

(defun font-id-text (f)
  (tb:cs-text eqtb (+ +font-id-base+ f)))

(defmethod nd:describe-font ((p node-printer) font)
  (and (valid-font-p font)
       (let ((text (font-id-text font)))
         (values (font-name-of font)
                 (and text (plusp (length text)) text)
                 (font-size-of font)
                 (font-design-size-of font)))))

(defmethod pk:note-lost-char ((table engine-font-table) font char)
  (char-warning font char))

(defun char-warning (f c)
  (pr:char-warning printer (font-name-of f) c)
  (let ((level (int-par +tracing-lost-chars-code+)))
    (when (or (= level 3) (> level 4))
      (tex-error))))

(defmethod host-print-font-selector ((host environment) font stream)
  (write-string (font-name-of font) stream)
  (when (/= (font-size-of font) (font-design-size-of font))
    (tb:tprint-text " at " stream)
    (write-string (ar:format-scaled (font-size-of font)) stream)
    (tb:tprint-text "pt" stream)))

(defun font-param-error (f)
  (print-err "Font ")
  (print-esc (or (font-id-text f) ""))
  (tprint " has only ")
  (print-int (font-params-count f))
  (tprint " fontdimen parameters")
  (help "To increase the number of font parameters, you must"
        "use \\fontdimen immediately after the \\font is loaded.")
  (tex-error))

(defun find-font-parameter (n f)
  "The checks get_font_dimen and set_font_dimen share. True if parameter N of font F exists."
  (cond ((<= n 0) (font-param-error f) nil)
        ((> n (font-params-count f))
         (cond ((ef-used (font-entry f)) (font-param-error f) nil)
               (t (set-font-params-count f n) t)))
        (t t)))

(defun set-font-dimen ()
  (scan-int)
  (let ((n cur-val))
    (scan-font-ident)
    (let ((f cur-val))
      (find-font-parameter n f)
      (scan-optional-equals)
      (scan-normal-dimen)
      (when (> n (font-params-count f))
        (set-font-params-count f n))
      (set-font-parameter f n cur-val))))

(defun get-font-dimen ()
  (scan-int)
  (let ((n cur-val))
    (scan-font-ident)
    (let ((f cur-val))
      (if (find-font-parameter n f)
          (font-parameter f n)
          0))))

;;; \font

(defun find-font-file (name)
  (or (kpse-find name :ofm t)
      (kpse-find name :tfm t)))

(defun read-tfm-font (name size)
  "A font of the TFM file NAME at SIZE, or NIL if there is none or it is bad."
  (let ((path (find-font-file name)))
    (and path
         (let ((octets (handler-case
                           (with-open-file (in (native-path path) :element-type 'octet)
                             (let ((data (make-array (file-length in) :element-type 'octet)))
                               (read-sequence data in)
                               (record-input path)
                               data))
                         (file-error () nil))))
           (and octets
                (handler-case
                    (handler-bind ((warning #'muffle-warning))
                      (fn:load-tfm octets :name name :size size))
                  (fn:font-error () nil)))))))

(defun c-double-text (value)
  "printf's %g of VALUE."
  (if (zerop value)
      "0"
      (let ((exponent (floor (log (abs value) 10))))
        (flet ((trim (text)
                 (if (find #\. text)
                     (string-right-trim "." (string-right-trim "0" text))
                     text)))
          (if (or (< exponent -4) (>= exponent 6))
              (format nil "~Ae~:[+~;-~]~2,'0D"
                      (trim (format nil "~,5F" (/ value (expt 10d0 exponent))))
                      (minusp exponent) (abs exponent))
              (trim (format nil "~,vF" (max 0 (- 5 exponent)) value)))))))

(defun font-error-message (u name size)
  (format nil "Font \\~A=~A~A not loadable: metric data not found or bad"
          (or (tb:cs-text eqtb u) "")
          name
          (cond ((>= size 0) (format nil " at ~Apt" (c-double-text (/ size 65536d0))))
                ((/= size -1000) (format nil " scaled ~D" (- size)))
                (t ""))))

(defun read-font-info (u name size)
  "The number of a new font read from NAME's metric file, or 0 after the error."
  (let ((font (read-tfm-font name size)))
    (cond (font
           (let ((f (add-font-entry font name)))
             (setf (ef-hyphen-char (font-entry f)) (int-par +default-hyphen-char-code+)
                   (ef-skew-char (font-entry f)) (int-par +default-skew-char-code+))
             f))
          (t
           (when (zerop (int-par +suppress-fontnotfound-error-code+))
             (error-with (font-error-message u name size)
                         "I wasn't able to read the size data for this font,"
                         "so I will ignore the font specification."
                         "[Wizards can fix TFM files using TFtoPL/PLtoTF.]"
                         "You might try inserting a different font spec;"
                         "e.g., type `I\\font<same font id>=<substitute font name>'."))
           0))))

(defun scaled-text (s)
  (ar:format-scaled s))

(defun define-font (globalp)
  "tex_def_font"
  (unless job-name (open-log-file))
  (get-r-token)
  (let ((u cur-cs)
        (s -1000)
        (name ""))
    (tb:assign eqtb u +set-font-cmd+ 0 globalp)
    (scan-optional-equals)
    (loop do (get-x-token)
          while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
    (cond ((/= cur-cmd +left-brace-cmd+)
           (back-input)
           (scan-file-name)
           (setf name (concatenate 'string cur-area cur-name cur-ext)))
          (t
           (back-input)
           (let ((save-status scanner-status)
                 (save-warning warning-index)
                 (save-def-ref def-ref))
             (let ((tokens (scan-toks nil t)))
               (setf name (octets-string (tokens-to-octets tokens))))
             (setf scanner-status save-status
                   warning-index save-warning
                   def-ref save-def-ref))))
    (setf name-in-progress t)
    (cond ((scan-keyword "at")
           (scan-normal-dimen)
           (setf s cur-val)
           (when (or (<= s 0) (>= s #o1000000000))
             (error-with (format nil "Improper `at' size (~Apt), replaced by 10pt"
                                 (scaled-text s))
                         "I can only handle fonts at positive sizes that are"
                         "less than 2048pt, so I've changed what you said to 10pt.")
             (setf s (* 10 65536))))
          ((scan-keyword "scaled")
           (scan-int)
           (setf s (- cur-val))
           (when (or (<= cur-val 0) (> cur-val 32768))
             (error-with (format nil "Illegal magnification has been changed to 1000 (~D)"
                                 cur-val)
                         "The magnification ratio must be between 1 and 32768.")
             (setf s -1000))))
    (setf name-in-progress nil)
    (let ((f (read-font-info u name s)))
      (setf (equiv u) f)
      (setf (eq-type (+ +font-id-base+ f)) (eq-type u)
            (eq-level (+ +font-id-base+ f)) (eq-level u)
            (equiv (+ +font-id-base+ f)) f)
      (setf (tb:cs-text eqtb (+ +font-id-base+ f))
            (cond ((> u +null-cs+) (tb:cs-text eqtb u))
                  ((= u +null-cs+) "")
                  (t "FONT"))))))

;;; Characters

(defun cur-lang-data ()
  (nd:pack-language-data (int-par +uc-hyph-code+) (int-par +cur-lang-code+)
                         (int-par +left-hyphen-min-code+) (int-par +right-hyphen-min-code+)))

(defun new-char (f c)
  (nd:new-character f c (cur-lang-data)))

(defun new-glyph (f c)
  "A glyph of font F if it has the character C; the null font has every character."
  (and (or (eql f 0) (char-exists-p f c))
       (nd:new-glyph f c)))
