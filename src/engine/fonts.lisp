;;; The font table (texfont.c, texdeffont.c, dofont.c). The fonts are texfonts of lisptex-fontlib;
;;; the engine gives the table eqtb, the callbacks, kpathsea and its error reports.

(in-package #:lisptex.engine)

(defclass engine-font-table (fl:font-table) ())

(defun initialize-fonts ()
  (setf font-table (make-instance 'engine-font-table)))

(defun font-text (string)
  "An engine string as lisptex-fontlib keeps names."
  (fl:decode-text (string-octets string)))

(defun font-text-octets (text)
  (fl:encode-text text))

(defun valid-font-p (f)
  (fl:valid-font-p font-table f))

(defun font-metrics (f)
  (or (fl:find-texfont font-table f) (fl:find-texfont font-table 0)))

(defun font-name-octets (f)
  (let ((name (fn:font-name (font-metrics f))))
    (if name (font-text-octets name) (string-octets ""))))

(defun font-name-of (f) (octets-string (font-name-octets f)))
(defun font-size-of (f) (fn:font-size (font-metrics f)))
(defun font-design-size-of (f) (fn:font-design-size (font-metrics f)))
(defun font-params-count (f) (1- (length (fn:font-params (font-metrics f)))))
(defun font-parameter (f n) (fn:font-param (font-metrics f) n))
(defun font-hyphen-char (f) (fn:texfont-hyphen-char (font-metrics f)))
(defun font-skew-char (f) (fn:texfont-skew-char (font-metrics f)))

(defun char-metric (f c)
  (let ((font (fl:find-texfont font-table f)))
    (and font (typep c 'fixnum) (fn:find-char font c))))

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
  (pr:char-warning printer (font-name-of f) c))

(defmethod host-print-font-selector ((host environment) font stream)
  (write-string (font-name-of font) stream)
  (when (/= (font-size-of font) (font-design-size-of font))
    (tb:tprint-text " at " stream)
    (write-string (ar:format-scaled (font-size-of font)) stream)
    (tb:tprint-text "pt" stream)))

;;; What lisptex-fontlib asks of its host.

(defmethod fl:current-font ((table engine-font-table))
  (equiv +cur-font-loc+))

(defmethod (setf fl:current-font) (id (table engine-font-table))
  (tb:assign eqtb +cur-font-loc+ +data-cmd+ id nil)
  id)

(defmethod fl:named-font ((table engine-font-table) name)
  (let ((cs (tb:lookup-cs eqtb (octets-string name))))
    (and cs (/= cs +undefined-control-sequence+) (= (eq-type cs) +set-font-cmd+) (equiv cs))))

(defmethod fl:default-hyphen-char ((table engine-font-table))
  (int-par +default-hyphen-char-code+))

(defmethod fl:default-skew-char ((table engine-font-table))
  (int-par +default-skew-char-code+))

(defmethod fl:dvi-output-p ((table engine-font-table))
  (<= (int-par +output-mode-code+) 0))

(defmethod fl:font-warning ((table engine-font-table) tag message)
  (cond ((string= tag "virtual font")
         (print-nlp)
         (normal-warning tag message)
         (print-ln))
        (t (normal-warning tag message))))

(defmethod fl:font-notice ((table engine-font-table) message)
  (print-nlp)
  (tprint message))

(defmethod fl:font-fatal-error ((table engine-font-table) tag message)
  (cond ((string= tag "overflow") (overflow message 0))
        ((string= tag "confusion") (confusion message))
        (t (normal-error tag message))))

(defmethod fl:report-oversized-font ((table engine-font-table))
  (error-with "Font scaled to 2048pt or higher" "I will ignore the scaling factor."))

(defmethod fl:report-unloadable-font ((table engine-font-table) name size)
  (report-unloadable-font +null-cs+ (octets-string (font-text-octets name)) size))

(defun find-font-file (name kind)
  "luatex_find_file for metric (:METRICS) and virtual font (:VIRTUAL) files."
  (let ((callback (if (eq kind :metrics) "find_font_file" "find_vf_file")))
    (cond ((callback-function-p callback)
           (multiple-value-bind (ok results) (run-callback callback (list (string-octets name)) "R")
             (and ok (first results) (octets-string (c-string-octets (first results))))))
          ((eq kind :metrics) (or (kpse-find name :ofm t) (kpse-find name :tfm t)))
          (t (or (kpse-find name :ovf nil) (kpse-find name :vf nil))))))

(defun file-octets (path)
  (handler-case
      (with-open-file (in (native-path path) :element-type 'octet)
        (let ((data (make-array (file-length in) :element-type 'octet)))
          (read-sequence data in)
          data))
    (file-error () nil)))

(defmethod fl:read-font-data ((table engine-font-table) kind name)
  (let ((path (find-font-file (octets-string (font-text-octets name)) kind))
        (callback (if (eq kind :metrics) "read_font_file" "read_vf_file")))
    (cond ((or (null path) (zerop (length path))) nil)
          ((callback-function-p callback)
           (multiple-value-bind (ok results) (run-callback callback (list (string-octets path)) "bSd")
             (and ok
                  (destructuring-bind (opened data size) results
                    (and opened (plusp size)
                         (coerce (subseq data 0 (min size (length data))) 'octets))))))
          (t (let ((data (file-octets path)))
               (when data (record-input path))
               (and data (plusp (length data)) data))))))

(defmethod fl:run-define-font-callback ((table engine-font-table) name size id)
  (case (callback-defined "define_font")
    (:function
     (multiple-value-bind (ok results)
         (run-callback "define_font" (list (font-text-octets name) size id) "*")
       (cond (ok (lua:lua-push-ref lua-state (first results))
                 (lua:lua-unref lua-state (first results))
                 t)
             (t nil))))
    (:disabled :disabled)
    (t :none)))

;;; \fontdimen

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
         (cond ((fn:texfont-used (font-metrics f)) (font-param-error f) nil)
               (t (fn:set-param-count (font-metrics f) n) t)))
        (t t)))

(defun set-font-dimen ()
  (scan-int)
  (let ((n cur-val))
    (scan-font-ident)
    (let ((f cur-val))
      (find-font-parameter n f)
      (scan-optional-equals)
      (scan-normal-dimen)
      (when (>= n 0)
        (fn:set-param (font-metrics f) n cur-val)))))

(defun get-font-dimen ()
  (scan-int)
  (let ((n cur-val))
    (scan-font-ident)
    (let ((f cur-val))
      (if (find-font-parameter n f)
          (font-parameter f n)
          0))))

;;; \hyphenchar, \skewchar, \lpcode, \rpcode, \efcode, \tagcode, \ignoreligaturesinfont

(defun set-font-code (f n c value)
  (let* ((font (font-metrics f))
         (char (and (typep c 'fixnum) (fn:find-char font c))))
    (case (prim-key +assign-font-int-cmd+ n)
      (:lpcode (when char (setf (fn:char-info-left-protrusion char) value)))
      (:rpcode (when char (setf (fn:char-info-right-protrusion char) value)))
      (:efcode (when char (setf (fn:char-info-expansion-factor char) value)))
      (:tagcode (fn:set-tag-code font c value)))))

(defun get-font-code (f n c)
  (case (prim-key +assign-font-int-cmd+ n)
    (:lpcode (pk:char-protrusion font-table f c :left))
    (:rpcode (pk:char-protrusion font-table f c :right))
    (:efcode (pk:char-expansion font-table f c))
    (:tagcode (fn:tag-code (font-metrics f) c))
    (t 0)))

(defun font-without-ligatures-p (f)
  "test_no_ligatures"
  (let ((font (font-metrics f)))
    (loop for c from (fn:font-bc font) to (fn:font-ec font)
          never (let ((char (fn:find-char font c)))
                  (and char (fn:metric-ligatures char))))))

(defun assign-font-int (n)
  (scan-font-ident)
  (let ((f cur-val))
    (case (prim-key +assign-font-int-cmd+ n)
      (:ignoreligaturesinfont (fn:remove-ligatures (font-metrics f)))
      (:hyphenchar
       (scan-optional-equals)
       (scan-int)
       (setf (fn:texfont-hyphen-char (font-metrics f)) cur-val))
      (:skewchar
       (scan-optional-equals)
       (scan-int)
       (setf (fn:texfont-skew-char (font-metrics f)) cur-val))
      (t (scan-char-num)
         (let ((c cur-val))
           (scan-optional-equals)
           (scan-int)
           (set-font-code f n c cur-val))))))

(defun scan-font-int (n)
  (scan-font-ident)
  (let ((f cur-val))
    (case (prim-key +assign-font-int-cmd+ n)
      (:hyphenchar (font-hyphen-char f))
      (:skewchar (font-skew-char f))
      (:ignoreligaturesinfont (if (font-without-ligatures-p f) 1 0))
      (t (scan-char-num)
         (get-font-code f n cur-val)))))

;;; \font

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


(defun report-unloadable-font (u name size)
  (when (zerop (int-par +suppress-fontnotfound-error-code+))
    (error-with (font-error-message u name size)
                "I wasn't able to read the size data for this font,"
                "so I will ignore the font specification."
                "[Wizards can fix TFM files using TFtoPL/PLtoTF.]"
                "You might try inserting a different font spec;"
                "e.g., type `I\\font<same font id>=<substitute font name>'.")))

(defun read-font-info (u name size)
  "The number of a new font NAME, or 0 after the error."
  (let ((f (fl:load-font font-table (font-text name) size)))
    (cond ((zerop f) (report-unloadable-font u name size) 0)
          ((valid-font-p f) f)
          (t 0))))

(defun name-font (u f text)
  "Make the control sequence U select font F, whose identifier is printed as TEXT."
  (setf (equiv u) f)
  (setf (eq-type (+ +font-id-base+ f)) (eq-type u)
        (eq-level (+ +font-id-base+ f)) (eq-level u)
        (equiv (+ +font-id-base+ f)) f)
  (setf (tb:cs-text eqtb (+ +font-id-base+ f)) text))

(defun scaled-text (s)
  "scaled_to_string of texdeffont.c, which rounds with octal 050000 instead of 50000."
  (with-output-to-string (out)
    (when (minusp s)
      (write-char #\- out)
      (setf s (- s)))
    (format out "~D." (truncate s 65536))
    (let ((rem (+ (* 10 (rem s 65536)) 5))
          (delta 10))
      (loop
        (when (> delta 65536)
          (incf rem (- #o100000 #o050000)))
        (write-char (code-char (+ #.(char-code #\0) (truncate rem 65536))) out)
        (setf rem (* 10 (rem rem 65536))
              delta (* delta 10))
        (when (<= rem delta) (return))))))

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
    (name-font u (read-font-info u name s)
               (cond ((> u +null-cs+) (tb:cs-text eqtb u))
                     ((= u +null-cs+) "")
                     (t "FONT")))))


;;; \copyfont, \letterspacefont, \expandglyphsinfont

(defun define-derived-font (globalp derive)
  "new_letterspaced_font and make_font_copy: DERIVE makes the new font from the number scanned."
  (get-r-token)
  (let* ((u cur-cs)
         (text (if (> u +null-cs+) (tb:cs-text eqtb u) "FONT")))
    (tb:assign eqtb u +set-font-cmd+ 0 globalp)
    (scan-optional-equals)
    (scan-font-ident)
    (name-font u (funcall derive cur-val) text)))

(defun copy-font (globalp)
  (define-derived-font globalp (lambda (k) (fl:copy-font font-table k))))

(defun letterspace-font (globalp)
  (define-derived-font
   globalp
   (lambda (k)
     (scan-int)
     (let ((amount (max -1000 (min 1000 cur-val))))
       (fl:letter-space font-table k amount :no-ligatures (scan-keyword "nolig"))))))

(defun read-expand-font ()
  (scan-font-ident)
  (let ((f cur-val))
    (when (zerop f)
      (normal-error "font expansion" "invalid font identifier"))
    (scan-optional-equals)
    (flet ((limited (high)
             (scan-int)
             (max 0 (min high cur-val))))
      (let* ((stretch (limited 1000))
             (shrink (limited 500))
             (step (limited 100))
             (font (font-metrics f)))
        (when (zerop step)
          (normal-error "font expansion" "invalid step"))
        (setf stretch (max 0 (- stretch (rem stretch step)))
              shrink (max 0 (- shrink (rem shrink step))))
        (when (and (zerop stretch) (zerop shrink))
          (normal-error "font expansion" "invalid limit(s)"))
        (when (scan-keyword "autoexpand")
          (normal-warning "font expansion" "autoexpand not supported")
          (get-x-token)
          (unless (= cur-cmd +spacer-cmd+)
            (back-input)))
        (cond ((/= (fn:texfont-step font) 0)
               (let ((old-stretch (fn:texfont-max-stretch font))
                     (old-shrink (fn:texfont-max-shrink font)))
                 (when (/= (fn:texfont-step font) step)
                   (normal-error "font expansion"
                                 "font has been expanded with different expansion step"))
                 (when (or (and (zerop old-stretch) (/= stretch 0))
                           (and (plusp old-stretch) (/= old-stretch stretch)))
                   (normal-error "font expansion"
                                 "font has been expanded with different stretch limit"))
                 (when (or (and (zerop old-shrink) (/= shrink 0))
                           (and (plusp old-shrink) (/= old-shrink shrink)))
                   (normal-error "font expansion"
                                 "font has been expanded with different shrink limit"))))
              (t
               (when (fn:texfont-used font)
                 (normal-warning "font expansion" "font should be expanded before its first use"))
               (fn:set-expand-limits font stretch shrink step)))))))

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

(defun touch-font (f)
  (when (valid-font-p f)
    (fl:mark-font-touched font-table f)))

;;; \leftmarginkern, \rightmarginkern

(defun margin-kern-of-box (n leftp)
  "The margin kern at the left or right end of the line in box N, or NIL."
  (let ((box (and (<= 0 n 65535) (box-reg n))))
    (unless (and box (= (nd:node-id box) nd:+hlist+))
      (normal-error "marginkern" "a non-empty hbox expected"))
    (flet ((glue-p (p) (and p (= (nd:node-id p) nd:+glue+)))
           (margin-p (p side)
             (and p (= (nd:node-id p) nd:+margin-kern+) (= (nd:node-subtype p) side))))
      (if leftp
          (let ((p (nd:box-list box)))
            (loop while (glue-p p) do (setf p (nd:node-next p)))
            (and (margin-p p 0) p))
          (let ((nodes '()))
            (nd:do-nodes (p (nd:box-list box)) (push p nodes))
            (loop while (glue-p (first nodes)) do (pop nodes))
            (let ((p (first nodes)))
              (when (and p (not (margin-p p 1)) (= (nd:node-id p) nd:+disc+)
                         (margin-p (second nodes) 1))
                (setf p (second nodes)))
              (and (margin-p p 1) p)))))))
