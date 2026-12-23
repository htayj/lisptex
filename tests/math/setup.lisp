(in-package :lisptex.math.tests)

;;; The fonts and parameters of plain TeX, here and in LuaTeX.

(defparameter *font-files*
  '((1 "cmr10" "tenrm" -1) (2 "cmr7" "sevenrm" -1) (3 "cmr5" "fiverm" -1)
    (4 "cmmi10" "teni" 127) (5 "cmmi7" "seveni" 127) (6 "cmmi5" "fivei" 127)
    (7 "cmsy10" "tensy" 48) (8 "cmsy7" "sevensy" 48) (9 "cmsy5" "fivesy" 48)
    (10 "cmex10" "tenex" -1))
  "Number, file, control sequence and \\skewchar.")

(defparameter *families*
  '((0 1 2 3) (1 4 5 6) (2 7 8 9) (3 10 10 10))
  "The text, script and scriptscript fonts of each family.")

(defparameter *integer-defaults*
  '(("delimiterfactor" . 901) ("binoppenalty" . 700) ("relpenalty" . 500)
    ("prebinoppenalty" . 10000) ("prerelpenalty" . 10000)
    ("mathitalicsmode" . 0) ("mathscriptsmode" . 0) ("mathnolimitsmode" . 0)
    ("mathdelimitersmode" . 0) ("mathrulesmode" . 0) ("mathrulesfam" . 0)
    ("mathrulethicknessmode" . 0) ("mathscriptboxmode" . 1) ("mathscriptcharmode" . 1)
    ("mathpenaltiesmode" . 0) ("mathdefaultsmode" . 0) ("noligs" . 0) ("nokerns" . 0)
    ("mathdirection" . 0)))

(defparameter *dimension-defaults*
  '(("delimitershortfall" . 327680) ("nulldelimiterspace" . 78643) ("scriptspace" . 32768)))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence octets s)
      octets)))

(defun tfm-path (name)
  (string-trim '(#\Newline)
               (uiop:run-program (list "kpsewhich" (format nil "~a.tfm" name)) :output :string)))

(defvar *tfm-fonts* nil)

(defun tfm-fonts ()
  (or *tfm-fonts*
      (setf *tfm-fonts*
            (loop for (number name) in *font-files*
                  collect (cons number
                                (fonts:load-tfm (read-octets (tfm-path name)) :name name))))))

(defun fresh-font-set ()
  "The fonts as a LuaTeX run starts with them. Building an extensible repairs a bad recipe in
the font, so the table fonts are made anew."
  (let ((set (make-instance 'font-set)))
    (loop for (number nil nil skew) in *font-files*
          do (add-font set number (cdr (assoc number (tfm-fonts))) :skew-char skew))
    (loop for (number skew description) in *table-fonts*
          do (add-font set number (table-font-object description) :skew-char skew))
    set))

(defvar *font-set* nil)

(defun test-fonts ()
  (or *font-set* (setf *font-set* (fresh-font-set))))

(defvar *last-character* (list 0 4 97)
  "The size, font and character LuaTeX looked at last, which it keeps from one formula to the
next: at first those of the formula in the setup.")

(defmacro with-fresh-fonts (&body body)
  `(let ((*font-set* (fresh-font-set))
         (*last-character* (list 0 4 97)))
     ,@body))

(defun start-new-run ()
  "Forget what a LuaTeX run keeps, when LuaTeX had to be started again."
  (setf *font-set* (fresh-font-set)
        *last-character* (list 0 4 97)))

(defun recall-last-character (state)
  (destructuring-bind (size font char) *last-character*
    (setf (lisptex.math::math-state-current-size state) size
          (lisptex.math::math-state-current-font state) font
          (lisptex.math::math-state-current-char state) char)))

(defun note-last-character (state)
  (setf *last-character*
        (list (lisptex.math::math-state-current-size state)
              (lisptex.math::math-state-current-font state)
              (lisptex.math::math-state-current-char state))))

(defun font-command (number)
  (cond ((zerop number) "nullfont")
        ((third (assoc number *font-files*)))
        (t (getf (third (assoc number *table-fonts*)) :name))))

(defun mu-spec (width &optional (stretch 0) (shrink 0) (stretch-order 0) (shrink-order 0))
  (let ((spec (new-spec)))
    (setf (spacing-width spec) width
          (spacing-stretch spec) stretch
          (spacing-shrink spec) shrink
          (spacing-stretch-order spec) stretch-order
          (spacing-shrink-order spec) shrink-order)
    spec))

(defun set-integer (state name value)
  (macrolet ((dispatch (&rest pairs)
               `(cond ,@(loop for (lua accessor) on pairs by #'cddr
                              collect `((string= name ,lua) (setf (,accessor state) value)))
                      (t (error "No parameter ~a." name)))))
    (dispatch "delimiterfactor" math-state-delimiter-factor
              "binoppenalty" math-state-bin-op-penalty
              "relpenalty" math-state-rel-penalty
              "prebinoppenalty" math-state-pre-bin-op-penalty
              "prerelpenalty" math-state-pre-rel-penalty
              "mathitalicsmode" math-state-italics-mode
              "mathscriptsmode" math-state-scripts-mode
              "mathnolimitsmode" math-state-nolimits-mode
              "mathdelimitersmode" math-state-delimiters-mode
              "mathrulesmode" math-state-rules-mode
              "mathrulesfam" math-state-rules-fam
              "mathrulethicknessmode" math-state-rule-thickness-mode
              "mathscriptboxmode" math-state-script-box-mode
              "mathscriptcharmode" math-state-script-char-mode
              "mathpenaltiesmode" math-state-penalties-mode
              "mathdefaultsmode" math-state-defaults-mode
              "noligs" math-state-disable-lig
              "nokerns" math-state-disable-kern
              "mathdirection" math-state-direction
              "mathsurround" math-state-surround
              "mathsurroundmode" math-state-surround-mode
              "delimitershortfall" math-state-delimiter-shortfall
              "nulldelimiterspace" math-state-null-delimiter-space
              "scriptspace" math-state-script-space)))

(defun plain-state (&key (fonts (test-fonts)) (families *families*))
  "A state set up as the preamble sets up LuaTeX."
  (let* ((packer (pack:make-packer :fonts fonts))
         (state (make-math-state packer
                                 :thin-mu-skip (mu-spec (* 3 65536))
                                 :med-mu-skip (mu-spec (* 4 65536) (* 2 65536) (* 4 65536))
                                 :thick-mu-skip (mu-spec (* 5 65536) (* 5 65536)))))
    (loop for (name . value) in (append *integer-defaults* *dimension-defaults*)
          do (set-integer state name value))
    (loop for (family . fonts) in families
          do (loop for font in fonts
                   for size from 0
                   do (setf (family-font state family size) font)))
    (finalize-math-parameters state)
    state))

(defun release-state (state)
  (flush-node (math-state-thin-mu-skip state))
  (flush-node (math-state-med-mu-skip state))
  (flush-node (math-state-thick-mu-skip state)))

(defparameter *size-commands* #("textfont" "scriptfont" "scriptscriptfont"))

(defun plain-setup ()
  "TeX source that defines the fonts, families and parameters."
  (with-output-to-string (s)
    (format s "\\catcode`\\$=3 \\catcode`\\^=7 \\catcode`\\_=8 \\catcode`\\&=4~%")
    (loop for (nil name identifier skew) in *font-files*
          do (format s "\\font\\~a=~a \\skewchar\\~a=~d~%" identifier name identifier skew))
    (loop for (family . fonts) in *families*
          do (loop for font in fonts
                   for size from 0
                   do (format s "\\~a~d=\\~a " (svref *size-commands* size) family
                              (third (assoc font *font-files*))))
             (terpri s))
    (format s "\\directlua{dofile('fonts.lua')}~%")
    (loop for (nil skew description) in *table-fonts*
          do (format s "\\skewchar\\~a=~d " (getf description :name) skew))
    (terpri s)
    (format s "\\thinmuskip=3mu \\medmuskip=4mu plus 2mu minus 4mu \\thickmuskip=5mu plus 5mu~%")
    (loop for (name . value) in *integer-defaults* do (format s "\\~a=~d " name value))
    (loop for (name . value) in *dimension-defaults* do (format s "\\~a=~dsp " name value))
    (format s "~%\\setbox0\\hbox{$\\Umathchar\"0\"1\"61 $}~%")))
