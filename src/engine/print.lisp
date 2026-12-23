(in-package #:lisptex.engine)

;;; The engine prints through lisptex.print; these are its functions applied to the engine's
;;; printer, under the names the LuaTeX sources use.

(defmacro define-printer-functions (&rest specifications)
  `(progn
     ,@(loop for (name . parameters) in specifications
             collect `(defun ,name ,parameters
                        (,(find-symbol (symbol-name name) '#:lisptex.print) printer ,@parameters)))))

(define-printer-functions
  (update-terminal) (print-ln) (print-char byte) (print-code code) (tprint text)
  (print-nlp) (tprint-nl text) (print-nl text) (print-esc text) (tprint-esc text)
  (print-int n) (print-hex n) (print-two n) (print-roman-int n) (print-scaled scaled)
  (print-file-name name) (set-trick-count) (begin-diagnostic) (end-diagnostic blank-line)
  (print-cs cs) (sprint-cs cs) (print-err text) (int-error n) (fixup-selector)
  (normalize-selector) (succumb) (fatal-error message) (overflow what size)
  (normal-error tag message) (normal-warning tag message) (prompt-input prompt) (term-input)
  (show-context) (jump-out))

(defun confusion (place)
  (pr:confusion printer place))

(defun print-octets (octets)
  (pr:print-octets printer octets))

(defun print-str (string)
  (pr:print-octets printer (string-octets string)))

(defun print-glue (amount order unit)
  (pr:print-glue printer amount (svref #(:normal :fi :fil :fill :filll) order) unit))

(defun print-spec (glue unit)
  (pr:print-spec printer (glue-width glue)
                 (glue-stretch glue) (svref #(:normal :fi :fil :fill :filll) (glue-stretch-order glue))
                 (glue-shrink glue) (svref #(:normal :fi :fil :fill :filll) (glue-shrink-order glue))
                 unit))

(defun cs-name-string (cs)
  (tb:cs-text eqtb cs))

(defun cat-code-of (code)
  (tk:catcode (tk:env-catcodes env) (int-par +cat-code-table-code+) code))

(defun print-cmd-chr (cmd chr)
  (cond ((and (= cmd +assign-toks-cmd+) (integerp chr)
              (<= +backend-toks-base+ chr +backend-toks-last+))
         (tprint "[internal backend tokenlist]"))
        ((and (>= cmd +call-cmd+) (<= cmd +long-outer-call-cmd+))
         (let ((protected (and (macro-p chr) (macro-protected chr)))
               (bits (- cmd +call-cmd+)))
           (when protected (tprint-esc "protected"))
           (when (logbitp 0 bits) (tprint-esc "long"))
           (when (logbitp 1 bits) (tprint-esc "outer"))
           (when (or protected (plusp bits)) (print-char 32))
           (tprint "macro")))
        ((= cmd +letter-cmd+) (tprint "the letter ") (print-code chr))
        ((= cmd +other-char-cmd+) (tprint "the character ") (print-code chr))
        ((= cmd +spacer-cmd+) (tprint "blank space ") (print-code chr))
        ((= cmd +left-brace-cmd+) (tprint "begin-group character ") (print-code chr))
        ((= cmd +right-brace-cmd+) (tprint "end-group character ") (print-code chr))
        ((= cmd +math-shift-cmd+) (tprint "math shift character ") (print-code chr))
        ((= cmd +sup-mark-cmd+) (tprint "superscript character ") (print-code chr))
        ((= cmd +sub-mark-cmd+) (tprint "subscript character ") (print-code chr))
        ((and (= cmd +mac-param-cmd+) (/= chr +special-char+))
         (tprint "macro parameter character ") (print-code chr))
        ((and (= cmd +tab-mark-cmd+) (< chr +special-char+))
         (tprint "alignment tab character ") (print-code chr))
        ((= cmd +undefined-cs-cmd+) (tprint "undefined"))
        (t (print-str (with-output-to-string (stream)
                        (cm:print-cmd-chr eqtb cmd (if (integerp chr) chr 0) stream))))))

(defun show-token-list (tokens start end &key (limit 10000000) mark)
  (pr:show-token-list printer tokens :start start :end end :mark mark
                                     :limit (if (minusp limit) #x3FFFFFFF limit)
                                     :double-parameters (zerop is-in-csname)))

(defun token-show (object)
  "token_show: the whole text of a macro or token list."
  (cond ((null object))
        ((macro-p object)
         (show-token-list (macro-tokens object) 0 (length (macro-tokens object))))
        (t (show-token-list object 0 (length object)))))

(defmacro with-new-string (() &body body)
  "Run BODY printing into a fresh byte buffer and return its octets."
  `(pr:with-new-string (printer) ,@body))

(defun tokens-to-octets (tokens &optional (start 0) (end (length tokens)))
  (with-new-string ()
    (show-token-list tokens start end)))

(defun print-meaning ()
  (print-cmd-chr cur-cmd cur-chr)
  (when (>= cur-cmd +call-cmd+)
    (print-char 58)
    (print-ln)
    (token-show cur-chr)))

(defun print-if-line (line)
  (when (/= line 0)
    (tprint " entered on line ")
    (print-int line)))

(defun print-group (entered)
  (print-str (with-output-to-string (stream)
               (tb:print-group eqtb entered stream))))

(defparameter *token-parameter-names*
  '("output" "everypar" "everymath" "everydisplay" "everyhbox" "everyvbox" "everyjob" "everycr"
    "everyeof" "errhelp"))

(defun trace-verbatim-start (text)
  "Index in the trace TEXT from which LuaTeX prints a token list character by character."
  (let ((equals (position #\= text)))
    (when equals
      (let* ((macro (search "macro:" text :start2 equals))
             (escape (position #\\ text :end equals :from-end t))
             (name (and escape (subseq text (1+ escape) equals))))
        (cond (macro (+ macro 5))
              ((and name (or (member name *token-parameter-names* :test #'string=)
                             (and (> (length name) 4) (string= "toks" name :end2 4)
                                  (every #'digit-char-p (subseq name 4)))))
               (1+ equals)))))))

(defun print-trace-text (text)
  "Print a trace line built by the table of equivalents. LuaTeX prints the words of such a line
with tprint and its control sequence names, numbers, punctuation and token lists with print_char,
which break lines at different columns; the table hands over one string, so the parts are told
apart by their shape."
  (let* ((verbatim (or (trace-verbatim-start text) (length text)))
         (name-start (or (position #\\ text :end verbatim) verbatim))
         (name-end (or (position #\= text :start name-start :end verbatim) verbatim))
         (i 0))
    (loop while (< i verbatim)
          do (let ((c (char text i)))
               (cond ((and (alpha-char-p c) (not (<= name-start i name-end)))
                      (let ((end (or (position-if-not #'alpha-char-p text :start i :end verbatim)
                                     verbatim)))
                        (tprint (subseq text i end))
                        (setf i end)))
                     (t (print-code (char-code c))
                        (incf i)))))
    (when (< verbatim (length text))
      (print-str (subseq text verbatim)))))

(defmethod host-diagnostic ((host environment) text fresh-line-p)
  (begin-diagnostic)
  (when fresh-line-p (tprint-nl ""))
  (print-trace-text text)
  (end-diagnostic nil))

(defmethod host-print-token-list ((host environment) value limit stream)
  (declare (ignore limit))
  (when value
    (write-string (octets-string (with-new-string () (token-show value))) stream)))

(defmethod host-print-glue ((host environment) value unit stream)
  (write-string (octets-string (with-new-string () (print-spec value unit))) stream))

(defmethod host-print-shape ((host environment) location value stream)
  (let ((values (shape-values value)))
    (format stream "~D" (if (= location +par-shape-loc+)
                            (floor (length values) 2)
                            (length values)))))

(defmethod host-print-font-selector ((host environment) font stream)
  (declare (ignore font))
  (write-string "nullfont" stream))

(defmethod host-protected-macro-p ((host environment) value)
  (and (macro-p value) (macro-protected value)))
