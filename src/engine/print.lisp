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
  (cond ((>= cur-cmd +call-cmd+)
         (print-char 58)
         (print-ln)
         (token-show cur-chr))
        ((and (= cur-cmd +top-bot-mark-cmd+) (< cur-chr 5))
         (print-char 58)
         (print-ln)
         (token-show (mark-tokens (ecase cur-chr
                                    (0 :top) (1 :first) (2 :bot) (3 :split-first) (4 :split-bot))
                                  0)))))

(defun print-if-line (line)
  (when (/= line 0)
    (tprint " entered on line ")
    (print-int line)))

(defun print-group (entered)
  (print-str (with-output-to-string (stream)
               (tb:print-group eqtb entered stream))))

(defmethod tb:host-diagnostic-operations ((host environment) operations fresh-line-p)
  (begin-diagnostic)
  (when fresh-line-p (tprint-nl ""))
  (pr:replay-print-operations printer operations)
  (end-diagnostic nil))

(defmethod tb:host-error ((host environment) message help)
  (let ((lines (uiop:split-string message :separator (string #\Newline))))
    (print-err (first lines))
    (dolist (line (rest lines))
      (tprint-nl line)))
  (apply #'help help)
  (tex-error))

(defun limited-token-text (tokens limit)
  "The text show_token_list prints for TOKENS when it stops at LIMIT characters, and whether it
stopped. The tally of the printer does not count what goes to a string, so the prefixes are
measured here. The arrow that ends the parameters is a tprint, which adds to the tally only when
it writes to the terminal."
  (let ((count (length tokens))
        (arrow (position-if (lambda (token)
                              (and (not (tk:cs-token-p token))
                                   (= (tk:token-cmd token) tk:+end-match-cmd+)
                                   (zerop (tk:token-chr token))))
                            tokens))
        (terminal-p (or (= selector pr:+term-only+)
                        (and (= selector pr:+term-and-log+)
                             (plusp (int-par +tracing-online-code+))))))
    (loop for shown from 0
          for octets = (with-new-string () (show-token-list tokens 0 shown))
          for tally = (- (length octets) (if (and arrow (not terminal-p) (> shown arrow)) 2 0))
          do (cond ((= shown count) (return (values (octets-string octets) nil)))
                   ((>= tally limit) (return (values (octets-string octets) t)))))))

(defmethod host-print-token-list ((host environment) value limit stream)
  (when value
    (multiple-value-bind (text cut-p)
        (limited-token-text (if (macro-p value) (macro-tokens value) value) limit)
      (let ((arrow (and (macro-p value) (search "->" text))))
        (cond (arrow
               (write-string text stream :end arrow)
               (tb:tprint-text "->" stream)
               (write-string text stream :start (+ arrow 2)))
              (t (write-string text stream)))
        (when cut-p
          (write-string (octets-string (with-new-string () (tprint-esc ""))) stream)
          (tb:tprint-text "ETC." stream))))))

(defmethod host-print-glue ((host environment) value unit stream)
  (flet ((order (n) (svref #(:normal :fi :fil :fill :filll) n)))
    (tb:print-spec (glue-width value)
                   (glue-stretch value) (order (glue-stretch-order value))
                   (glue-shrink value) (order (glue-shrink-order value))
                   unit stream)))

(defmethod host-print-shape ((host environment) location value stream)
  (let ((values (shape-values value)))
    (format stream "~D" (if (= location +par-shape-loc+)
                            (floor (length values) 2)
                            (length values)))))

(defmethod host-protected-macro-p ((host environment) value)
  (and (macro-p value) (macro-protected value)))
