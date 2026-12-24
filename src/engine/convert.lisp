(in-package #:lisptex.engine)

(defun get-token-unchecked ()
  "get_token with scanner_status normal, so an \\outer macro can be the operand."
  (let ((save-status scanner-status))
    (setf scanner-status +status-normal+)
    (get-token)
    (setf scanner-status save-status)))

(defun scan-expanded-toks ()
  "scan_toks(false, true) that leaves the caller's scanning state alone."
  (let ((save-status scanner-status)
        (save-warning warning-index)
        (save-def-ref def-ref))
    (prog1 (scan-toks nil t)
      (setf scanner-status save-status
            warning-index save-warning
            def-ref save-def-ref))))

(defun scan-lua-state ()
  "The chunk name of \\directlua and \\latelua: a token list, a register number minus 65536, or 0."
  (loop do (get-x-token)
        while (or (= cur-cmd +spacer-cmd+) (= cur-cmd +relax-cmd+)))
  (back-input)
  (cond ((= cur-cmd +left-brace-cmd+) 0)
        ((scan-keyword "name") (scan-toks nil t))
        (t (scan-register-num)
           (if (gethash cur-val (ll:libraries-names lua-libraries))
               (- cur-val 65536)
               0))))

(defun print-job-name ()
  (multiple-value-bind (ok results)
      (run-callback "process_jobname" (list (string-octets job-name)) "S")
    (if (and ok (first results))
        (tprint (c-string-octets (first results)))
        (print-file-name job-name))))

(defun conv-toks ()
  (let* ((c cur-chr)
         (key (prim-key +convert-cmd+ c))
         (octets nil))
    (macrolet ((printing (&body body)
                 `(setf octets (with-new-string () ,@body))))
      (case key
        (:number (scan-int) (printing (print-int cur-val)))
        (:luafunction
         (scan-int)
         (if (<= cur-val 0)
             (normal-error "luafunction" "invalid number")
             (let ((slot cur-val))
               (lua-call-after (lambda () (lua-function-call slot)))))
         (return-from conv-toks))
        (:luabytecode
         (scan-int)
         (if (or (< cur-val 0) (> cur-val 65535))
             (normal-error "luabytecode" "invalid number")
             (let ((slot cur-val))
               (lua-call-after (lambda () (lua-bytecode-call slot)))))
         (return-from conv-toks))
        (:directlua
         (let* ((save-status scanner-status)
                (save-warning warning-index)
                (save-def-ref def-ref)
                (name (scan-lua-state))
                (tokens (scan-toks nil t)))
           (setf warning-index save-warning
                 def-ref save-def-ref
                 scanner-status save-status)
           (lua-call-after (lambda () (lua-token-call tokens name))))
         (return-from conv-toks))
        (:expanded
         (ins-list (scan-expanded-toks))
         (return-from conv-toks))
        ((:immediateassignment :immediateassigned)
         (let ((save-status scanner-status)
               (save-warning warning-index)
               (save-def-ref def-ref))
           (skip-spaces-and-relax-x)
           (flet ((assign-one ()
                    (setf set-box-allowed nil)
                    (if (= cur-cmd +combine-toks-cmd+)
                        (combine-the-toks)
                        (prefixed-command))
                    (setf set-box-allowed t)))
             (cond ((eq key :immediateassignment)
                    (when (> cur-cmd +max-non-prefixed-command-cmd+)
                      (assign-one)))
                   ((= cur-cmd +left-brace-cmd+)
                    (loop
                      (skip-spaces-and-relax-x)
                      (when (= cur-cmd +right-brace-cmd+) (return))
                      (assign-one)))))
           (setf warning-index save-warning
                 scanner-status save-status
                 def-ref save-def-ref))
         (return-from conv-toks))
        (:mathstyle (printing (print-math-style)))
        (:string
         (get-token-unchecked)
         (printing (if (/= cur-cs 0) (sprint-cs cur-cs) (print-code cur-chr))))
        (:csstring
         (get-token-unchecked)
         (printing (if (/= cur-cs 0)
                       (unless (= cur-cs +null-cs+)
                         (let ((name (or (cs-name-string cur-cs) "")))
                           (if (tb:active-name-p name)
                               (print-code (tb:active-char name))
                               (print-str name))))
                       (print-code cur-chr))))
        (:romannumeral (scan-int) (printing (print-roman-int cur-val)))
        (:meaning
         (get-token-unchecked)
         (printing (print-meaning)))
        (:uchar (scan-char-num) (printing (print-code cur-val)))
        (:luaescapestring
         (let* ((tokens (scan-expanded-toks))
                (text (let ((*in-lua-escape* t)) (tokenlist-to-cstring tokens nil)))
                (out (make-array (length text) :element-type 'octet :adjustable t
                                               :fill-pointer 0)))
           (loop for b across text
                 do (cond ((or (= b 92) (= b 34) (= b 39))
                           (vector-push-extend 92 out) (vector-push-extend b out))
                          ((= b 10) (vector-push-extend 92 out) (vector-push-extend 110 out))
                          ((= b 13) (vector-push-extend 92 out) (vector-push-extend 114 out))
                          (t (vector-push-extend b out))))
           (ins-list (str-toks (coerce out 'octets))))
         (return-from conv-toks))
        (:fontid (scan-font-ident) (printing (print-int cur-val)))
        (:fontname
         (scan-font-ident)
         (let ((f cur-val))
           (printing (print-str (font-name-of f))
                     (when (/= (font-size-of f) (font-design-size-of f))
                       (tprint " at ")
                       (print-scaled (font-size-of f))
                       (tprint "pt")))))
        ((:leftmarginkern :rightmarginkern)
         (scan-int)
         (let ((kern (margin-kern-of-box cur-val (eq key :leftmarginkern))))
           (printing (if kern
                         (print-scaled (nd:margin-kern-width kern))
                         (print-char 48))
                     (tprint "pt"))))
        (:uniformdeviate
         (scan-int)
         (let ((value (ar:uniform-deviate rng cur-val)))
           (printing (print-int value))))
        (:normaldeviate
         (let ((value (ar:normal-deviate rng)))
           (printing (print-int value))))
        ((:umathcharclass :umathcharfam :umathcharslot)
         (scan-int)
         (multiple-value-bind (class family character)
             (tb:math-code eqtb (if (<= 0 cur-val +biggest-char+) cur-val 0))
           (printing (print-int (ecase key
                                  (:umathcharclass class)
                                  (:umathcharfam family)
                                  (:umathcharslot character))))))
        (:insertht
         (scan-register-num)
         (printing (print-char 48) (tprint "pt")))
        (:jobname
         (unless job-name (open-log-file))
         (printing (print-job-name)))
        (:formatname
         (unless job-name (open-log-file))
         (printing (tprint format-name)))
        (:luatexbanner (printing (tprint (string-right-trim " " banner))))
        (:luatexrevision (printing (tprint "0")))
        (:etexversion (printing (tprint "2.6")))
        (:etexrevision (printing (tprint ".2")))
        (t (confusion "convert"))))
    (ins-list (str-toks octets))))

(defparameter *pdf-variables*
  (flet ((rows (kind names)
           (loop for name in names
                 for index from 0
                 collect (list name kind index))))
    (append
     (rows :int '("compresslevel" "decimaldigits" "imageresolution" "pkresolution"
                  "uniqueresname" "majorversion" "minorversion" "pagebox" "inclusionerrorlevel"
                  "ignoreunknownimages" "gamma" "imageapplygamma" "imagegamma" "imagehicolor"
                  "imageaddfilename" "objcompresslevel" "inclusioncopyfonts" "gentounicode"
                  "pkfixeddpi" "suppressoptionalinfo" "omitcidset" "recompress" "omitcharset"
                  "omitinfodict" "omitmediabox" "linking" "omitprocset" "ptexprefix"))
     (rows :dimen '("horigin" "vorigin" "threadmargin" "destmargin" "linkmargin" "xformmargin"))
     (rows :toks '("pageattr" "pageresources" "pagesattr" "xformattr" "xformresources" "pkmode"
                   "trailerid"))))
  "The keywords of \\pdfvariable in the order do_variable_pdf tries them.")

(defun do-variable ()
  (if (= cur-chr (tb:primitive-chr (tb:find-primitive eqtb "pdfvariable")))
      (loop for (name kind index) in *pdf-variables*
            when (scan-keyword name)
              do (setf cur-tok (ecase kind
                                 (:int (i32-token +assign-int-cmd+ (+ +backend-int-base+ index)))
                                 (:dimen (i32-token +assign-dimen-cmd+
                                                    (+ +backend-dimen-base+ index)))
                                 (:toks (i32-token +assign-toks-cmd+
                                                   (+ +backend-toks-base+ index)))))
                 (back-input)
                 (return)
            finally (normal-warning "pdf backend" "unexpected use of \\pdfvariable"))
      (normal-warning "dvi backend" "unexpected use of \\dvivariable")))

(defun do-feedback ()
  (scan-keyword-name)
  (normal-error "pdf backend" "unexpected use of \\pdffeedback"))

(defun scan-keyword-name ()
  (loop do (get-x-token) while (= cur-cmd +spacer-cmd+))
  (loop while (and (= cur-cs 0) (= cur-cmd +letter-cmd+))
        do (get-x-token))
  (unless (= cur-cmd +spacer-cmd+) (back-input)))
