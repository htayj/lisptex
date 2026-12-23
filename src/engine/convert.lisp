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

(defun split-quoted (text)
  "The single- or double-quoted strings in TEXT, in order."
  (let ((result '()) (i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond ((or (char= c #\') (char= c #\"))
                      (let ((end (position c text :start (1+ i))))
                        (cond (end (push (subseq text (1+ i) end) result)
                                   (setf i (1+ end)))
                              (t (setf i n)))))
                     (t (incf i)))))
    (nreverse result)))

(defun run-lua-stub (text)
  "Until the Lua bridge exists, \\directlua understands tex.enableprimitives only."
  (let ((call (search "tex.enableprimitives(" text)))
    (cond
      (call
       (let* ((arguments (subseq text (+ call (length "tex.enableprimitives("))))
              (extra (search "tex.extraprimitives(" arguments))
              (strings (split-quoted arguments))
              (prefix (if (and strings
                               (or (null extra)
                                   (< (position-if (lambda (c) (find c "'\"")) arguments) extra)))
                          (first strings)
                          "")))
         (cond (extra
                (let* ((inner (subseq arguments (+ extra (length "tex.extraprimitives("))))
                       (close (position #\) inner))
                       (sets (mapcar (lambda (name) (intern (string-upcase name) :keyword))
                                     (split-quoted (subseq inner 0 close)))))
                  (cm:enable-primitives eqtb
                                        (if sets
                                            (apply #'cm:extra-primitives sets)
                                            (cm:extra-primitives :tex :core :etex :luatex))
                                        prefix)))
               (t (cm:enable-primitives eqtb (rest strings) prefix)))))
      (t
       (print-err "lisptex: \\directlua is not implemented yet")
       (help "Only tex.enableprimitives is understood until the Lua bridge exists.")
       (tex-error)))))

(defun print-job-name ()
  (print-file-name job-name))

(defun conv-toks ()
  (let* ((c cur-chr)
         (key (prim-key +convert-cmd+ c))
         (octets nil))
    (macrolet ((printing (&body body)
                 `(setf octets (with-new-string () ,@body))))
      (case key
        (:number (scan-int) (printing (print-int cur-val)))
        ((:luafunction :luabytecode)
         (scan-int)
         (normal-error "luafunction" "invalid number")
         (return-from conv-toks))
        (:directlua
         (let ((tokens (scan-expanded-toks)))
           (run-lua-stub (octets-string (tokens-to-octets tokens))))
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
        (:mathstyle (printing (print-int -1)))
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
                (text (tokens-to-octets tokens))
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
        (:fontname (scan-font-ident) (printing (tprint "nullfont")))
        ((:leftmarginkern :rightmarginkern)
         (scan-int)
         (normal-error "marginkern" "a non-empty hbox expected")
         (return-from conv-toks))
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
         (printing nil))
        (:luatexbanner (printing (tprint (string-right-trim " " banner))))
        (:luatexrevision (printing (tprint "0")))
        (:etexversion (printing (tprint "2.6")))
        (:etexrevision (printing (tprint ".2")))
        (t (confusion "convert"))))
    (ins-list (str-toks octets))))

(defun do-variable ()
  (scan-keyword-name)
  (ins-list (str-toks (string-octets "0"))))

(defun do-feedback ()
  (scan-keyword-name)
  (normal-error "pdf backend" "unexpected use of \\pdffeedback"))

(defun scan-keyword-name ()
  (loop do (get-x-token) while (= cur-cmd +spacer-cmd+))
  (loop while (and (= cur-cs 0) (= cur-cmd +letter-cmd+))
        do (get-x-token))
  (unless (= cur-cmd +spacer-cmd+) (back-input)))
