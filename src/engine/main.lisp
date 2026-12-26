(in-package #:lisptex.engine)

(defstruct job
  (first-line "" :type string)
  (input-name :unspecified)
  (ini t)
  (interaction nil)
  (jobname nil)
  (output-directory nil)
  (halt-on-error nil)
  (file-line-error nil)
  (check-dvi-total-pages t :type boolean)
  (terminal nil)
  (stdin nil)
  (directory nil)
  (banner "This is lisptex, Version 0.0.1 ")
  (shell-escape nil)
  (shell-flag :unspecified)
  (shell-restricted-flag :unspecified)
  (shell-enabled 0 :type fixnum)
  (shell-restricted nil :type boolean)
  (shell-escape-commands nil :type list)
  (safer nil)
  (lua-init nil)
  (lua-debug nil :type boolean)
  (arguments '())
  (script-index 0)
  (progname nil)
  (utc nil)
  (lua-only nil)
  (format nil)
  (after-format nil)
  (synctex nil :type (or null integer))
  (cnf-lines '() :type list)
  (kpathsea-debug 0 :type integer)
  (record-input nil)
  (record-output nil)
  (lua-init-active nil :type boolean)
  (kpse-init t :type boolean)
  (output-file-path nil))

(defun off-save ()
  (cond
    ((= (cur-group) +bottom-level+)
     (print-err "Extra ")
     (print-cmd-chr cur-cmd cur-chr)
     (help "Things are pretty mixed up, but I think the worst is over.")
     (tex-error))
    (t
     (back-input)
     (print-err "Missing ")
     (let ((tokens
             (cond ((= (cur-group) +semi-simple-group+)
                    (tprint-esc "endgroup")
                    (token-vector (+ +cs-token-flag+ +frozen-end-group+)))
                   ((= (cur-group) +math-shift-group+)
                    (print-char 36)
                    (token-vector (tok +math-shift-cmd+ #\$)))
                   ((= (cur-group) +math-left-group+)
                    (tprint-esc "right.")
                    (token-vector (+ +cs-token-flag+ +frozen-right+) (tok +other-char-cmd+ #\.)))
                   (t (print-char 125)
                      (token-vector (tok +right-brace-cmd+ #\}))))))
       (tprint " inserted")
       (ins-list tokens))
     (help "I've inserted something that you may have forgotten."
           "(See the <inserted text> above.)"
           "With luck, this will get me unwedged. But if you"
           "really didn't forget anything, try typing `2' now; then"
           "my insertion and my current dilemma will both disappear.")
     (tex-error))))

(defun begin-group (group)
  (tb:new-save-level eqtb group)
  (tb:eq-word-define eqtb (+ +int-base+ +no-local-whatsits-code+) 0)
  (tb:eq-word-define eqtb (+ +int-base+ +no-local-dirs-code+) 0))

(defmethod host-reinsert-token ((host environment) token more-p)
  (tk:reinsert-token in token more-p))

(defun align-error ()
  (cond ((> (abs (tk:input-align-state in)) 2)
         (print-err "Misplaced ")
         (print-cmd-chr cur-cmd cur-chr)
         (if (= cur-tok (tok +tab-mark-cmd+ #\&))
             (help "I can't figure out why you would want to use a tab mark"
                   "here. If you just want an ampersand, the remedy is"
                   "simple: Just type `I\\&' now. But if some right brace"
                   "up above has ended a previous alignment prematurely,"
                   "you're probably due for more error messages, and you"
                   "might try typing `S' now just to see what is salvageable.")
             (help "I can't figure out why you would want to use a tab mark"
                   "or \\cr or \\span just now. If something like a right brace"
                   "up above has ended a previous alignment prematurely,"
                   "you're probably due for more error messages, and you"
                   "might try typing `S' now just to see what is salvageable."))
         (tex-error))
        (t
         (back-input)
         (cond ((< (tk:input-align-state in) 0)
                (print-err "Missing { inserted")
                (incf (tk:input-align-state in))
                (setf cur-tok (tok +left-brace-cmd+ #\{)))
               (t (print-err "Missing } inserted")
                  (decf (tk:input-align-state in))
                  (setf cur-tok (tok +right-brace-cmd+ #\}))))
         (help "I've put in what seems to be necessary to fix"
               "the current column of the current alignment."
               "Try to go on, since this might almost work.")
         (ins-error))))

(defparameter *jump-table*
  (make-array (+ +mmode+ +max-command-cmd+ 1) :initial-element nil))

(defun run-relax ())

(defun run-ignore-spaces ()
  (cond ((eql cur-chr 0)
         (skip-spaces-x)
         (setf skip-token t))
        (t (let ((save-status scanner-status))
             (setf scanner-status +status-normal+)
             (get-next)
             (setf scanner-status save-status))
           (let ((primitive (primitive-meaning-of cur-cs)))
             (when primitive
               (setf cur-cmd (tb:primitive-command primitive)
                     cur-chr (tb:primitive-chr primitive)
                     cur-tok (i32-token cur-cmd cur-chr)
                     skip-token t))))))

(defvar *stop-main-control* nil)

(defun run-stop ()
  (when (its-all-over)
    (setf *stop-main-control* t)))

(defun run-after-assignment ()
  (get-token)
  (setf after-token cur-tok))

(defun run-after-group ()
  (get-token)
  (tb:save-for-after eqtb cur-tok))

(defun run-par-token ()
  (get-token)
  (when (> cur-cs 0)
    (setf par-loc cur-cs
          par-token cur-tok)))

(defun run-extension ()
  (do-extension nil))

(defun run-option ()
  (cond ((scan-keyword "old")
         (scan-int)
         (tb:eq-word-define eqtb (+ +int-base+ +mathoption-int-base-code+) cur-val))
        (t (normal-warning "mathoption" "unknown key"))))

(defun run-lua-function-call ()
  (scan-int)
  (if (<= cur-val 0)
      (normal-error "luafunctioncall" "invalid number")
      (let ((slot cur-val))
        (lua-call-after (lambda () (lua-function-call slot))))))

(defun run-lua-bytecode-call ()
  (scan-int)
  (if (or (< cur-val 0) (> cur-val 65535))
      (normal-error "luabytecodecall" "invalid number")
      (let ((slot cur-val))
        (lua-call-after (lambda () (lua-bytecode-call slot))))))

(defun run-lua-call ()
  (if (<= cur-chr 0)
      (normal-error "luacall" "invalid number")
      (let ((slot cur-chr))
        (lua-call-after (lambda () (lua-function-call slot))))))

(defun run-node ()
  (let ((n (if (integerp cur-chr)
               (handler-case (nl:numbered-node node-library cur-chr)
                 (lua:lua-raise-error () nil))
               cur-chr)))
    (when (and n (plusp (int-par +copy-lua-input-nodes-code+)))
      (setf n (nd:copy-node-list n)))
    (loop while n
          do (let ((next (nd:node-next n)))
               (tail-append n)
               (when (and (nd:has-attributes-p n) (null (nd:node-attr n)))
                 (nd:build-attribute-list n))
               (setf n next)))))

(defun initialize-jump-table ()
  (let ((table *jump-table*))
    (fill table nil)
    (labels ((put (base cmd function)
               (setf (svref table (+ base cmd)) function))
             (any (cmd function)
               (put +vmode+ cmd function) (put +hmode+ cmd function) (put +mmode+ cmd function))
             (non-math (cmd function)
               (put +vmode+ cmd function) (put +hmode+ cmd function)))
      (loop for cmd from (1+ +max-non-prefixed-command-cmd+) to +max-command-cmd+
            do (any cmd 'prefixed-command))
      (put +hmode+ +char-num-cmd+ 'run-char-num)
      (put +hmode+ +letter-cmd+ 'run-char)
      (put +hmode+ +other-char-cmd+ 'run-char)
      (put +hmode+ +char-given-cmd+ 'run-char)
      (put +hmode+ +spacer-cmd+ 'run-app-space)
      (put +hmode+ +ex-space-cmd+ 'run-app-space)
      (put +mmode+ +ex-space-cmd+ 'run-app-space)
      (put +hmode+ +boundary-cmd+ 'run-boundary)
      (put +hmode+ +char-ghost-cmd+ 'run-char-ghost)
      (put +mmode+ +char-ghost-cmd+ 'run-char-ghost)
      (any +relax-cmd+ 'run-relax)
      (put +vmode+ +spacer-cmd+ 'run-relax)
      (put +mmode+ +spacer-cmd+ 'run-relax)
      (put +mmode+ +boundary-cmd+ 'run-relax)
      (any +ignore-spaces-cmd+ 'run-ignore-spaces)
      (put +vmode+ +stop-cmd+ 'run-stop)
      (dolist (cmd (list +math-char-num-cmd+ +math-given-cmd+ +xmath-given-cmd+))
        (put +vmode+ cmd 'run-non-math-math)
        (put +hmode+ cmd 'math-command)
        (put +mmode+ cmd 'math-command))
      (put +vmode+ +vmove-cmd+ 'report-illegal-case)
      (put +hmode+ +hmove-cmd+ 'report-illegal-case)
      (put +mmode+ +hmove-cmd+ 'report-illegal-case)
      (any +last-item-cmd+ 'report-illegal-case)
      (put +vmode+ +vadjust-cmd+ 'report-illegal-case)
      (put +vmode+ +ital-corr-cmd+ 'report-illegal-case)
      (non-math +eq-no-cmd+ 'report-illegal-case)
      (any +mac-param-cmd+ 'report-illegal-case)
      (dolist (cmd (list +sup-mark-cmd+ +sub-mark-cmd+ +super-sub-script-cmd+
                         +no-super-sub-script-cmd+ +math-comp-cmd+ +delim-num-cmd+
                         +left-right-cmd+ +above-cmd+ +radical-cmd+ +math-style-cmd+
                         +math-choice-cmd+ +vcenter-cmd+ +non-script-cmd+ +mkern-cmd+
                         +limit-switch-cmd+ +mskip-cmd+ +math-accent-cmd+))
        (non-math cmd 'insert-dollar-sign)
        (put +mmode+ cmd 'math-command))
      (dolist (cmd (list +endv-cmd+ +par-end-cmd+ +stop-cmd+ +vskip-cmd+ +un-vbox-cmd+
                         +valign-cmd+ +hrule-cmd+ +no-hrule-cmd+))
        (put +mmode+ cmd 'insert-dollar-sign))
      (put +mmode+ +par-end-cmd+ 'insert-dollar-sign-par-end)
      (put +vmode+ +hrule-cmd+ 'run-rule)
      (put +vmode+ +no-hrule-cmd+ 'run-rule)
      (put +hmode+ +vrule-cmd+ 'run-rule)
      (put +hmode+ +no-vrule-cmd+ 'run-rule)
      (put +mmode+ +vrule-cmd+ 'run-rule)
      (put +mmode+ +no-vrule-cmd+ 'run-rule)
      (put +vmode+ +vskip-cmd+ 'append-glue)
      (put +hmode+ +hskip-cmd+ 'append-glue)
      (put +mmode+ +hskip-cmd+ 'append-glue)
      (put +mmode+ +mskip-cmd+ 'append-glue)
      (any +kern-cmd+ 'append-kern)
      (put +mmode+ +mkern-cmd+ 'append-kern)
      (non-math +left-brace-cmd+ 'run-left-brace)
      (put +mmode+ +left-brace-cmd+ 'math-command)
      (any +begin-group-cmd+ 'run-begin-group)
      (any +end-group-cmd+ 'run-end-group)
      (any +right-brace-cmd+ 'handle-right-brace)
      (put +vmode+ +hmove-cmd+ 'run-move)
      (put +hmode+ +vmove-cmd+ 'run-move)
      (put +mmode+ +vmove-cmd+ 'run-move)
      (any +leader-ship-cmd+ 'run-leader-ship)
      (any +make-box-cmd+ 'run-make-box)
      (any +assign-box-dir-cmd+ 'run-box-dir)
      (any +assign-box-direction-cmd+ 'run-box-direction)
      (put +vmode+ +start-par-cmd+ 'run-start-par-vmode)
      (put +hmode+ +start-par-cmd+ 'run-start-par)
      (put +mmode+ +start-par-cmd+ 'run-start-par)
      (dolist (cmd (list +letter-cmd+ +other-char-cmd+ +char-num-cmd+ +char-given-cmd+
                         +char-ghost-cmd+ +math-shift-cmd+ +math-shift-cs-cmd+ +un-hbox-cmd+
                         +vrule-cmd+ +no-vrule-cmd+ +accent-cmd+ +discretionary-cmd+
                         +hskip-cmd+ +valign-cmd+ +ex-space-cmd+ +boundary-cmd+))
        (put +vmode+ cmd 'run-new-graf))
      (put +vmode+ +par-end-cmd+ 'run-par-end-vmode)
      (put +hmode+ +par-end-cmd+ 'run-par-end-hmode)
      (dolist (cmd (list +stop-cmd+ +vskip-cmd+ +hrule-cmd+ +no-hrule-cmd+ +un-vbox-cmd+
                         +halign-cmd+))
        (put +hmode+ cmd 'head-for-vmode))
      (any +insert-cmd+ 'begin-insert-or-adjust)
      (put +hmode+ +vadjust-cmd+ 'begin-insert-or-adjust)
      (put +mmode+ +vadjust-cmd+ 'begin-insert-or-adjust)
      (any +mark-cmd+ 'handle-mark)
      (any +break-penalty-cmd+ 'append-penalty)
      (any +remove-item-cmd+ 'delete-last)
      (put +vmode+ +un-vbox-cmd+ 'unpackage)
      (put +hmode+ +un-hbox-cmd+ 'unpackage)
      (put +mmode+ +un-hbox-cmd+ 'unpackage)
      (put +hmode+ +ital-corr-cmd+ 'append-italic-correction)
      (put +mmode+ +ital-corr-cmd+ 'math-command)
      (put +hmode+ +discretionary-cmd+ 'append-discretionary)
      (put +mmode+ +discretionary-cmd+ 'append-discretionary)
      (any +assign-local-box-cmd+ 'run-local-box)
      (put +hmode+ +accent-cmd+ 'make-accent)
      (put +mmode+ +accent-cmd+ 'math-command)
      (any +car-ret-cmd+ 'align-error)
      (any +tab-mark-cmd+ 'align-error)
      (any +no-align-cmd+ 'no-align-error)
      (any +omit-cmd+ 'omit-error)
      (put +vmode+ +halign-cmd+ 'init-align)
      (put +hmode+ +valign-cmd+ 'init-align)
      (put +mmode+ +halign-cmd+ 'run-halign-mmode)
      (put +vmode+ +endv-cmd+ 'do-endv)
      (put +hmode+ +endv-cmd+ 'do-endv)
      (any +end-cs-name-cmd+ 'cs-error)
      (put +hmode+ +math-shift-cmd+ 'init-math)
      (put +hmode+ +math-shift-cs-cmd+ 'init-math)
      (put +mmode+ +eq-no-cmd+ 'math-command)
      (dolist (cmd (list +letter-cmd+ +other-char-cmd+ +char-given-cmd+ +char-num-cmd+
                         +math-shift-cmd+ +math-shift-cs-cmd+))
        (put +mmode+ cmd 'math-command))
      (any +combine-toks-cmd+ 'combine-the-toks)
      (any +after-assignment-cmd+ 'run-after-assignment)
      (any +after-group-cmd+ 'run-after-group)
      (any +partoken-name-cmd+ 'run-par-token)
      (any +in-stream-cmd+ 'open-or-close-in)
      (any +message-cmd+ 'issue-message)
      (any +case-shift-cmd+ 'shift-case)
      (any +xray-cmd+ 'show-whatever)
      (any +normal-cmd+ 'run-normal)
      (any +extension-cmd+ 'run-extension)
      (any +option-cmd+ 'run-option)
      (any +lua-function-call-cmd+ 'run-lua-function-call)
      (any +lua-bytecode-call-cmd+ 'run-lua-bytecode-call)
      (any +lua-call-cmd+ 'run-lua-call)
      (any +node-cmd+ 'run-node))
    table))

(initialize-jump-table)

(defun main-control-step ()
  "One command of main control. Returns :STOP for \\end and \\dump."
  (if skip-token
      (setf skip-token nil)
      (get-x-token))
  (when (plusp (int-par +tracing-commands-code+))
    (show-cur-cmd-chr))
  (let ((function (svref *jump-table* (+ (abs mode) cur-cmd)))
        (*stop-main-control* nil))
    (if function
        (funcall function)
        (confusion "main control"))
    (and *stop-main-control* :stop)))

(defun main-control ()
  (setf skip-token nil)
  (loop until (eq (main-control-step) :stop)))

(defun local-control-message (text)
  (tprint "local control level ")
  (print-int local-level)
  (tprint ": ")
  (tprint text)
  (tprint-nl ""))

(defun local-control ()
  "Run commands until \\endlocalcontrol brings the local level back down."
  (let ((save-status scanner-status)
        (save-def-ref def-ref)
        (save-warning warning-index)
        (level local-level))
    (setf skip-token nil)
    (incf local-level)
    (when (> (int-par +tracing-nesting-code+) 2)
      (local-control-message "entering local control"))
    (loop
      (let ((result (main-control-step)))
        (cond ((<= local-level level)
               (setf skip-token nil)
               (when (> (int-par +tracing-nesting-code+) 2)
                 (local-control-message "leaving local control due to level change"))
               (return))
              ((eq result :stop)
               (when (> (int-par +tracing-nesting-code+) 2)
                 (local-control-message "leaving local control due to triggering"))
               (return)))))
    (setf scanner-status save-status
          def-ref save-def-ref
          warning-index save-warning)))

(defun end-local-control ()
  (if (plusp local-level)
      (decf local-level)
      (local-control-message "redundant end local control")))

(defun run-local-tokens (key force grouped)
  "tex.runtoks on a \\toks register: its tokens run now, in local control."
  (let ((tokens (equiv (+ +toks-base+ key)))
        (end-local (i32-token +extension-cmd+ (end-local-code))))
    (cond ((null tokens))
          ((or (/= scanner-status +status-defining+) force)
           (let ((old-mode mode))
             (when grouped
               (tk:push-token-list in (token-vector (tok +right-brace-cmd+ 0)) +token-inserted+))
             (tk:push-token-list in (token-vector end-local) +token-inserted+)
             (begin-token-list tokens +token-local-text+)
             (when grouped
               (tk:push-token-list in (token-vector (tok +left-brace-cmd+ 0)) +token-inserted+))
             (when (plusp luacstrings) (lua-string-start))
             (when (> (int-par +tracing-nesting-code+) 2)
               (local-control-message "entering token scanner via register"))
             (setf mode (- +hmode+))
             (local-control)
             (setf mode old-mode)))
          (t (ins-list (copy-seq tokens))))))

(defun run-local-function (index)
  "tex.runtoks on a function, entry INDEX of the local functions table. Returns NIL, or the
traced message of the function's error; the mode and the local level then stay as they were
inside, as LuaTeX leaves them."
  (let ((old-mode mode)
        (end-local (i32-token +extension-cmd+ (end-local-code)))
        (held (progn (lua:lua-push-boolean lua-state t) (lua:lua-raw-ref lua-state))))
    (tk:push-token-list in (token-vector end-local) +token-inserted+)
    (tk:push-token-list in (token-vector (i32-token +lua-local-call-cmd+ index))
                        +token-inserted+)
    (when (plusp luacstrings) (lua-string-start))
    (when (> (int-par +tracing-nesting-code+) 2)
      (local-control-message "entering token scanner via function"))
    (setf mode (- +hmode+))
    (let ((failure (catch 'local-call-failure
                     (let ((*local-call-escape* t))
                       (local-control))
                     nil)))
      (unless failure
        (setf mode old-mode)
        (lua:lua-raw-unref lua-state held))
      failure)))

(defun end-local-code ()
  (tb:primitive-chr (tb:find-primitive eqtb "endlocalcontrol")))

(defun final-cleanup ()
  (let ((c cur-chr))
    (unless job-name (open-log-file))
    (loop while (plusp (tk:input-depth in))
          do (let ((level (top-level)))
               (if (level-file-p level)
                   (let ((source (tk:level-source level)))
                     (when (and (engine-source-p source)
                                (member (engine-source-kind source)
                                        '(:file :traced-scantokens)))
                       (setf (engine-source-kind source) :closing-quietly))
                     (tk:end-file-reading in))
                   (tk:end-token-list in))))
    (loop while (plusp open-parens)
          do (pr:report-stop-file printer :tex)
             (decf open-parens))
    (when (> (cur-level) +level-one+)
      (tprint-nl "(\\end occurred inside a group at level ")
      (print-int (- (cur-level) +level-one+))
      (print-char 41)
      (show-save-groups))
    (loop while cond-stack
          do (tprint-nl "(\\end occurred when ")
             (print-cmd-chr +if-test-cmd+ cur-if)
             (when (/= if-line 0)
               (tprint " on line ")
               (print-int if-line))
             (tprint " was incomplete)")
             (setf if-line (cond-line (pop cond-stack))
                   cur-if 0))
    (pr:print-transcript-hint printer)
    (when (eql c 1)
      (cond (ini
             (dotimes (k (length disc-ptr))
               (setf (aref disc-ptr k) nil))
             (setf pseudo-files '())
             (store-format-file))
            (t (tprint-nl "(\\dump is performed only by INITEX)"))))))

(defun set-date-and-time ()
  (let ((universal (+ (start-time) (encode-universal-time 0 0 0 1 1 1970 0))))
    (multiple-value-bind (second minute hour date month-number year-number)
        (if (job-utc job)
            (decode-universal-time universal 0)
            (decode-universal-time universal))
      (declare (ignore second))
      (setf year year-number month month-number day date
            minutes (+ (* 60 hour) minute))
      (setf (int-par +time-code+) minutes
            (int-par +day-code+) day
            (int-par +month-code+) month
            (int-par +year-code+) year))))

;;; LuaTeX's terminal is C's stdout, and Lua's print and io.write go to the same FILE: one buffer,
;;; so the text of the engine and of Lua comes out in the order it was written, at the next
;;; fflush or when the buffer is full, and what goes to stderr in between comes out before it.
;;; The terminal is therefore a stream that writes with stdio.

(defclass stdio-terminal (sb-gray:fundamental-binary-output-stream) ())

(declaim (inline c-stdout))
(defun c-stdout ()
  (sb-alien:extern-alien "stdout" sb-alien:system-area-pointer))

(defmethod sb-gray:stream-write-byte ((stream stdio-terminal) byte)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "fputc" (function sb-alien:int sb-alien:int
                                            sb-alien:system-area-pointer))
   byte (c-stdout))
  byte)

(defmethod sb-gray:stream-write-sequence ((stream stdio-terminal) sequence
                                          &optional (start 0) end)
  (loop for index from start below (or end (length sequence))
        do (sb-gray:stream-write-byte stream (elt sequence index)))
  sequence)

(defun flush-c-stdout ()
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "fflush" (function sb-alien:int sb-alien:system-area-pointer))
   (c-stdout)))

(defmethod sb-gray:stream-finish-output ((stream stdio-terminal))
  (flush-c-stdout)
  nil)

(defmethod sb-gray:stream-force-output ((stream stdio-terminal))
  (flush-c-stdout)
  nil)

(defmethod stream-element-type ((stream stdio-terminal))
  '(unsigned-byte 8))

(defun make-terminal-stream ()
  (make-instance 'stdio-terminal))

(defun make-stdin-stream ()
  (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8)
                           :buffering :none :auto-close nil))

;;; The table of equivalents of INITEX takes some 10 ms to build. An image can hold one, which the
;;; first job of the process uses up.

(sb-ext:defglobal **prepared-eqtb** nil)

(defun prepare-eqtb ()
  (setf **prepared-eqtb** (cm:make-primitive-eqtb :host (make-instance 'environment)
                                                  :zero-glue *zero-glue*)))

(defun take-initial-eqtb (environment)
  (let ((prepared (shiftf **prepared-eqtb** nil)))
    (cond (prepared (setf (tb::%host prepared) environment)
                    prepared)
          (t (cm:make-primitive-eqtb :host environment :zero-glue *zero-glue*)))))

(defun default-input-name (line)
  (let* ((trimmed (string-left-trim " " line))
         (quoted (and (plusp (length trimmed)) (char= #\" (char trimmed 0))))
         (file (if quoted
                   (subseq trimmed 1 (position #\" trimmed :start 1))
                   (subseq trimmed 0 (position #\Space trimmed)))))
    (cond ((or (string= file "") (find (char file 0) "\\&")) nil)
          ((char= #\* (char file 0)) (subseq file 1))
          (t file))))

(defun initialize-engine (job)
  (setf (job-first-line job) (string-right-trim " " (job-first-line job)))
  (when (eq (job-input-name job) :unspecified)
    (setf (job-input-name job) (default-input-name (job-first-line job))))
  (let ((lua-init-p (and (or (job-lua-init job) (job-lua-only job)) t)))
    (setf (job-lua-init-active job) lua-init-p
          (job-kpse-init job) (not lua-init-p)))
  (cond ((job-lua-only job)
         (setf (job-shell-enabled job) 1
               (job-shell-restricted job) nil
               (job-safer job) nil
               (job-lua-debug job) t))
        ((not (eq (job-shell-flag job) :unspecified))
         (setf (job-shell-enabled job) (job-shell-flag job)
               (job-shell-restricted job) (and (job-shell-restricted-flag job) t)))
        (t
         (ecase (job-shell-escape job)
           ((nil) (setf (job-shell-enabled job) 0 (job-shell-restricted job) nil))
           (:disabled (setf (job-shell-enabled job) -1 (job-shell-restricted job) nil))
           (:unrestricted (setf (job-shell-enabled job) 1 (job-shell-restricted job) nil))
           (:restricted (setf (job-shell-enabled job) 1 (job-shell-restricted job) t)))))
  (let* ((environment (make-instance 'environment))
         (engine (make-engine :env environment :job job)))
    (setf *e* engine)
    (setf catcodes (tk:make-catcode-store)
          eqtb (take-initial-eqtb environment)
          in (tk:make-input environment)
          work-directory (job-directory job)
          output-directory (and (job-output-directory job)
                                (uiop:ensure-directory-pathname
                                 (sb-ext:parse-native-namestring (job-output-directory job))))
          ini (job-ini job)
          banner (job-banner job)
          requested-job-name (job-jobname job)
          terminal-line (job-first-line job)
          par-loc (tb:lookup-cs eqtb "par" nil)
          par-token (+ +cs-token-flag+ par-loc)
          printer (pr:make-printer
                   :host environment
                   :term-out (or (job-terminal job) (make-terminal-stream))
                   :term-in (job-stdin job)
                   :banner (job-banner job)
                   :format-ident (if (job-ini job) " (INITEX)" "")
                   :shell-status nil
                   :first-line (string-octets (job-first-line job))
                   :halt-on-error (and (job-halt-on-error job) t)
                   :file-line-error (and (job-file-line-error job) t)
                   :interaction (ecase (job-interaction job)
                                  ((nil :errorstopmode) +error-stop-mode+)
                                  (:batchmode +batch-mode+)
                                  (:nonstopmode +nonstop-mode+)
                                  (:scrollmode +scroll-mode+))))
    (initialize-builder)
    (initialize-synctex)
    (setf (eq-word (+ +backend-int-base+ 5)) 1)
    (setf random-seed (mod (get-universal-time) 1000000)
          rng (ar:make-random-generator random-seed))
    engine))

(defun resolve-format-file (file)
  (cond ((callback-function-p "find_format_file")
         (multiple-value-bind (ok results)
             (run-callback "find_format_file" (list (string-octets file)) "R")
           (let ((found (and ok (first results)
                             (octets-string (c-string-octets (first results))))))
             (when (and found (plusp (length found)))
               (let* ((path (native-path found))
                      (probed (probe-file path)))
                 (and probed (not (uiop:directory-pathname-p probed)) path))))))
        ((active-kpse)
         (find-format-file file))
        (t nil)))

(defun open-job-format ()
  (multiple-value-bind (named prefix) (requested-format)
    (cond
      ((and ini (not named)) 0)
      (t
       (let ((default (format-file-name (or (job-format job) ll:*engine*)))
             (path (and named (resolve-format-file (format-file-name named)))))
         (when (and named (not path))
           (pr:tprint printer
                      (format nil "Sorry, I can't find the format `~A'; will try `~A'.~%"
                              (format-file-name named) default)))
         (unless path
           (setf path (resolve-format-file default))
           (unless path
             (pr:tprint printer (format nil "I can't find the format file `~A'!~%" default))
             (update-terminal)
             (error 'pr:engine-exit :code 1)))
         (unless (load-format-file path)
           (update-terminal)
           (error 'pr:engine-exit :code 1))
         (or prefix 0))))))

(defun start-terminal-line (&optional (skip 0))
  "Begin reading the first line, after the SKIP octets of it that named a format."
  (let ((level (tk:push-file in (make-terminal-source :pending (string-octets terminal-line))
                             :kind :terminal :name 0 :eager t)))
    (setf (tk:level-line level) 0)
    (note-file-level))
  (fixup-selector)
  (let* ((level (input-level 0))
         (buffer (tk:input-buffer in))
         (limit (tk:level-limit level))
         (loc (min limit (+ (tk:level-loc level) skip))))
    (when (and (zerop skip) (< loc limit) (= (aref buffer loc) (char-code #\*)))
      (incf loc))
    (loop while (and (< loc limit) (= (aref buffer loc) 32)) do (incf loc))
    (setf (tk:level-loc level) loc)
    (check-texconfig-init)
    (when (and (< loc limit)
               (/= (cat-code-of (aref buffer loc)) +escape-cmd+))
      (start-input))))

(defun c-atoi (string)
  (declare (type string string))
  (let ((length (length string))
        (index 0)
        (sign 1)
        (value 0))
    (loop while (and (< index length)
                     (member (char-code (char string index)) '(9 10 11 12 13 32)))
          do (incf index))
    (when (< index length)
      (case (char string index)
        (#\- (setf sign -1) (incf index))
        (#\+ (incf index))))
    (loop while (< index length)
          for digit = (digit-char-p (char string index) 10)
          while digit
          do (setf value (+ (* value 10) digit))
             (when (> value #x8000000000000000)
               (setf value #x8000000000000000))
             (incf index))
    (let ((signed (max (- #x8000000000000000) (min #x7FFFFFFFFFFFFFFF (* sign value)))))
      (i32 signed))))

(defun clamp-bound (value low high)
  (declare (type fixnum value low high))
  (cond ((< value low) low)
        ((> value high) high)
        (t value)))

(defun texconfig-bound (name default)
  (let ((n (texconfig-number lua-state name 0)))
    (if (= n 0) default n)))

(defun setup-bound-variable (name default)
  (cond ((job-lua-init-active job)
         (texconfig-bound name default))
        (t
         (let ((raw (kp:kpse-var-value kpse name)))
           (if (null raw)
               default
               (let ((val (c-atoi raw)))
                 (cond ((or (< val 0) (and (= val 0) (> default 0)))
                        (format *error-output*
                                "~A: Bad value (~D) in environment or texmf.cnf for ~A, keeping ~D.~%"
                                (or (first (job-arguments job)) "lisptex")
                                val name default)
                        (finish-output *error-output*)
                        default)
                       (t val))))))))

(defun configure-limits ()
  (setf max-strings (setup-bound-variable "max_strings" 15000)
        strings-free (setup-bound-variable "strings_free" 100)
        buf-size (setup-bound-variable "buf_size" 3000)
        nest-size (setup-bound-variable "nest_size" 50)
        max-in-open (setup-bound-variable "max_in_open" 15)
        param-size (setup-bound-variable "param_size" 60)
        save-size (setup-bound-variable "save_size" 4000)
        stack-size (setup-bound-variable "stack_size" 300)
        dvi-buf-size (setup-bound-variable "dvi_buf_size" 16384)
        error-line (setup-bound-variable "error_line" 79)
        half-error-line (setup-bound-variable "half_error_line" 50)
        max-print-line (setup-bound-variable "max_print_line" 79)
        hash-extra (setup-bound-variable "hash_extra" 0)
        pk-dpi (setup-bound-variable "pk_dpi" 72)
        expand-depth (setup-bound-variable "expand_depth" 10000)
        level-max (setup-bound-variable "level_max" 0)
        level-chr (setup-bound-variable "level_chr" 46))
  (setf buf-size (clamp-bound buf-size 500 100000000)
        nest-size (clamp-bound nest-size 40 4000)
        max-in-open (clamp-bound max-in-open 6 600)
        param-size (clamp-bound param-size 60 32767)
        save-size (clamp-bound save-size 600 500000)
        stack-size (clamp-bound stack-size 200 50000)
        dvi-buf-size (clamp-bound dvi-buf-size 800 65536)
        max-strings (clamp-bound max-strings 100000 2097151)
        strings-free (clamp-bound strings-free 100 2097151)
        hash-extra (clamp-bound hash-extra 0 2097151)
        pk-dpi (clamp-bound pk-dpi 72 8000))
  (when (> error-line 255)
    (setf error-line 255))
  (let ((bad 0))
    (when (or (< half-error-line 30) (> half-error-line (- error-line 15)))
      (setf bad 1))
    (when (< max-print-line 60)
      (setf bad 2))
    (when (/= (mod dvi-buf-size 8) 0)
      (setf bad 3))
    (when (>= max-in-open 601)
      (setf bad 6))
    (when (or (> save-size #x3FFFFFFF) (> max-strings #x3FFFFFFF))
      (setf bad 17))
    (when (> buf-size #x3FFFFFFF)
      (setf bad 18))
    (when (> (+ +cs-token-flag+ +eqtb-size+ hash-extra) #x3FFFFFFF)
      (setf bad 21))
    (when (> bad 0)
      (let ((out (pr:printer-term-out printer)))
        (when out
          (write-sequence
           (string-octets
            (format nil "~%Ouch---my internal constants have been clobbered! ---case ~D" bad))
           out)))
      (update-terminal)
      (pr:exit-run printer 1)))
  (pr:configure-printer-limits printer
                               :max-print-line max-print-line
                               :error-line error-line
                               :half-error-line half-error-line)
  (setf (tk:input-stack-size in) stack-size
        (tk:input-param-size in) param-size
        (tk:input-buf-size in) buf-size)
  (cond ((and ini (< hash-extra (tb:hash-high eqtb)))
         (let ((output-mode (int-par +output-mode-code+))
               (draft-mode (int-par +draft-mode-code+)))
           (setf eqtb (cm:make-primitive-eqtb :host env :zero-glue *zero-glue*
                                              :hash-extra hash-extra :save-size save-size)
                 par-loc (tb:lookup-cs eqtb "par" nil)
                 par-token (+ +cs-token-flag+ par-loc)
                 (int-par +output-mode-code+) output-mode
                 (int-par +draft-mode-code+) draft-mode
                 (eq-word (+ +backend-int-base+ 5)) 1)))
        (t
         (setf (tb:hash-extra eqtb) hash-extra
               (tb:save-size eqtb) save-size)))
  (unless (job-lua-init-active job)
    (setf (pr:printer-trace-file-names printer) t))
  (set-date-and-time))

(defmethod so:end-page :around ((backend so:dvi-backend) shipper)
  (if (or (not (boundp '*e*)) (null *e*) (null job) (job-check-dvi-total-pages job))
      (call-next-method)
      (lisptex.dvi:end-page (so:dvi-backend-writer backend))))

(defmethod pr:open-output :around ((host environment) name stream-number)
  (if (and (boundp '*e*) *e* (callback-function-p "find_write_file"))
      (let ((n (if stream-number (1+ stream-number) 0)))
        (multiple-value-bind (ok results)
            (run-callback "find_write_file" (list n (string-octets name)) "R")
          (let ((found (and ok (first results)
                            (octets-string (c-string-octets (first results))))))
            (when (and found (plusp (length found)))
              (handler-case
                  (open (native-path found)
                        :direction :output :if-exists :supersede :element-type 'octet)
                (file-error () nil))))))
      (call-next-method)))

(defmethod so:open-output :around ((host engine-ship-host) extension)
  (if (and (boundp '*e*) *e* (callback-function-p "find_output_file"))
      (progn
        (unless job-name (open-log-file))
        (let ((name (concatenate 'string job-name extension)))
          (loop
            (multiple-value-bind (ok results)
                (run-callback "find_output_file" (list (string-octets name)) "R")
              (let ((found (and ok (first results)
                                (octets-string (c-string-octets (first results))))))
                (when (and found (plusp (length found)))
                  (let* ((path (native-path found))
                         (stream (handler-case
                                     (open path :direction :output :if-exists :supersede
                                                :element-type 'octet)
                                   (file-error () nil))))
                    (when stream
                      (close stream)
                      (setf (job-output-file-path job) path)
                      (return name))))))
            (setf cur-area ""
                  cur-name job-name
                  cur-ext extension)
            (setf name (prompt-file-name "file name for output" extension)))))
      (call-next-method)))

(defmethod so:write-output :around ((host engine-ship-host) octets)
  (if (and (boundp '*e*) *e* (job-output-file-path job))
      (handler-case
          (with-open-file (stream (job-output-file-path job)
                                  :direction :output :if-exists :supersede
                                  :element-type 'octet)
            (write-sequence octets stream))
        (file-error () nil))
      (call-next-method)))

(defmethod fl:read-font-data :around ((table engine-font-table) kind name)
  (if (or (not (boundp '*e*)) (null *e*) (job-kpse-init job) (active-kpse))
      (call-next-method)
      (let ((path (find-font-file (octets-string (font-text-octets name)) kind))
            (callback (if (eq kind :metrics) "read_font_file" "read_vf_file")))
        (when (and path (plusp (length path)) (callback-function-p callback))
          (multiple-value-bind (ok results) (run-callback callback (list (string-octets path)) "bSd")
            (and ok
                 (destructuring-bind (opened data size) results
                   (and opened (plusp size)
                        (coerce (subseq data 0 (min size (length data))) 'octets)))))))))

(defun run-job (job)
  "Run one TeX job and return its exit code."
  (let* ((nd:*attribute-source* #'attribute-source)
         (nd:*synctex-new-node* nil)
         (nd:*synctex-new-glyph* nil)
         (nd:*synctex-copy-node* nil)
         (*e* (initialize-engine job))
         (ar:*arith-error* nil)
         (saved-output-dir (sb-ext:posix-getenv "TEXMF_OUTPUT_DIRECTORY")))
    (nd:invalidate-attribute-cache)
    (unwind-protect
         (or (pr:with-engine-exit (printer)
               (start-lua)
               (configure-limits)
               (pr:print-banner printer)
               (when (string= (string-left-trim " " terminal-line) "")
                 (pr:tprint printer (format nil "**~%! End of file on the terminal... why?~%"))
                 (update-terminal)
                 (pr:exit-run printer 1))
               (handler-bind
                   ((sb-sys:interactive-interrupt
                      (lambda (condition)
                        (declare (ignore condition))
                        (fatal-error "interrupted")))
                    (sb-kernel::control-stack-exhausted
                      (lambda (condition)
                        (declare (ignore condition))
                        (overflow "expansion depth" expand-depth))))
                 (let ((skip (open-job-format)))
                   (when (job-after-format job) (funcall (job-after-format job)))
                   (start-terminal-line skip))
                 (synctex-init-command)
                 (setf history +spotless+)
                 (when (equiv +every-job-loc+)
                   (begin-token-list (equiv +every-job-loc+) +token-every-job-text+))
                 (main-control)
                 (final-cleanup)
                 (pr:close-files-and-terminate printer)
                 (pr:do-final-end printer)))
             0)
      (if saved-output-dir
          (sb-posix:setenv "TEXMF_OUTPUT_DIRECTORY" saved-output-dir 1)
          (sb-posix:unsetenv "TEXMF_OUTPUT_DIRECTORY"))
      (dotimes (k 16) (close-read-file k))
      (update-terminal)
      (close-font-library)
      (close-node-library)
      (stop-lua))))

(defun run-lua-script (job)
  "Run the Lua script of JOB as texlua does and return the exit code."
  (setf (job-lua-only job) t)
  (run-job job))

(defun run-string (source &key (interaction :nonstopmode) (jobname "main") directory)
  "Run SOURCE as main.tex in DIRECTORY and return the exit code, terminal text and log text."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (terminal-path (merge-pathnames "terminal.out" directory)))
    (with-open-file (out (merge-pathnames "main.tex" directory) :direction :output
                                                                 :if-exists :supersede
                                                                 :external-format :utf-8)
      (write-string source out))
    (let ((code (with-open-file (terminal terminal-path :direction :output
                                                        :if-exists :supersede
                                                        :element-type '(unsigned-byte 8))
                  (run-job (make-job :first-line "main.tex" :interaction interaction
                                     :jobname jobname :terminal terminal
                                     :directory directory)))))
      (values code
              (uiop:read-file-string terminal-path :external-format :latin-1)
              (uiop:read-file-string (merge-pathnames (format nil "~A.log" jobname) directory)
                                     :external-format :latin-1)))))
