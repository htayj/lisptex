(in-package #:lisptex.print)

(define-condition engine-exit (serious-condition)
  ((code :initarg :code :reader engine-exit-code))
  (:report (lambda (condition stream)
             (format stream "the run ended with exit code ~D" (engine-exit-code condition)))))

(declaim (ftype function close-files-and-terminate finalize-write-files open-log-file prompt-input overflow confusion))

(defmacro with-engine-exit ((printer) &body body)
  "Run BODY and return the exit code of the run it ends, or NIL if it returns. Capacity and
consistency errors of the table of equivalents become TeX's fatal errors."
  (let ((p (gensym "PRINTER")) (condition (gensym "CONDITION")))
    `(let ((,p ,printer))
       (handler-case
           (handler-bind
               ((lisptex.eqtb:capacity-exceeded
                  (lambda (,condition)
                    (overflow ,p (lisptex.eqtb:capacity-exceeded-name ,condition)
                              (lisptex.eqtb:capacity-exceeded-size ,condition))))
                (lisptex.eqtb:confusion
                  (lambda (,condition)
                    (confusion ,p (lisptex.eqtb:confusion-place ,condition)))))
             ,@body
             nil)
         (engine-exit (,condition) (engine-exit-code ,condition))))))

(defun exit-run (p code)
  "End the run with CODE as C's exit does: what was written to the terminal, the \\write files and
the transcript gets out, but no output file is finished and nothing is reported."
  (update-terminal p)
  (finalize-write-files p)
  (when (printer-log p)
    (close-output (printer-host p) (printer-log p))
    (setf (printer-log p) nil))
  (error 'engine-exit :code code))

(defun do-final-end (p)
  "End the run; the exit code tells whether an error was reported."
  (exit-run p (if (<= (printer-history p) +warning-issued+)
                  (printer-default-exit-code p)
                  1)))

(defun jump-out (p)
  (close-files-and-terminate p)
  (do-final-end p))

(defun set-help (p &rest lines)
  "Set the help for the next error; without LINES there is none."
  (setf (printer-help p) lines)
  (values))

(defun fixup-selector (p)
  (setf (printer-selector p)
        (+ (if (= (printer-interaction p) +batch-mode+) +no-print+ +term-only+)
           (if (printer-log-open-p p) 2 0)))
  (values))

(defun normalize-selector (p)
  "Restore a usable selector when it may be in an unknown state."
  (setf (printer-selector p) (if (printer-log-open-p p) +term-and-log+ +term-only+))
  (unless (printer-job-name p)
    (open-log-file p))
  (when (= (printer-interaction p) +batch-mode+)
    (decf (printer-selector p)))
  (values))

(defun print-file-line (p)
  (multiple-value-bind (name line) (file-line (printer-host p))
    (cond (name
           (tprint-nl p "")
           (tprint p name)
           (print-char p 58)
           (print-int p line)
           (tprint p ": "))
          (t (tprint-nl p "! ")))))

(defun begin-error (p text prefix)
  (let ((collect-p (callback-defined-p (printer-host p)
                                       (if (string= prefix "! ")
                                           :show-error-message
                                           :show-ignored-error-message))))
    (when collect-p
      (setf (printer-error-selector p) (printer-selector p)
            (printer-selector p) +new-string+
            (printer-string-buffer p) (make-octet-buffer)))
    (if (printer-file-line-error p)
        (print-file-line p)
        (tprint-nl p prefix))
    (tprint p text)
    (unless collect-p
      (setf (printer-last-error p) text))
    (values)))

(defun print-err (p text)
  "Start an error message. Print the rest of it, set the help, and call REPORT-ERROR."
  (begin-error p text "! "))

(defun print-ignored-err (p text)
  (begin-error p text "ignored error "))

(defun flush-err (p)
  "Hand a message collected for a callback to that callback."
  (when (printer-error-selector p)
    (let ((host (printer-host p))
          (message (to-octets (printer-string-buffer p))))
      (setf (printer-selector p) (printer-error-selector p)
            (printer-error-selector p) nil
            (printer-last-error p) message)
      (cond ((callback-defined-p host :show-error-message)
             (run-callback host :show-error-message))
            ((callback-defined-p host :show-ignored-error-message)
             (run-callback host :show-ignored-error-message))
            (t (tprint p message)))))
  (values))

(defun set-last-error-context (p)
  (let ((old (printer-new-string-line p)))
    (setf (printer-new-string-line p) 10)
    (setf (printer-last-error-context p)
          (unwind-protect (with-new-line-char (p 10)
                            (with-new-string (p) (show-context p)))
            (setf (printer-new-string-line p) old))))
  (values))

(defun give-err-help (p)
  (token-show p (error-help (printer-host p))))

(defun print-help-lines (p)
  (dolist (line (printer-help p))
    (tprint-nl p line)))

(defun dialog-delete (p line)
  (let* ((digits (subseq line 0 (if (and (> (length line) 1) (<= 48 (aref line 1) 57)) 2 1)))
         (count (reduce (lambda (value digit) (+ (* 10 value) (- digit 48))) digits
                        :initial-value 0)))
    (setf (printer-ok-to-interrupt p) nil)
    (delete-tokens (printer-host p) count)
    (setf (printer-ok-to-interrupt p) t)
    (set-help p "I have just deleted some text, as you asked."
              "You can now delete more, or insert, or whatever.")
    (show-context p)))

(defun dialog-help (p)
  (unless (printer-help p)
    (set-help p "Sorry, I don't know how to help in this situation."
              "Maybe you should try asking a human?"))
  (print-help-lines p)
  (set-help p "Sorry, I already gave what help I could..."
            "Maybe you should try asking a human?"
            "An error might have occurred before I noticed any problems."
            "``If all else fails, read the instructions.''"))

(defun dialog-insert (p line)
  (if (> (length line) 1)
      (let ((inserted (copy-seq line)))
        (setf (aref inserted 0) 32)
        (insert-line (printer-host p) inserted))
      (insert-line (printer-host p) (prompt-input p "insert>"))))

(defun dialog-change-interaction (p command)
  (setf (printer-error-count p) 0
        (printer-interaction p) (- command 81))
  (tprint p "OK, entering ")
  (tprint-esc p (ecase command (81 "batchmode") (82 "nonstopmode") (83 "scrollmode")))
  (when (= command 81)
    (decf (printer-selector p)))
  (tprint p "...")
  (print-ln p)
  (update-terminal p))

(defun dialog-edit (p)
  (let* ((level (printer-base-level p))
         (name (or (line-context-file-name level) ""))
         (line (line-context-line level)))
    (tprint-nl p "You want to edit file ")
    (print-octets p name)
    (tprint p " at line ")
    (print-int p line)
    (setf (printer-interaction p) +scroll-mode+)
    (close-files-and-terminate p)
    (edit-file (printer-host p) name line)
    (do-final-end p)))

(defun print-dialog-menu (p)
  (tprint p "Type <return> to proceed, S to scroll future error messages,")
  (tprint-nl p "R to run without stopping, Q to run quietly,")
  (tprint-nl p "I to insert something, ")
  (unless (printer-base-level-outermost-p p)
    (tprint p "E to edit your file,"))
  (when (printer-deletions-allowed p)
    (tprint-nl p "1 or ... or 9 to ignore the next 1 to 9 tokens of input,"))
  (tprint-nl p "H for help, X to quit."))

(defun error-dialog (p)
  "Ask the user what to do until the answer lets the run continue."
  (loop
    (unless (= (printer-interaction p) +error-stop-mode+)
      (return))
    (drop-finished-insertions (printer-host p))
    (print-ln p)
    (let* ((line (prompt-input p "? "))
           (byte (if (plusp (length line)) (aref line 0) (return)))
           (command (if (>= byte 97) (- byte 32) byte)))
      (block answered
        (cond ((and (<= 48 command 57) (printer-deletions-allowed p))
               (dialog-delete p line)
               (return-from answered))
              ((and (= command 69) (not (printer-base-level-outermost-p p)))
               (dialog-edit p))
              ((= command 72)
               (cond ((printer-use-error-help p) (give-err-help p))
                     (t (dialog-help p)
                        (return-from answered))))
              ((= command 73)
               (dialog-insert p line)
               (return))
              ((<= 81 command 83)
               (dialog-change-interaction p command)
               (return))
              ((= command 88)
               (setf (printer-interaction p) +scroll-mode+)
               (jump-out p)))
        (unless (printer-use-error-help p)
          (print-dialog-menu p))
        (setf (printer-use-error-help p) nil)))))

(defun print-help-on-transcript (p)
  (let ((terminal-p (> (printer-interaction p) +batch-mode+)))
    (when terminal-p
      (decf (printer-selector p)))
    (cond ((printer-use-error-help p)
           (print-ln p)
           (give-err-help p))
          (t (print-help-lines p)))
    (print-ln p)
    (when terminal-p
      (incf (printer-selector p)))
    (print-ln p)))

(defun report-error (p)
  "LuaTeX's error: finish the message begun by PRINT-ERR, show the context, and either ask the
user for advice or put the help on the transcript."
  (flush-err p)
  (setf (printer-history p) (max (printer-history p) +error-message-issued+))
  (let ((host (printer-host p)))
    (cond ((callback-defined-p host :show-error-hook)
           (set-last-error-context p)
           (run-callback host :show-error-hook))
          (t (print-char p 46)
             (show-context p))))
  (when (printer-halt-on-error p)
    (when (printer-halting p)
      (do-final-end p))
    (setf (printer-halting p) t
          (printer-history p) +fatal-error-stop+)
    (jump-out p))
  (when (= (printer-interaction p) +error-stop-mode+)
    (error-dialog p)
    (return-from report-error (values)))
  (incf (printer-error-count p))
  (when (= (printer-error-count p) 100)
    (tprint-nl p "(That makes 100 errors; please try again.)")
    (setf (printer-history p) +fatal-error-stop+)
    (jump-out p))
  (print-help-on-transcript p)
  (values))

(defun tex-error (p message &rest help)
  "Report MESSAGE with the HELP lines."
  (print-err p message)
  (apply #'set-help p help)
  (report-error p))

(defun int-error (p n)
  "End the current message with N in parentheses and report it."
  (tprint p " (")
  (print-int p n)
  (print-char p 41)
  (report-error p))

(defun succumb (p)
  (when (= (printer-interaction p) +error-stop-mode+)
    (setf (printer-interaction p) +scroll-mode+))
  (when (printer-log-open-p p)
    (report-error p))
  (setf (printer-history p) +fatal-error-stop+)
  (jump-out p))

(defun fatal-error (p message)
  (normalize-selector p)
  (print-err p "Emergency stop")
  (set-help p message)
  (succumb p))

(defun overflow (p what size)
  "Stop because the capacity SIZE of WHAT is exhausted."
  (normalize-selector p)
  (print-err p "TeX capacity exceeded, sorry [")
  (tprint p what)
  (print-char p 61)
  (print-int p size)
  (print-char p 93)
  (set-help p "If you really absolutely need more capacity,"
            "you can ask a wizard to enlarge me.")
  (succumb p))

(defun confusion (p place)
  "Stop because a consistency check failed at PLACE."
  (normalize-selector p)
  (cond ((< (printer-history p) +error-message-issued+)
         (print-err p "This can't happen (")
         (tprint p place)
         (print-char p 41)
         (set-help p "I'm broken. Please show this to someone who can fix"))
        (t
         (print-err p "I can't go on meeting you like this")
         (set-help p "One of your faux pas seems to have wounded me deeply..."
                   "in fact, I'm barely conscious. Please fix it and try again.")))
  (succumb p))

(defun pause-for-instructions (p)
  (when (printer-ok-to-interrupt p)
    (setf (printer-interaction p) +error-stop-mode+)
    (when (member (printer-selector p) (list +log-only+ +no-print+))
      (incf (printer-selector p)))
    (print-err p "Interruption")
    (set-help p "You rang?"
              "Try to insert some instructions for me (e.g.,`I\\showlists'),"
              "unless you just want to quit by typing `X'.")
    (setf (printer-deletions-allowed p) nil)
    (report-error p)
    (setf (printer-deletions-allowed p) t
          (printer-interrupt p) nil))
  (values))

(defun check-interrupt (p)
  (when (printer-interrupt p)
    (pause-for-instructions p)))

(defun print-origin (p tag)
  (when (printer-current-file-name p)
    (tprint p " (file ")
    (tprint p (printer-current-file-name p))
    (tprint p ")"))
  (when tag
    (tprint p " (")
    (tprint p tag)
    (tprint p ")"))
  (tprint p ": "))

(defun normal-error (p tag message)
  "Report an error of the engine itself, such as a broken font file, and end the run at once."
  (normalize-selector p)
  (if (printer-file-line-error p)
      (print-file-line p)
      (tprint-nl p "! "))
  (tprint p "error: ")
  (print-origin p tag)
  (when message (tprint p message))
  (setf (printer-history p) +fatal-error-stop+)
  (finish-output-file (printer-host p) p t)
  (exit-run p 1))

(defun lua-warning (p message)
  (with-new-line-char (p 10)
    (cond ((callback-defined-p (printer-host p) :show-lua-error-hook)
           (run-callback (printer-host p) :show-lua-error-hook))
          (t (when message (tprint p message))
             (set-help p "The lua interpreter ran into a problem, so the"
                       "remainder of this lua chunk will be ignored.")))
    (report-error p)))

(defun normal-warning (p tag message)
  "Report a warning of the engine itself. The tag \"lua\" marks a Lua error, which is a TeX error."
  (cond ((equal tag "lua") (lua-warning p message))
        (t
         (cond ((callback-defined-p (printer-host p) :show-warning-message)
                (setf (printer-last-warning-tag p) tag
                      (printer-last-warning p) message)
                (run-callback (printer-host p) :show-warning-message))
               (t
                (print-ln p)
                (tprint p "warning ")
                (print-origin p tag)
                (when message (tprint p message))
                (print-ln p)))
         (when (= (printer-history p) +spotless+)
           (setf (printer-history p) +warning-issued+))))
  (values))

(defun char-warning (p font-name code)
  "Report that the font called FONT-NAME lacks CODE, as \\tracinglostchars asks."
  (let ((level (tracing-lost-chars (printer-host p)))
        (old (printer-tracing-online-override p)))
    (when (plusp level)
      (when (> level 1)
        (setf (printer-tracing-online-override p) 1))
      (unwind-protect
           (with-diagnostic (p)
             (tprint-nl p "Missing character: There is no ")
             (print-code p code)
             (tprint p " (U+")
             (print-chars p (format nil "~:@(~4,'0X~)" code))
             (tprint p ") in font ")
             (tprint p font-name)
             (print-char p 33))
        (setf (printer-tracing-online-override p) old))
      (when (or (= level 3) (> level 4))
        (report-error p))))
  (values))
