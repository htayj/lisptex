(in-package #:lisptex.print.tests)

(defclass oracle-host (test-host) ()
  (:documentation "An engine at the end of a statement in a line of \\relax tokens and the like."))

(defparameter *oracle-trials* (environment-integer "LISPTEX_ORACLE_TRIALS" 150))
(defparameter *oracle-workers* (environment-integer "LISPTEX_ORACLE_WORKERS" 4))

;; A program is a list of lines, a line a list of statements, a statement a
;; list (kind number atoms), where atoms index *ATOMS*. Missing parts default,
;; so any list the shrinker produces is still a program.

(defparameter *atoms*
  (vector "a" "Z" "0" " " "é" "漢" "😀" "\\relax " "^^J" "^^A" (string (code-char 27))
          (string (code-char 9)) "the quick brown fox jumps" "ééééééééééé" "漢漢漢漢漢漢漢漢"
          "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))

(defun atom-text (index) (aref *atoms* (mod index (length *atoms*))))

(defun atoms-source (atoms) (format nil "~{~A~}" (mapcar #'atom-text atoms)))

(defun atoms-tokens (host atoms)
  "The tokens TeX reads from ATOMS inside braces: ^^ notation is resolved and spaces are skipped
after a space or a control word."
  (let ((text (make-string-output-stream))
        (skipping nil))
    (dolist (index atoms)
      (let ((atom (atom-text index)))
        (cond ((string= atom " ")
               (unless skipping (write-string atom text))
               (setf skipping t))
              ((string= atom "\\relax ") (write-string atom text) (setf skipping t))
              ((string= atom "^^J") (write-char (code-char 10) text) (setf skipping nil))
              ((string= atom "^^A") (write-char (code-char 1) text) (setf skipping nil))
              (t (write-string atom text) (setf skipping nil)))))
    (tokens-of host (get-output-stream-string text))))

(defparameter *character-values* #(10 90 97 233 195 -1 32 1 92 47 128512 0 48 46))

(defun character-value (n) (aref *character-values* (mod n (length *character-values*))))

(defparameter *write-numbers* #(3 16 18 -1 200 17 3 4))

(defparameter *modes* '(("batchmode" . 0) ("nonstopmode" . 1) ("scrollmode" . 2)
                        ("errorstopmode" . 3)))

(defun expanded-text (p atoms)
  (with-new-string (p) (token-show p (atoms-tokens (printer-host p) atoms))))

(defun braced (format atoms) (format nil "~A{~A}" format (atoms-source atoms)))

(defun undefined-control-sequence (p)
  (tex-error p "Undefined control sequence"
             "The control sequence at the end of the top line"
             "of your error message was never \\def'ed. If you have"
             "misspelled it (e.g., `\\hobx'), type `I' and the correct"
             "spelling (e.g., `I\\hbox'). Otherwise just continue,"
             "and I'll forget about whatever was undefined."))

(defun show-value (p value)
  (begin-show p)
  (tprint-nl p "> ")
  (token-show p (tokens-of (printer-host p) (princ-to-string value)))
  (end-show p))

(defun compile-statement (statement)
  "The source text of STATEMENT and a function that performs it on a printer."
  (destructuring-bind (&optional (kind 0) (n 0) atoms &rest rest) statement
    (declare (ignore rest))
    (macrolet ((statement (source &body body)
                 `(values ,source (lambda (p) (declare (ignorable p)) ,@body))))
      (flet ((message ()
               (statement (braced "\\message" atoms) (issue-message p (expanded-text p atoms))))
             (assignment (name value setter)
               (statement (format nil "\\~A=~D " name value)
                          (funcall setter p value))))
        (ecase (mod kind 21)
          ((0 1 2) (message))
          ((3 4) (let ((number (aref *write-numbers* (mod n (length *write-numbers*)))))
                   (statement (braced (format nil "\\immediate\\write~D" number) atoms)
                              (write-out p number (expanded-text p atoms)))))
          ((5 6 7) (statement (braced "\\errmessage" atoms)
                              (issue-error-message p (expanded-text p atoms))))
          (8 (statement (format nil "\\showthe\\count~D " (mod n 10)) (show-value p 0)))
          (9 (assignment "newlinechar" (character-value n)
                         (lambda (p value)
                           (if (> value 127)
                               (tex-error p "Invalid \\newlinechar"
                                          "The value for \\newlinechar has to be no higher than 127."
                                          "Your invalid assignment will be ignored.")
                               (setf (new-line-char (printer-host p)) value)))))
          (10 (assignment "escapechar" (character-value n)
                          (lambda (p value) (setf (escape-char (printer-host p)) value))))
          (11 (assignment "tracingonline" (mod n 2)
                          (lambda (p value) (setf (tracing-online (printer-host p)) value))))
          (12 (statement (braced "\\errhelp" atoms)
                         (let ((tokens (atoms-tokens (printer-host p) atoms)))
                           (setf (error-help (printer-host p))
                                 (and (plusp (length tokens)) tokens)))))
          (13 (destructuring-bind (name . mode) (nth (mod n 4) *modes*)
                (statement (format nil "\\~A" name) (set-interaction p mode))))
          (14 (statement "\\immediate\\openout3=side " (open-write-file p 3 "side")))
          (15 (statement "\\immediate\\closeout3 " (close-write-file p 3)))
          (16 (statement "\\showbox0 "
                         (begin-show p :diagnostic t)
                         (tprint-nl p "> \\box")
                         (print-int p 0)
                         (print-char p 61)
                         (tprint p "void")
                         (end-long-show p)))
          (17 (statement "\\nonexistent" (undefined-control-sequence p)))
          (18 (assignment "showstream" (- (* 4 (mod n 2)) 1)
                          (lambda (p value) (setf (show-stream (printer-host p)) value))))
          ((19 20)
           (destructuring-bind (name . selector)
               (nth (mod n 3) (list (cons "term and log" +term-and-log+) (cons "log" +log-only+)
                                    (cons "term" +term-only+)))
             (let ((atoms (remove-if #'unsafe-in-lua-p atoms))
                   (line-p (= 20 (mod kind 21))))
               (statement (format nil "\\directlua{texio.write~:[~;_nl~](\"~A\",\"~A\")}"
                                  line-p name (atoms-source atoms))
                          (funcall (if line-p #'texio-write-nl #'texio-write) p selector
                                   (expanded-text p atoms)))))))))))

(defun unsafe-in-lua-p (index)
  (member (atom-text index) '("\\relax " "^^J") :test #'string=))

(defparameter *prelude*
  "\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\^=7 \\newlinechar=-1 ")

(defun program-lines (program)
  "Each line as its text and a list of (end position in octets . action)."
  (loop for line in program
        collect (loop with text = ""
                      for statement in line
                      collect (multiple-value-bind (source action) (compile-statement statement)
                                (setf text (concatenate 'string text source))
                                (cons (length (string-to-octets text)) action))
                        into actions
                      finally (return (cons text actions)))))

(defun program-source (program)
  (format nil "~A~%~{~A~%~}\\end~%" *prelude* (mapcar #'car (program-lines program))))

(defmethod finish-output-file ((host oracle-host) p fatal-p)
  (when fatal-p
    (print-err p " ==> Fatal error occurred, bad output DVI file produced!"))
  (tprint-nl p "No pages of output.")
  (print-ln p))

(defmethod delete-tokens ((host oracle-host) count)
  (incf (line-context-loc (first (context-levels host))) (* count (length "\\relax"))))

(defun line-octets (text)
  "TEXT as the input buffer holds it: without trailing spaces, with an end-of-line character."
  (concatenate 'octets (string-to-octets (string-right-trim " " text)) #(13)))

(defun run-lines (p program)
  (loop with host = (printer-host p)
        for (text . actions) in (program-lines program)
        for number from 2
        for buffer = (line-octets text)
        do (loop for (end . action) in actions
                 do (setf (context-levels host)
                          (list (make-line-context :name 22 :line number :buffer buffer
                                                   :loc end :limit (1- (length buffer)))
                                (line-level "" "" :name 0)))
                    (funcall action p))))

(defun run-program (program mode typed &optional banner
                                         (body (lambda (p) (run-lines p program))))
  "Do with this module what LuaTeX does for PROGRAM. Return the terminal text, the files and the
exit code."
  (let* ((host (make-instance 'oracle-host))
         (p (apply #'printer-for host :log nil :selector +term-only+ :interaction mode
                   :history +fatal-error-stop+
                   :shell-status :restricted :first-line (string-to-octets "main.tex")
                   :term-in (typed-lines typed)
                   (and banner (list :banner banner))))
         (code (with-engine-exit (p)
                 (print-banner p)
                 (fixup-selector p)
                 (setf (printer-job-name p) "main")
                 (open-log-file p)
                 (report-start-file p :tex "./main.tex")
                 (setf (printer-history p) +spotless+)
                 (funcall body p)
                 (report-stop-file p :tex)
                 (print-transcript-hint p)
                 (close-files-and-terminate p)
                 (do-final-end p))))
    (values (sink-text (terminal-sink p))
            (loop for (name . sink) in (host-files host) collect (cons name (sink-text sink)))
            code)))

(defun run-reference (program mode typed)
  (let ((run (lisptex.harness:run-engine
              (lisptex.harness:reference-engine) (program-source program)
              :interaction (car (rassoc mode *modes*))
              :stdin (format nil "~{~A~%~}" typed))))
    (list (lisptex.harness:run-terminal run) (lisptex.harness:run-files run)
          (lisptex.harness:run-code run) (lisptex.harness:run-directory run))))

(defun differences (program mode typed reference)
  "A description of each output on which this module and the REFERENCE run disagree."
  (destructuring-bind (terminal files code directory) reference
    (multiple-value-bind (own-terminal own-files own-code) (run-program program mode typed)
      (flet ((lines (text)
               (lisptex.harness:normalize (or text "") :directory directory :transcript t))
             (file (files name) (cdr (assoc name files :test #'string=))))
        (append
         (unless (eql code own-code) (list (list :exit-code code own-code)))
         (loop for (name reference own)
                 in (list (list "terminal" terminal own-terminal)
                          (list "log" (file files "main.log") (file own-files "main.log")))
               unless (equal (lines reference) (lines own))
                 collect (list name (lines reference) (lines own)))
         (unless (equal (file files "side.tex") (file own-files "side.tex"))
           (list (list "side.tex" (file files "side.tex") (file own-files "side.tex")))))))))

(defun parallel-map (function list)
  "FUNCTION applied to every element of LIST by a few threads."
  (let* ((items (coerce list 'vector))
         (results (make-array (length items)))
         (next (list -1)))
    (mapc #'sb-thread:join-thread
          (loop repeat *oracle-workers*
                collect (sb-thread:make-thread
                         (lambda ()
                           (loop for i = (1+ (sb-ext:atomic-incf (car next)))
                                 while (< i (length items))
                                 do (setf (aref results i) (funcall function (aref items i))))))))
    (coerce results 'list)))

(defun program-generator ()
  (generator (list (list (tuple (integer 0 20) (integer 0 1000)
                                (list (integer 0 15) :max-length 9))
                         :max-length 4)
                   :max-length 9)))

(defparameter *answers* #("" "" "s" "r" "q" "h" "zz" "  " "H" "x" "é?"))

(defun answers (indices) (mapcar (lambda (i) (aref *answers* (mod i (length *answers*)))) indices))

(defun report-counterexample (program mode)
  (destructuring-bind (typed . lines) program
    (format t "~&mode ~D, typed ~S~%~A" mode (answers typed) (program-source lines))
    (loop for (name reference own)
            in (differences lines mode (answers typed) (run-reference lines mode (answers typed)))
          do (format t "~&~A: reference~%~S~%this module~%~S~%" name reference own))))

(defun agrees-with-reference-p (mode)
  "Compare generated programs in interaction MODE; shrink and print the first disagreement."
  (let* ((*random-state* (make-random-state t))
         (check-it:*size* #x200000)
         (check-it:*list-size* 60)
         (generator (generator (tuple (list (integer 0 10) :max-length 8) (program-generator))))
         (cases (loop repeat *oracle-trials*
                      collect (destructuring-bind (typed lines) (check-it:generate generator)
                                (cons typed lines)))))
    (flet ((agree-p (case)
             (let ((typed (answers (first case))))
               (null (differences (rest case) mode typed
                                  (run-reference (rest case) mode typed))))))
      (let ((failure (loop for case in cases
                           for passed in (parallel-map #'agree-p cases)
                           unless passed return case)))
        (when failure
          (report-counterexample (shrink-case failure #'agree-p) mode))
        (null failure)))))

(defun shrink-case (case agree-p)
  "Drop parts of the nested list CASE as long as it still fails."
  (labels ((statement-p (value)
             (and (= 3 (length value)) (integerp (first value)) (listp (third value))))
           (variants (value)
             (if (consp value)
                 (append (unless (statement-p value)
                           (loop for i below (length value)
                                 collect (append (subseq value 0 i) (nthcdr (1+ i) value))))
                         (loop for i below (length value)
                               append (loop for variant in (variants (nth i value))
                                            collect (append (subseq value 0 i) (list variant)
                                                            (nthcdr (1+ i) value)))))
                 '()))
           (case-variants ()
             (append (loop for typed in (variants (first case)) collect (cons typed (rest case)))
                     (loop for lines in (variants (rest case)) collect (cons (first case) lines)))))
    (loop for smaller = (find-if-not agree-p (case-variants))
          while smaller do (setf case smaller))
    case))

(defun oracle-available-p ()
  (and (plusp *oracle-trials*)
       (handler-case (lisptex.harness::executable-path (lisptex.harness:reference-engine))
         (lisptex.harness:engine-not-found () nil))))

(defmacro define-oracle-test (name &body body)
  `(define-test ,name
     (if (oracle-available-p)
         (progn ,@body)
         (skip "luatex is not available" (true t)))))

(define-oracle-test batch-mode-agrees-with-luatex
  (true (agrees-with-reference-p +batch-mode+)))
(define-oracle-test nonstop-mode-agrees-with-luatex
  (true (agrees-with-reference-p +nonstop-mode+)))
(define-oracle-test scroll-mode-agrees-with-luatex
  (true (agrees-with-reference-p +scroll-mode+)))
(define-oracle-test error-stop-mode-agrees-with-luatex
  (true (agrees-with-reference-p +error-stop-mode+)))

(define-oracle-test banner-and-date-agree-with-luatex
  (let* ((reference (run-reference '() +nonstop-mode+ '()))
         (terminal (first reference))
         (banner (subseq terminal 0 (search " (INITEX)" terminal))))
    (multiple-value-bind (own-terminal own-files) (run-program '() +nonstop-mode+ '() banner)
      (is string= terminal own-terminal)
      (is string= (cdr (assoc "main.log" (second reference) :test #'string=))
          (cdr (assoc "main.log" own-files :test #'string=))))))

(define-oracle-test one-hundred-errors-agree-with-luatex
  (let ((program (loop repeat 101 collect '((17)))))
    (is equal '() (differences program +scroll-mode+ '()
                               (run-reference program +scroll-mode+ '())))))

(defun dialog-program-agrees-p (typed &key inserted help)
  "Compare an error whose line ends in \\relax tokens, answered with the TYPED lines. HELP is the
\\errhelp text."
  (let* ((source "\\errmessage{x}\\relax\\relax\\relax\\relax")
         (run (lisptex.harness:run-engine
               (lisptex.harness:reference-engine)
               (format nil "~A~@[\\errhelp{~A}~]~%~A~%\\end~%" *prelude* help source)
               :interaction "errorstopmode" :stdin (format nil "~{~A~%~}" typed)))
         (buffer (line-octets source)))
    (multiple-value-bind (terminal files code)
        (run-program '()
                     +error-stop-mode+ typed nil
                     (lambda (p)
                       (setf (context-levels (printer-host p))
                             (list (make-line-context :name 22 :line 2 :buffer buffer
                                                      :loc (length "\\errmessage{x}")
                                                      :limit (1- (length buffer)))
                                   (line-level "" "" :name 0)))
                       (when help
                         (setf (error-help (printer-host p)) (tokens-of (printer-host p) help)))
                       (issue-error-message p "x")
                       (when inserted (issue-message p inserted))))
      (flet ((lines (text) (lisptex.harness:normalize
                            text :directory (lisptex.harness:run-directory run) :transcript t))
             (transcript (files) (cdr (assoc "main.log" files :test #'string=))))
        (is equal (lines (lisptex.harness:run-terminal run)) (lines terminal))
        (is equal (lines (transcript (lisptex.harness:run-files run))) (lines (transcript files)))
        (is eql (lisptex.harness:run-code run) code)))))

(define-oracle-test dialog-agrees-with-luatex
  (dialog-program-agrees-p '("1" "2" ""))
  (dialog-program-agrees-p '("h" "h" "1" "h" "q"))
  (dialog-program-agrees-p '("i\\message{y}") :inserted "y")
  (dialog-program-agrees-p '("I" "\\message{y}") :inserted "y")
  (dialog-program-agrees-p '("?" "x"))
  (dialog-program-agrees-p '("h" "h" "?" "") :help "my help")
  (dialog-program-agrees-p '("?" "?" "") :help "my help"))

(define-oracle-test impossible-control-sequences-agree-with-luatex
  (let* ((before "\\directlua{local t = token.get_next() token.put_next(t)}\\neverdefined")
         (buffer (line-octets (concatenate 'string before "\\relax")))
         (run (lisptex.harness:run-engine
               (lisptex.harness:reference-engine)
               (format nil "~A~%~A\\relax~%\\end~%" *prelude* before)
               :interaction "nonstopmode")))
    (multiple-value-bind (terminal files code)
        (run-program '() +nonstop-mode+ '() nil
                     (lambda (p)
                       (setf (context-levels (printer-host p))
                             (list (make-token-context
                                    :type 4 :loc 1 :end 1
                                    :tokens (vector (lisptex.tokens:cs-token
                                                     lisptex.eqtb:+undefined-control-sequence+)))
                                   (make-line-context :name 22 :line 2 :buffer buffer
                                                      :loc (length before)
                                                      :limit (1- (length buffer)))
                                   (line-level "" "" :name 0)))
                       (undefined-control-sequence p)))
      (flet ((lines (text) (lisptex.harness:normalize
                            text :directory (lisptex.harness:run-directory run) :transcript t))
             (transcript (files) (cdr (assoc "main.log" files :test #'string=))))
        (true (search "\\IMPOSSIBLE." (lisptex.harness:run-terminal run)))
        (is equal (lines (lisptex.harness:run-terminal run)) (lines terminal))
        (is equal (lines (transcript (lisptex.harness:run-files run))) (lines (transcript files)))
        (is eql (lisptex.harness:run-code run) code)))))
