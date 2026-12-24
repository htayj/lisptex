(in-package :lisptex.fontlib.tests)

(define-test lisptex-fontlib-suite)

(defparameter *fonts* '(("one" "cmr10" -1000) ("two" "cmti10" 786432) ("three" "cmex10" -1000)
                        ("four" "ptmr8t" -1000))
  "Control sequence, name and size of the fonts both sides load with \\font at first.")

(defun source-file (name)
  (uiop:native-namestring
   (asdf:system-relative-pathname "lisptex-fontlib" (concatenate 'string "tests/fontlib/" name))))

(defstruct bench
  "A luatex process and a Lua state with our libraries, which run the same programs one by one. Fonts
stay, so both start anew together."
  process directory table state library run (lines '()) (dead nil) (cases 0) (total 0)
  (fatal (make-hash-table :test 'equal)))

(defvar *bench*)
(defparameter *patience* 5 "Seconds luatex may take for one answer.")

;;; The reference

(defun reference-line (process)
  (handler-case (sb-ext:with-timeout *patience*
                  (read-line (sb-ext:process-output process) nil))
    (sb-ext:timeout () (sb-ext:process-kill process sb-posix:sigkill) nil)))

(defun start-reference (bench)
  (with-open-file (out (concatenate 'string (bench-directory bench) "case.tex")
                       :direction :output :if-exists :supersede)
    (format out "\\catcode`\\{=1 \\catcode`\\}=2 ~
\\directlua{tex.enableprimitives('',tex.extraprimitives())}
\\defaulthyphenchar=45 \\defaultskewchar=-1 \\adjustspacing=2 \\hbadness=10000
~:{\\font\\~a=~a ~[~*~:;~a~]
~}\\relax\\directlua{dofile('~a')}
\\end~%"
            (loop for (cs name size) in *fonts*
                  collect (list cs name (if (= size -1000) 0 1)
                                (format nil "at ~dsp" size)))
            (source-file "server.lua")))
  (setf (bench-process bench)
        (sb-ext:run-program "luatex" '("--ini" "--interaction=nonstopmode" "case.tex")
                            :search t :wait nil :input :stream :output :stream :error nil
                            :directory (bench-directory bench) :external-format :latin-1
                            :environment (list* (format nil "FONTLIB_CASE=~a" (source-file "case.lua"))
                                                "max_print_line=10000" "MKTEXTFM=0"
                                                (sb-ext:posix-environ))))
  (loop for line = (reference-line (bench-process bench))
        until (equal line "ready")
        do (unless line (error "luatex did not start"))))

(defun stop-reference (bench)
  (let ((process (bench-process bench)))
    (when process
      (when (sb-ext:process-alive-p process) (sb-ext:process-kill process sb-posix:sigkill))
      (sb-ext:process-wait process)
      (sb-ext:process-close process)
      (setf (bench-process bench) nil))))

(defun fatal-line (line)
  "What LuaTeX printed for a fatal error in the words our side uses."
  (when (eql 0 (search "! error:  (" line))
    (let ((end (position #\) line)))
      (format nil "fatal ~a:~a" (subseq line 11 end) (subseq line (+ end 2))))))

(defun reference-transcript (source)
  (let ((process (bench-process *bench*)) (lines '()))
    (format (sb-ext:process-input process) "~d~%~a" (length source) source)
    (finish-output (sb-ext:process-input process))
    (loop
      (let ((line (reference-line process)))
        (cond ((null line)
               (sb-ext:process-wait process)
               (push (format nil "luatex died: ~a" (sb-ext:process-exit-code process)) lines)
               (setf (bench-dead *bench*) t)
               (return))
              ((fatal-line line)
               (push (fatal-line line) lines)
               (incf (gethash (fatal-line line) (bench-fatal *bench*) 0))
               (setf (bench-dead *bench*) t)
               (return))
              ((string= line "done") (return))
              ((string= line ""))
              (t (push line lines)))))
    (nreverse lines)))

;;; Our side

(defclass test-table (font-table)
  ((names :initform '() :accessor table-names)
   (current :initform 0 :accessor current-font)))

(defun kpsewhich (name)
  (let ((path (string-trim '(#\Newline)
                           (uiop:run-program (list "kpsewhich" name) :output :string
                                                                     :ignore-error-status t))))
    (and (plusp (length path)) path)))

(defvar *files* (make-hash-table :test 'equal))

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun local-file (name) (concatenate 'string (bench-directory *bench*) name))

(defun font-file (kind name)
  "The octets of a font file of the bench or of TeX Live."
  (let ((key (cons kind name)))
    (multiple-value-bind (octets known) (gethash key *files*)
      (cond
        (known octets)
        ((and (eq kind :virtual) (probe-file (local-file (concatenate 'string name ".vf"))))
         (file-octets (local-file (concatenate 'string name ".vf"))))
        (t
          (setf (gethash key *files*)
                (let ((path (some (lambda (type) (kpsewhich (format nil "~a.~a" name type)))
                                  (ecase kind (:metrics '("ofm" "tfm")) (:virtual '("ovf" "vf"))))))
                  (and path (file-octets path)))))))))

(defun octets-text (octets) (map 'string #'code-char octets))
(defun latin-1 (text) (octets-text (lisptex.fontlib::encode-text text)))

(defun note-line (line)
  (unless (bench-dead *bench*) (push line (bench-lines *bench*))))

(defmethod read-font-data ((table test-table) kind name) (font-file kind name))
(defmethod default-hyphen-char ((table test-table)) 45)
(defmethod default-skew-char ((table test-table)) -1)
(defmethod named-font ((table test-table) name)
  (cdr (assoc (octets-text name) (table-names table) :test #'string=)))
(defmethod font-warning ((table test-table) tag message)
  (note-line (format nil "warning ~a: ~a" tag (latin-1 message))))
(defun stop-case (tag message)
  "End the program as a fatal error ends luatex."
  (note-line (format nil "fatal ~a: ~a" tag (latin-1 message)))
  (setf (bench-dead *bench*) t)
  (lua:lua-raise "stop"))

(defmethod font-fatal-error ((table test-table) tag message) (stop-case tag message))

(defun start-subject (bench)
  (let* ((state (lua:make-lua-state))
         (library (nodelib:open-node-library state :first-number 1000
                                             :hooks (list :fatal-error #'stop-case
                                                          :warning (constantly nil))))
         (table (make-instance 'test-table :node-library library)))
    (setf (bench-state bench) state
          (bench-library bench) library
          (bench-table bench) table)
    (open-font-library table state)
    (nodelib:wire-packer library (pack:make-packer :fonts table :hbadness 10000 :adjust-spacing 2
                                                   :hpack-quality (constantly nil)))
    (nodelib:wire-shaper library (shape:make-shaper :find-font (shaper-font table)))
    (loop for (cs name size) in *fonts*
          do (push (cons cs (load-font table name size)) (table-names table)))
    (lua:lua-load-file state (source-file "case.lua"))
    (lua:lua-push-function state (lambda (state)
                                   (note-line (octets-text (lua:lua-to-bytes state 1)))
                                   0))
    (lua:lua-pcall state 1 1)
    (lua:lua-set-global state "tools")
    (lua:lua-eval state "execute = tools.execute")))

(defun stop-subject (bench)
  (when (bench-table bench)
    (close-font-library (bench-table bench))
    (nodelib:close-node-library (bench-library bench))
    (lua:close-lua-state (bench-state bench))
    (setf (bench-table bench) nil)))

(defun subject-transcript (source)
  (setf (bench-lines *bench*) '() (bench-dead *bench*) nil)
  (handler-case (lua:lua-call-global (bench-state *bench*) "execute" (lua:lua-octets source))
    (lua:lua-condition (condition)
      (note-line (format nil "stopped: ~a" condition))))
  (loop for line in (reverse (bench-lines *bench*))
        append (remove "" (uiop:split-string line :separator '(#\Newline)) :test #'string=)))

;;; Both

(defparameter *cases-per-run* 100)

(defun restart-bench (bench)
  (stop-reference bench)
  (stop-subject bench)
  (start-reference bench)
  (start-subject bench)
  (setf (bench-cases bench) 0 (bench-dead bench) nil))

(defun call-with-bench (function)
  (let ((base (string-right-trim "/" (uiop:native-namestring (uiop:temporary-directory)))))
    (let* ((directory (concatenate 'string (sb-posix:mkdtemp (concatenate 'string base "/fontlib-XXXXXX"))
                                   "/"))
           (*bench* (make-bench :directory directory)))
      (unwind-protect
           (progn (restart-bench *bench*) (funcall function))
        (stop-reference *bench*)
        (stop-subject *bench*)
        (sb-ext:delete-directory directory :recursive t)))))

(defmacro with-bench (&body body) `(call-with-bench (lambda () ,@body)))

(defun warning-line-p (line) (eql 0 (search "warning " line)))

(defun in-any-order (lines)
  "LINES with runs of warnings sorted, and without those before a fatal error: LuaTeX visits
characters in the order of a hash table with a random seed."
  (loop while lines
        for run = (loop while (and lines (warning-line-p (first lines))) collect (pop lines))
        for line = (pop lines)
        append (if (and line (eql 0 (search "fatal " line))) '() (sort run #'string<))
        when line collect line))

(defun transcripts (source)
  "What luatex and we print for the program SOURCE."
  (when (or (bench-dead *bench*) (>= (bench-cases *bench*) *cases-per-run*))
    (restart-bench *bench*))
  (incf (bench-cases *bench*))
  (incf (bench-total *bench*))
  (let* ((reference (reference-transcript source)) (dead (bench-dead *bench*))
         (subject (subject-transcript source)))
    (setf (bench-dead *bench*) (or dead (bench-dead *bench*)))
    (values (in-any-order reference) (in-any-order subject))))

(defun show-difference (reference subject)
  (let ((position (mismatch reference subject :test #'string=)))
    (when position
      (format t "~{    ~a~%~}  luatex:  ~a~%  lisptex: ~a~%"
              (subseq reference (max 0 (- position 6)) position)
              (nth position reference) (nth position subject)))))

(defun agrees-p (source &optional show)
  "Whether both sides print the same. With SHOW, print the first difference."
  (multiple-value-bind (reference subject) (transcripts source)
    (or (equal reference subject)
        (progn (when show (show-difference reference subject)) nil))))

(defun report-divergence (source)
  (restart-bench *bench*)
  (multiple-value-bind (reference subject) (transcripts source)
    (format t "~&~:[differs~;does not fail on its own~]:~%~a~%" (equal reference subject) source)
    (show-difference reference subject)
    (finish-output)))

(defun agrees (source)
  "A check of one fixed program, which starts from fresh engines."
  (restart-bench *bench*)
  (or (agrees-p source) (progn (report-divergence source) nil)))
