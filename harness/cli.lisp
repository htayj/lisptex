(in-package :lisptex.harness)

(defparameter *usage*
  "Usage: diff.sh [OPTION]... FILE.tex...

Run the reference luatex and lisptex on each file and compare the results.

   --level=N            1 (default): status, terminal, log, .aux and \\write files
                        2: also the shipped-out node lists
                        3: as 1, and the PDF and DVI files
   --accept=VERDICT     at level 3, the worst verdict that is no divergence: identical,
                        same-structure (default) or same-pixels
   --self               compare the reference with itself
   --reference=COMMAND  default $LISPTEX_REFERENCE or luatex
   --subject=COMMAND    default $LISPTEX or build/lisptex
   --fmt=NAME           use a format instead of --ini; 'default' lets the engine choose
   --format=NAME        run the format as TeX Live does: luatex, luahbtex, lualatex, luahblatex or
                        lualatex-dev; lisptex gets --engine, --progname and --fmt.
                        ini-plain: no format file, --ini and \\input plain first
   --pdf, --dvi         choose the output format
   --synctex=N          pass --synctex=N to both engines
   --passes=N           rerun up to N times, until the auxiliary files are stable
   --tool=NAME          run NAME between passes (biber, bibtex, bibtex8, makeindex, makeglossaries)
   --tool-timeout=SEC   seconds before a tool is killed; default 60
   --jobname=NAME       set --jobname=NAME on both engines (default main)
   --output-directory=D set --output-directory=D on both engines and tools
   --shell-escape       pass --shell-escape to both engines
   --shell-restricted   pass --shell-restricted to both engines
   --no-shell-escape    pass --no-shell-escape to both engines
   --no-cache           always run the reference
   --refresh            run the reference and replace its entry in the cache
   --pictures=DIR       where pictures of differing pages go; default a new directory
   --input=FILE         copy FILE next to the document; may be repeated
   --timeout=SECONDS    default 30
   --full               do not truncate diffs
   --keep               keep the run directories and print their paths

Exit status: 0 no divergence, 1 divergence, 2 usage or setup error.
")

(define-condition usage-error (error)
  ((message :initarg :message :reader usage-message))
  (:report (lambda (condition stream) (write-string (usage-message condition) stream))))

(defun usage-error (control &rest arguments)
  (error 'usage-error :message (apply #'format nil control arguments)))

(defun input-pathname (name)
  (or (uiop:file-exists-p (uiop:parse-native-namestring name))
      (usage-error "no such file: ~A" name)))

(defun parse-number (name value choices)
  (let ((number (handler-case (parse-integer value)
                  (parse-error () nil))))
    (if (and number (if choices (member number choices) (plusp number)))
        number
        (usage-error "bad value for --~A: ~A" name value))))

(defun parse-verdict (value)
  (or (find value *verdicts* :test #'string-equal)
      (usage-error "unknown verdict ~A" value)))

(defun picture-directory (value)
  (string-right-trim
   "/" (uiop:native-namestring
        (truename (ensure-directories-exist
                   (native (string-right-trim "/" (uiop:native-namestring
                                                   (merge-pathnames (uiop:parse-native-namestring value)
                                                                    (uiop:getcwd))))
                           ""))))))

(defun rename-engine (engine name)
  "A copy of ENGINE whose runs are never taken from the reference cache."
  (let ((copy (copy-engine engine)))
    (setf (engine-name copy) name)
    copy))

(defun parse-command-line (arguments)
  (let ((options '()) (files '()) (self nil) (reference nil) (subject nil) (limit 60)
        (cache :use))
    (dolist (argument arguments)
      (if (not (uiop:string-prefix-p "--" argument))
          (push (input-pathname argument) files)
          (let* ((equals (position #\= argument))
                 (name (subseq argument 2 equals))
                 (value (if equals (subseq argument (1+ equals)) "")))
            (flet ((is (candidate) (string= name candidate)))
              (cond ((is "level") (setf (getf options :level) (parse-number name value '(1 2 3))))
                    ((is "timeout") (setf (getf options :timeout) (parse-number name value nil)))
                    ((is "fmt") (setf (getf options :format)
                                      (if (string= value "default") nil value)))
                    ((is "input")
                     (let ((path (input-pathname value)))
                       (push (cons (subseq value (1+ (or (position #\/ value :from-end t) -1))) path)
                             (getf options :inputs))))
                    ((is "accept") (setf (getf options :accept) (parse-verdict value)))
                    ((is "format")
                     (setf (getf options :format)
                           (or (find-document-format value) (usage-error "unknown format ~A" value))))
                    ((is "pdf") (setf (getf options :output) :pdf))
                    ((is "dvi") (setf (getf options :output) :dvi))
                    ((is "synctex")
                     (let ((n (handler-case (parse-integer value) (parse-error () nil))))
                       (unless n (usage-error "bad value for --synctex: ~A" value))
                       (setf (getf options :arguments)
                             (append (getf options :arguments)
                                     (list (format nil "--synctex=~D" n))))))
                    ((is "passes") (setf (getf options :passes) (parse-number name value nil)))
                    ((is "tool")
                     (handler-case
                         (let ((spec (parse-tool-spec value)))
                           (setf (getf options :tools)
                                 (append (getf options :tools) (list spec))))
                       (error (condition) (usage-error "~A" condition))))
                    ((is "tool-timeout")
                     (setf (getf options :tool-timeout) (parse-number name value nil)))
                    ((is "jobname") (setf (getf options :jobname) value))
                    ((is "output-directory") (setf (getf options :output-directory) value))
                    ((or (is "shell-escape") (is "shell-restricted") (is "no-shell-escape"))
                     (setf (getf options :arguments)
                           (append (getf options :arguments) (list (concatenate 'string "--" name)))))
                    ((is "no-cache") (setf cache nil))
                    ((is "refresh") (setf cache :refresh))
                    ((is "pictures") (setf *picture-directory* (picture-directory value)))
                    ((is "keep") (setf (getf options :keep) t))
                    ((is "self") (setf self t))
                    ((is "reference") (setf reference value))
                    ((is "subject") (setf subject value))
                    ((is "full") (setf limit nil))
                    (t (usage-error "unknown option ~A" argument)))))))
    (unless files (usage-error "no input file"))
    (let ((reference (reference-engine reference)))
      (values (nreverse files)
              (list* :reference reference
                     :subject (if self (rename-engine reference "itself") (subject-engine subject))
                     :cache cache
                     options)
              limit))))

(defun compare-files (files options limit)
  (let ((diverged 0))
    (dolist (file files)
      (let ((comparison (apply #'compare file options)))
        (format t "~&~A: " (uiop:native-namestring file))
        (report-comparison comparison :limit limit)
        (when (getf options :keep)
          (format t "kept ~A~%     ~A~%"
                  (run-directory (comparison-reference comparison))
                  (run-directory (comparison-subject comparison))))
        (unless (clean-p comparison) (incf diverged))))
    (format t "~D file~:P, ~D diverged~%" (length files) diverged)
    (if (zerop diverged) 0 1)))

(defun main (&optional (arguments (uiop:command-line-arguments)))
  "Compare the files named on the command line and return the exit status."
  (if (member "--help" arguments :test #'string=)
      (progn (write-string *usage*) 0)
      (handler-case
          (multiple-value-bind (files options limit) (parse-command-line arguments)
            (compare-files files options limit))
        (usage-error (condition)
          (format *error-output* "~A~2%~A" condition *usage*)
          2)
        (error (condition)
          (format *error-output* "harness error: ~A~%" condition)
          2))))
