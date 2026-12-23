(in-package :lisptex.harness)

(defparameter *usage*
  "Usage: diff.sh [OPTION]... FILE.tex...

Run the reference luatex and lisptex on each file and compare the results.

   --level=N            1 (default): status, terminal, log, .aux and \\write files
                        2: also the shipped-out node lists
   --self               compare the reference with itself
   --reference=COMMAND  default $LISPTEX_REFERENCE or luatex
   --subject=COMMAND    default $LISPTEX or build/lisptex
   --fmt=NAME           use a format instead of --ini; 'default' lets the engine choose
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
  (let ((number (ignore-errors (parse-integer value))))
    (if (and number (if choices (member number choices) (plusp number)))
        number
        (usage-error "bad value for --~A: ~A" name value))))

(defun parse-command-line (arguments)
  (let ((options '()) (files '()) (self nil) (reference nil) (subject nil) (limit 60))
    (dolist (argument arguments)
      (if (not (uiop:string-prefix-p "--" argument))
          (push (input-pathname argument) files)
          (let* ((equals (position #\= argument))
                 (name (subseq argument 2 equals))
                 (value (if equals (subseq argument (1+ equals)) "")))
            (flet ((is (candidate) (string= name candidate)))
              (cond ((is "level") (setf (getf options :level) (parse-number name value '(1 2))))
                    ((is "timeout") (setf (getf options :timeout) (parse-number name value nil)))
                    ((is "fmt") (setf (getf options :format)
                                      (if (string= value "default") nil value)))
                    ((is "input")
                     (let ((path (input-pathname value)))
                       (push (cons (subseq value (1+ (or (position #\/ value :from-end t) -1))) path)
                             (getf options :inputs))))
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
                     :subject (if self reference (subject-engine subject))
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
