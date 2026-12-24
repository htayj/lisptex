(in-package :lisptex.harness.tests)

(define-test gate :parent harness)

(defparameter *samples* '("macros.tex" "volatile.tex" "pages.tex"))

(defvar *stub* nil)

(defun call-with-stub (function)
  (let ((*stub* (subject-engine
                 (uiop:native-namestring
                  (asdf:system-relative-pathname "lisptex-harness" "tests/stub-engine.sh")))))
    (funcall function)))

(defun report-text (comparison)
  (with-output-to-string (output) (report-comparison comparison :stream output)))

(define-test reference-agrees-with-itself
  :parent gate
  (dolist (name *samples*)
    (dolist (level '(1 2))
      (let ((comparison (compare (sample name) :level level :subject (reference-engine))))
        (true (clean-p comparison) "~A at level ~D: ~A" name level (report-text comparison)))))
  (let ((comparison (compare (sample "pages.tex") :level 2 :subject (reference-engine))))
    (is equal '("main.aux" "main.dvi" "main.log" "main.nodes")
        (mapcar #'car (run-files (comparison-reference comparison))))))

(define-test latex-agrees-with-itself
  :parent gate
  (let* ((lualatex (reference-engine "lualatex"))
         (comparison (compare (sample "latex.tex") :level 2 :format nil :timeout 120
                                                   :reference lualatex :subject lualatex)))
    (true (clean-p comparison) "~A" (report-text comparison))
    (let ((files (run-files (comparison-reference comparison))))
      (is = 0 (run-code (comparison-reference comparison)))
      (true (assoc "main.aux" files :test #'string=))
      (is = 2 (count-matching "shipout "
                              (normalize (cdr (assoc "main.nodes" files :test #'string=))))))))

(define-test documents-run-under-every-format
  :parent gate
  (let ((source '("Office $x^2$" "\\bye")))
    (dolist (name '("ini-plain" "luatex" "luahbtex"))
      (dolist (level '(1 2))
        (let ((run (run-engine (reference-engine) source :level level :output :dvi
                                                         :format (find-document-format name))))
          (is = 0 (run-code run) "~A at level ~D: ~A" name level (run-terminal run))
          (true (assoc "main.dvi" (run-files run) :test #'string=)))))
    (is eq (find-document-format "none") nil)))

(define-test a-seed-pins-the-random-numbers
  :parent gate
  (flet ((number-with (&rest options)
           (apply #'run-engine (reference-engine) '("\\message{<\\the\\randomseed>}" "\\bye")
                  :format (find-document-format "luatex") options)))
    (dolist (level '(1 2))
      (true (search "<42>" (run-terminal (number-with :seed 42 :level level)))))
    (false (search "<42>" (run-terminal (number-with))))))

(define-test stub-gives-a-red-diff
  :parent gate
  (call-with-stub
   (lambda ()
     (dolist (name *samples*)
       (let ((comparison (compare (sample name) :subject *stub*)))
         (false (clean-p comparison))
         (is eq :exited (run-status (comparison-subject comparison)))
         (true (subsetp '("terminal" "main.log") (artifacts comparison) :test #'string=))
         (true (search "+! lisptex: the engine is not implemented yet." (report-text comparison)))))
     (true (member "side.out" (artifacts (compare (sample "macros.tex") :subject *stub*))
                   :test #'string=)))))

(defun render-messages (numbers)
  (append '("\\catcode`\\{=1 \\catcode`\\}=2")
          (mapcar (lambda (n) (format nil "\\immediate\\write16{\\number\\numexpr ~D*3\\relax}" n))
                  numbers)
          '("\\end")))

(define-test generated-inputs-agree-with-the-reference-itself
  :parent gate
  (true (check-parity (check-it:generator (list (integer -100 100))) #'render-messages
                      :trials 25 :subject (reference-engine))))

(define-test counterexamples-shrink
  :parent gate
  (let* ((altered (make-engine
                   :name "altered"
                   :command (list "sh" "-c"
                                  "grep -q 'write16{.number.numexpr 7\\*' main.tex && echo extra; exec luatex \"$@\""
                                  "sh")))
         (output (make-string-output-stream))
         (passed (let ((check-it:*list-size* 30))
                   (check-parity (check-it:generator (list (integer 5 9))) #'render-messages
                                 :trials 50 :subject altered :stream output)))
         (text (get-output-stream-string output)))
    (false passed)
    (true (search "+extra" text))
    (is = 1 (count-matching "\\immediate" (uiop:split-string (subseq text 0 (search "DIVERGED" text))
                                                             :separator '(#\Newline))))))

(define-test command-line-exit-status
  :parent gate
  (flet ((status (&rest arguments)
           (let ((*standard-output* (make-broadcast-stream))
                 (*error-output* (make-broadcast-stream)))
             (main arguments)))
         (path (name) (uiop:native-namestring (sample name))))
    (is = 0 (status "--self" (path "macros.tex")))
    (is = 1 (status "--subject=true" (path "macros.tex")))
    (is = 2 (status "--subject=no-such-engine" (path "macros.tex")))
    (is = 2 (status "--bogus" (path "macros.tex")))
    (is = 2 (status "no-such-file.tex"))
    (is = 2 (status))))
