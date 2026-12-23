(in-package :lisptex.engine.tests)

(defparameter *trials*
  (let ((text (uiop:getenvp "LISPTEX_ENGINE_TRIALS")))
    (if text (parse-integer text) 40))
  "Generated programs per family; the M1 gate run raises it through LISPTEX_ENGINE_TRIALS.")

(defparameter *seed* 20261223)

(defparameter *preamble*
  '("\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 "
    "\\directlua{tex.enableprimitives('',tex.extraprimitives())}"))

(defun program (lines)
  (format nil "~{~A~%~}" (append *preamble* lines (list "\\end"))))

(defun pick (choices n)
  (elt choices (mod n (length choices))))

(defun engines-available-p ()
  (handler-case (progn (harness:run-engine (harness:reference-engine) "\\end" :timeout 20)
                       (harness:run-engine (harness:subject-engine) "\\end" :timeout 20)
                       t)
    (harness:engine-not-found () nil)))

(defun typeset-p (run)
  "True if the reference left the macro processor: it built a page or entered a paragraph."
  (let ((terminal (harness:run-terminal run)))
    (or (not (search "No pages of output." terminal))
        (search "horizontal mode" terminal))))

(defstruct tally
  (programs 0 :type fixnum)
  (agreed 0 :type fixnum)
  (out-of-scope 0 :type fixnum)
  (diverged 0 :type fixnum))

(defun verdict (source)
  "One of :AGREED, :OUT-OF-SCOPE or :DIVERGED, with the comparison as second value."
  (let ((comparison (harness:compare source :level 1 :timeout 30)))
    (values (cond ((harness:clean-p comparison) :agreed)
                  ((typeset-p (harness:comparison-reference comparison)) :out-of-scope)
                  (t :diverged))
            comparison)))

(defun report-divergence (family source stream)
  (multiple-value-bind (verdict comparison) (verdict source)
    (format stream "~&--- ~A counterexample (~(~A~) on rerun):~%~A~&" family verdict source)
    (harness:report-comparison comparison :stream stream)))

(defun check-family (family generator render &key (trials *trials*) (stream *standard-output*))
  "Compare TRIALS generated programs with the reference at level 1. Every diverging program is
shrunk and printed. Returns the tally."
  (let ((tally (make-tally))
        (*random-state* (sb-ext:seed-random-state (+ *seed* (sxhash (string family)))))
        (check-it:*size* 1000000)
        (check-it:*list-size* 6))
    (dotimes (trial trials)
      (let ((source (funcall render (check-it:generate generator))))
        (incf (tally-programs tally))
        (ecase (verdict source)
          (:agreed (incf (tally-agreed tally)))
          (:out-of-scope (incf (tally-out-of-scope tally)))
          (:diverged
           (incf (tally-diverged tally))
           (let ((shrunk (check-it:shrink
                          generator
                          (lambda (value)
                            (not (eq :diverged (verdict (funcall render value))))))))
             (report-divergence family (funcall render shrunk) stream))))))
    (format stream "~&GATE ~A: programs=~D agreed=~D out-of-scope=~D diverged=~D~%"
            family (tally-programs tally) (tally-agreed tally)
            (tally-out-of-scope tally) (tally-diverged tally))
    (finish-output stream)
    tally))

(defmacro define-family-test (name generator render)
  `(define-test ,name
     :parent parity
     (if (engines-available-p)
         (is = 0 (tally-diverged (check-family ',name ,generator ,render)))
         (skip "luatex or build/lisptex is not available"))))

(defun run-source (source)
  "Run SOURCE in process; return the exit code, the terminal text and the log text."
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (uiop:native-namestring
                                       (merge-pathnames "lisptex-engine-XXXXXX"
                                                        (uiop:temporary-directory)))))))
    (unwind-protect (lisptex.engine:run-string source :directory directory)
      (uiop:delete-directory-tree directory :validate t))))
