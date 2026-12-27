(in-package :lisptex.engine.tests)

(defparameter *trials*
  (let ((text (uiop:getenvp "LISPTEX_ENGINE_TRIALS")))
    (if text (parse-integer text) 40))
  "Generated programs per family; the M1 gate run raises it through LISPTEX_ENGINE_TRIALS.")

(defparameter *seed* 20261223)

(defparameter *program-timeout*
  (let ((text (uiop:getenvp "LISPTEX_ENGINE_TIMEOUT")))
    (if text (parse-integer text) 20))
  "Seconds one engine may take for one generated program.")

(defparameter *only-families*
  (let ((text (uiop:getenvp "LISPTEX_ENGINE_FAMILIES")))
    (and text (uiop:split-string (string-upcase text) :separator ",")))
  "Names of the families to run, or NIL for all of them.")

(defun selected-p (name)
  (or (null *only-families*) (member name *only-families* :test #'string=)))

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

(defstruct tally
  (programs 0 :type fixnum)
  (agreed 0 :type fixnum)
  (transient 0 :type fixnum)
  (diverged 0 :type fixnum)
  (timed-out 0 :type fixnum)
  (crashed 0 :type fixnum))

(defun opaque-octets (run name octets)
  "OCTETS of the file NAME of RUN as they are compared: a PDF file without the /ID that depends
on the directory of the run."
  (if (uiop:string-suffix-p name ".pdf")
      (harness::mask-trailer-id (if (stringp octets)
                                    (map '(simple-array (unsigned-byte 8) (*)) #'char-code octets)
                                    octets)
                                (harness:run-directory run) name)
      octets))

(defun same-opaque-files-p (comparison)
  "True if the DVI and PDF files of both runs are the same octets; the harness only looks at
their presence."
  (let ((reference (harness:comparison-reference comparison))
        (subject (harness:comparison-subject comparison)))
    (loop for (name . octets) in (harness:run-files reference)
          always (or (not (or (uiop:string-suffix-p name ".dvi")
                              (uiop:string-suffix-p name ".pdf")))
                     (let ((other (cdr (assoc name (harness:run-files subject)
                                              :test #'string=))))
                       (and other
                            (equalp (opaque-octets reference name octets)
                                    (opaque-octets subject name other))))))))

(defvar *inputs* '()
  "Files a program reads besides itself: an alist of names and contents or pathnames.")

(defun verdict (source)
  "One of :AGREED, :DIVERGED, :TIMED-OUT or :CRASHED, with the comparison as second value. A
program is timed out when the reference does not finish in time, and crashed when a signal ends
the reference and the subject stops with a failure too; neither can be compared further. Where
the reference aborts (signal 6), the subject has to end with the exit code of an abort, 134."
  (let* ((arguments (if (consp source) (getf source :arguments) '()))
         (text (if (consp source) (getf source :source) source))
         (comparison (harness:compare text :level 1 :timeout *program-timeout*
                                           :inputs *inputs* :arguments arguments))
         (reference (harness:comparison-reference comparison))
         (subject (harness:comparison-subject comparison)))
    (values (cond ((eq :timeout (harness:run-status reference))
                   :timed-out)
                  ((and (eq :signaled (harness:run-status reference))
                        (or (eq :signaled (harness:run-status subject))
                            (and (eq :exited (harness:run-status subject))
                                 (if (eql 6 (harness:run-code reference))
                                     (eql 134 (harness:run-code subject))
                                     (not (eql 0 (harness:run-code subject)))))))
                   :crashed)
                  ((and (harness:clean-p comparison) (same-opaque-files-p comparison))
                   :agreed)
                  (t :diverged))
            comparison)))

(defun report-counterexample (family label source comparison stream)
  (format stream "~&--- ~A ~A:~%~A~&" family label source)
  (harness:report-comparison comparison :stream stream)
  (unless (same-opaque-files-p comparison)
    (format stream "== the DVI or PDF files differ~%")))

(defun check-family (family generator render &key (trials *trials*) (stream *standard-output*))
  "Compare TRIALS generated programs with the reference at level 1. A program diverges when it
disagrees twice in a row; it is then shrunk and printed. A disagreement that the rerun does not
reproduce is printed and counted as transient. Returns the tally."
  (let ((tally (make-tally))
        (*random-state* (sb-ext:seed-random-state (+ *seed* (sxhash (string family)))))
        (check-it:*size* 1000000)
        (check-it:*list-size* 6))
    (dotimes (trial trials)
      (let ((source (funcall render (check-it:generate generator))))
        (incf (tally-programs tally))
        (multiple-value-bind (verdict comparison) (verdict source)
          (ecase verdict
            (:agreed (incf (tally-agreed tally)))
            (:crashed
             (incf (tally-crashed tally))
             (format stream "~&--- ~A reference killed by signal ~D, subject ~(~A~) ~D:~%~A~&"
                     family (harness:run-code (harness:comparison-reference comparison))
                     (harness:run-status (harness:comparison-subject comparison))
                     (harness:run-code (harness:comparison-subject comparison)) source))
            (:timed-out
             (incf (tally-timed-out tally))
             (format stream "~&--- ~A timed out after ~D s (subject: ~(~A~)):~%~A~&"
                     family *program-timeout*
                     (harness:run-status (harness:comparison-subject comparison)) source))
            (:diverged
             (cond
               ((eq :diverged (verdict source))
                (incf (tally-diverged tally))
                (let ((shrunk (funcall render
                                       (check-it:shrink
                                        generator
                                        (lambda (value)
                                          (not (eq :diverged (verdict (funcall render value)))))))))
                  (multiple-value-bind (again shrunk-comparison) (verdict shrunk)
                    (if (eq again :diverged)
                        (report-counterexample family "counterexample (shrunk)" shrunk
                                               shrunk-comparison stream)
                        (report-counterexample family "counterexample (not shrunk)" source
                                               comparison stream)))))
               (t (incf (tally-transient tally))
                  (report-counterexample family "transient disagreement" source comparison
                                         stream))))))))
    (format stream "~&GATE ~A: programs=~D agreed=~D transient=~D diverged=~D timed-out=~D crashed=~D~%"
            family (tally-programs tally) (tally-agreed tally)
            (tally-transient tally) (tally-diverged tally) (tally-timed-out tally)
            (tally-crashed tally))
    (finish-output stream)
    tally))

(defmacro define-family-test (name generator render)
  `(define-test ,name
     :parent parity
     (cond ((and *only-families*
                 (not (member ,(string name) *only-families* :test #'string=)))
            (skip "not among LISPTEX_ENGINE_FAMILIES"))
           ((engines-available-p)
            (is = 0 (tally-diverged (check-family ',name ,generator ,render))))
           (t (skip "luatex or build/lisptex is not available")))))

(defun run-source (source)
  "Run SOURCE in process; return the exit code, the terminal text and the log text."
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (uiop:native-namestring
                                       (merge-pathnames "lisptex-engine-XXXXXX"
                                                        (uiop:temporary-directory)))))))
    (unwind-protect (lisptex.engine:run-string source :directory directory)
      (uiop:delete-directory-tree directory :validate t))))
