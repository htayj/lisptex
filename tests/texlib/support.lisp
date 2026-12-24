(in-package :lisptex.texlib.tests)

(defparameter *trials*
  (let ((text (uiop:getenvp "LISPTEX_TEXLIB_TRIALS")))
    (if text (parse-integer text) 12))
  "Generated programs per family; the M2 gate run raises it through LISPTEX_TEXLIB_TRIALS.")

(defparameter *seed* 20261223)

(defparameter *preamble*
  '("\\catcode`\\{=1 \\catcode`\\}=2 "
    "\\directlua{tex.enableprimitives('',tex.extraprimitives())}"
    "\\directlua{bs=string.char(92) pc=string.char(37) hs=string.char(35) nl=string.char(10) function show(...) local t = {} for i = 1, select(hs, ...) do t[i] = tostring((select(i, ...))) end texio.write_nl(table.concat(t, ' ')) end}"
    "\\catcode`\\#=6 "
    "\\def\\M{m}\\def\\N{42}\\def\\P#1{(#1)}\\countdef\\cA=7 \\dimendef\\dA=7 \\toksdef\\tA=7 "
    "\\initcatcodetable 1 \\savecatcodetable 2 "
    "\\begingroup\\catcode`\\z=12 \\catcode`\\$=3 \\catcode`\\M=13 \\savecatcodetable 3 \\endgroup"))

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
  (diverged 0 :type fixnum))

(defun same-opaque-files-p (comparison)
  "True if the DVI files of both runs are the same octets; the harness only looks at their
presence."
  (loop for (name . octets) in (harness:run-files (harness:comparison-reference comparison))
        always (or (not (uiop:string-suffix-p name ".dvi"))
                   (equalp octets
                           (cdr (assoc name (harness:run-files
                                             (harness:comparison-subject comparison))
                                       :test #'string=))))))

(defun verdict (source)
  "One of :AGREED or :DIVERGED, with the comparison as second value."
  (let ((comparison (harness:compare source :level 1 :timeout 60)))
    (values (if (and (harness:clean-p comparison) (same-opaque-files-p comparison))
                :agreed
                :diverged)
            comparison)))

(defun report-counterexample (family label source comparison stream)
  (format stream "~&--- ~A ~A:~%~A~&" family label source)
  (harness:report-comparison comparison :stream stream)
  (unless (same-opaque-files-p comparison)
    (format stream "== the DVI files differ~%")))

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
    (format stream "~&GATE ~A: programs=~D agreed=~D transient=~D diverged=~D~%"
            family (tally-programs tally) (tally-agreed tally)
            (tally-transient tally) (tally-diverged tally))
    (finish-output stream)
    tally))

(defmacro define-family-test (name generator render)
  `(define-test ,name
     :parent parity
     (if (engines-available-p)
         (is = 0 (tally-diverged (check-family ',name ,generator ,render)))
         (skip "luatex or build/lisptex is not available"))))
