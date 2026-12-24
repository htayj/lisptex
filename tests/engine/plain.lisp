(in-package :lisptex.engine.tests)

;;; The M6 plain TeX families. A program is a whole document: plain.tex is read (or the plain
;;; format is loaded), then fragments of plain-fragments.txt chosen by a list of atoms as in
;;; builder.lisp, then \bye. Pages are made by plain's output routine, so the transcript and the
;;; DVI file are compared. Every family exists twice: NAME reads plain.tex with --ini, NAME-FMT
;;; loads the format that each engine dumped itself.

(defparameter *plain-fragments*
  (read-fragments "tests/engine/builder-fragments.txt" "tests/engine/plain-fragments.txt"))

(defun plain-section (name)
  (or (gethash name *plain-fragments*) (error "no fragments ~A" name)))

(defun plain-fragment (name atom &optional (rotate 0))
  (destructuring-bind (i a b) atom
    (let ((numbers (list i a b)))
      (fill-fragment (pick (plain-section name) (nth (mod rotate 3) numbers))
                     (nth (mod (+ rotate 1) 3) numbers)
                     (nth (mod (+ rotate 2) 3) numbers)))))

(defparameter *plain-setup*
  '("\\tracingonline=1 \\showboxbreadth=100 \\showboxdepth=100 "))

(defvar *plain-format* nil
  "NIL while programs read plain.tex themselves, or the name of the format they are run with.")

(defun plain-program (lines)
  (format nil "~{~A~%~}"
          (append (unless *plain-format* '("\\input plain"))
                  *reserve-node-memory* *plain-setup* lines '("\\bye"))))

(defun plain-geometry (atom)
  "Small pages for three programs in four, so that a short program makes several pages."
  (destructuring-bind (i a b) atom
    (declare (ignore b))
    (if (zerop (mod i 4))
        ""
        (format nil "\\vsize=~Dpc \\hsize=~Dpc " (+ 12 (mod a 14)) (+ 18 (mod i 12))))))

(defun plain-filler (atom)
  "Nothing, a sentence or two sentences after a fragment."
  (destructuring-bind (i a b) atom
    (let ((sentences (plain-section "plain-filler")))
      (case (mod (+ i a b) 4)
        (0 "")
        (1 (fill-fragment (pick sentences a) a b))
        (t (format nil "~A ~A" (fill-fragment (pick sentences b) b a)
                   (fill-fragment (pick sentences (+ a i)) i b)))))))

(defun plain-body (sections atoms)
  "A paragraph for each atom: a fragment of one of SECTIONS and some text."
  (loop for atom in atoms
        collect (plain-fragment (pick sections (third atom)) atom)
        collect (plain-filler atom)
        collect ""))

(defun render-plain (sections atoms &key (tracing 6) (params 3))
  "One atom in PARAMS sets a parameter first; one program in TRACING shows the pages it ships."
  (let* ((count (min (floor (length atoms) params) (1- (length atoms))))
         (first (first atoms)))
    (plain-program
     (append (list (plain-geometry first))
             (and (zerop (mod (second first) tracing))
                  '("\\tracingoutput=1 \\showboxbreadth=10000 \\showboxdepth=10000 "))
             (loop for atom in (subseq atoms 0 count)
                   collect (plain-fragment "plain-params" atom))
             (list "")
             (plain-body sections (subseq atoms count))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *plain-families*
  '((plain-text #("plain-text"))
    (plain-math #("plain-math" "plain-math" "plain-text"))
    (plain-tables #("plain-tables" "plain-tables" "plain-text"))
    (plain-inserts #("plain-inserts" "plain-text" "plain-inserts"))
    (plain-pages #("plain-text" "plain-inserts" "plain-lists" "plain-text" "plain-math") :params 2)
    (plain-lists #("plain-lists" "plain-lists" "plain-text"))
    (plain-errors #("plain-errors" "plain-text" "plain-errors" "plain-math" "plain-errors"
                    "plain-tables" "plain-inserts"))
    (plain-tracing #("plain-tracing" "plain-text" "plain-tracing" "plain-math" "plain-lists")
     :tracing 2))))

;;; Formats. Each engine dumps plain.fmt into a directory of its own; TEXFORMATS leads the
;;; reference to its file and LISPTEX_FORMATS leads lisptex to the other.

(defvar *format-directories* nil)

(defun format-directory (name)
  (let ((directories (or *format-directories*
                         (setf *format-directories*
                               (let ((base (uiop:ensure-directory-pathname
                                            (sb-posix:mkdtemp
                                             (uiop:native-namestring
                                              (merge-pathnames "lisptex-formats-XXXXXX"
                                                               (uiop:temporary-directory)))))))
                                 (list (ensure-directories-exist
                                        (merge-pathnames "reference/" base))
                                       (ensure-directories-exist
                                        (merge-pathnames "lisptex/" base))))))))
    (sb-posix:setenv "TEXFORMATS"
                     (format nil "~A:" (uiop:native-namestring (first directories))) 1)
    (sb-posix:setenv "LISPTEX_FORMATS" (uiop:native-namestring (second directories)) 1)
    (ecase name
      (:reference (first directories))
      (:subject (second directories)))))

(defun dump-format (source name)
  "Let both engines run SOURCE, which ends in \\dump, as job NAME and keep their format files.
Returns the two runs, or NIL if an engine wrote no format."
  (let* ((harness:*read-limit* (* 64 1024 1024))
         (runs (loop for (engine . place) in (list (cons (harness:reference-engine) :reference)
                                                  (cons (harness:subject-engine) :subject))
                    for run = (harness:run-engine engine source
                                                  :arguments (list (format nil "--jobname=~A" name))
                                                  :timeout 60)
                    for format = (cdr (assoc (format nil "~A.fmt" name) (harness:run-files run)
                                             :test #'string=))
                    collect (and format
                                 (with-open-file (out (merge-pathnames (format nil "~A.fmt" name)
                                                                       (format-directory place))
                                                      :direction :output :if-exists :supersede
                                                      :external-format :latin-1)
                                   (write-string format out)
                                   run)))))
    (and (every #'identity runs) runs)))

(defun report-disagreement (family label source comparison stream)
  (if comparison
      (report-counterexample family label source comparison stream)
      (format stream "~&--- ~A ~A, an engine wrote no format:~%~A~&" family label source)))

(defvar *plain-format-ready* nil)

(defun plain-format-ready-p ()
  (or *plain-format-ready*
      (setf *plain-format-ready* (and (dump-format "\\input plain \\dump" "plain") t))))

(defun dump-statistics-line-p (line)
  "The lines of a dump that count LuaTeX's strings and memory words."
  (or (search " strings using " line)
      (search " memory locations dumped; current usage is " line)))

(defun dump-transcript (run name)
  (flet ((lines (text)
           (remove-if #'dump-statistics-line-p
                      (harness:normalize text :directory (harness:run-directory run)
                                              :transcript t))))
    (list (lines (harness:run-terminal run))
          (lines (cdr (assoc (format nil "~A.log" name) (harness:run-files run)
                             :test #'string=))))))

(define-test plain-dump-transcript
  (if (engines-available-p)
      (let ((runs (dump-format "\\input plain \\dump" "plain")))
        (true runs "both engines dump plain.fmt")
        (when runs
          (destructuring-bind (reference subject) runs
            (is equal (dump-transcript reference "plain") (dump-transcript subject "plain")))))
      (skip "luatex or build/lisptex is not available")))

;;; The check of a family, as CHECK-FAMILY but with the format of the run.

(defun plain-verdict (source)
  (let* ((comparison (harness:compare source :level 1 :timeout *program-timeout*
                                             :format (or *plain-format* :ini)))
         (reference (harness:comparison-reference comparison))
         (subject (harness:comparison-subject comparison)))
    (values (cond ((eq :timeout (harness:run-status reference)) :timed-out)
                  ((and (eq :signaled (harness:run-status reference))
                        (or (eq :signaled (harness:run-status subject))
                            (and (eq :exited (harness:run-status subject))
                                 (not (eql 0 (harness:run-code subject))))))
                   :crashed)
                  ((and (harness:clean-p comparison) (same-opaque-files-p comparison)) :agreed)
                  (t :diverged))
            comparison)))

(defun check-generated (family generator render verdict
                        &key (trials *trials*) (stream *standard-output*))
  "CHECK-FAMILY with the function VERDICT in place of the level 1 comparison with --ini."
  (let ((tally (make-tally))
        (*random-state* (sb-ext:seed-random-state (+ *seed* (sxhash (string family)))))
        (check-it:*size* 1000000)
        (check-it:*list-size* 6))
    (dotimes (trial trials)
      (let ((source (funcall render (check-it:generate generator))))
        (incf (tally-programs tally))
        (multiple-value-bind (outcome comparison) (funcall verdict source)
          (ecase outcome
            (:agreed (incf (tally-agreed tally)))
            (:crashed
             (incf (tally-crashed tally))
             (format stream "~&--- ~A reference killed by a signal:~%~A~&" family source))
            (:timed-out
             (incf (tally-timed-out tally))
             (format stream "~&--- ~A timed out after ~D s (subject: ~(~A~)):~%~A~&"
                     family *program-timeout*
                     (harness:run-status (harness:comparison-subject comparison)) source))
            (:diverged
             (cond
               ((eq :diverged (funcall verdict source))
                (incf (tally-diverged tally))
                (let ((shrunk (funcall render
                                       (check-it:shrink
                                        generator
                                        (lambda (value)
                                          (not (eq :diverged
                                                   (funcall verdict (funcall render value)))))))))
                  (multiple-value-bind (again shrunk-comparison) (funcall verdict shrunk)
                    (if (eq again :diverged)
                        (report-disagreement family "counterexample (shrunk)" shrunk
                                             shrunk-comparison stream)
                        (report-disagreement family "counterexample (not shrunk)" source
                                             comparison stream)))))
               (t (incf (tally-transient tally))
                  (report-disagreement family "transient disagreement" source comparison
                                       stream))))))))
    (format stream "~&GATE ~A: programs=~D agreed=~D transient=~D diverged=~D timed-out=~D crashed=~D~%"
            family (tally-programs tally) (tally-agreed tally)
            (tally-transient tally) (tally-diverged tally) (tally-timed-out tally)
            (tally-crashed tally))
    (finish-output stream)
    tally))

(defmacro define-plain-family (name sections &rest options)
  (let ((from-format (intern (format nil "~A-FMT" name))))
    `(progn
       (define-test ,name
         :parent parity
         (cond ((and *only-families*
                     (not (member ,(string name) *only-families* :test #'string=)))
                (skip "not among LISPTEX_ENGINE_FAMILIES"))
               ((engines-available-p)
                (is = 0 (tally-diverged
                         (check-generated
                          ',name (generator (page-atoms))
                          (lambda (parts) (render-plain ,sections (apply #'append parts) ,@options))
                          #'plain-verdict))))
               (t (skip "luatex or build/lisptex is not available"))))
       (define-test ,from-format
         :parent parity
         (cond ((and *only-families*
                     (not (member ,(string from-format) *only-families* :test #'string=)))
                (skip "not among LISPTEX_ENGINE_FAMILIES"))
               ((and (engines-available-p) (plain-format-ready-p))
                (let ((*plain-format* "plain"))
                  (is = 0 (tally-diverged
                           (check-generated
                            ',from-format (generator (page-atoms))
                            (lambda (parts)
                              (render-plain ,sections (apply #'append parts) ,@options))
                            #'plain-verdict)))))
               (t (skip "luatex or build/lisptex is not available, or no format was dumped")))))))

(macrolet ((define-all ()
             `(progn
                ,@(loop for (name sections . options) in *plain-families*
                        collect `(define-plain-family ,name ,sections ,@options)))))
  (define-all))

;;; Dump and load. A program is a list of atoms; each picks a line of the section "roundtrip",
;;; which has a piece of state to set up, " ||| " and the TeX that shows it. Both engines read
;;; plain.tex and the set-up pieces and dump a format; then both load their format and run the
;;; showing pieces, and those second runs are compared.

(defun roundtrip-pieces (atoms)
  (loop for atom in atoms
        for line = (plain-fragment "roundtrip" atom)
        for bar = (search " ||| " line)
        collect (subseq line 0 bar) into states
        collect (subseq line (+ bar 5)) into probes
        finally (return (values states probes))))

(defun roundtrip-verdict (atoms)
  (multiple-value-bind (states probes) (roundtrip-pieces atoms)
    (if (dump-format (format nil "\\input plain~%~{~A~%~}\\dump~%" states) "roundtrip")
        (let ((*plain-format* "roundtrip"))
          (plain-verdict (format nil "~{~A~%~}"
                                 (append *plain-setup* probes
                                         '("\\showhyphens{supercalifragilistic manuscript}"
                                           "\\showthe\\everyjob" "\\bye")))))
        (values :diverged nil))))

(defun roundtrip-source (atoms)
  (multiple-value-bind (states probes) (roundtrip-pieces atoms)
    (format nil "~{~A~%~}\\dump~%%%% then, from the format:~%~{~A~%~}" states probes)))

(define-test dump-load-roundtrip
  :parent parity
  (cond ((and *only-families* (not (member "DUMP-LOAD-ROUNDTRIP" *only-families* :test #'string=)))
         (skip "not among LISPTEX_ENGINE_FAMILIES"))
        ((engines-available-p)
         (let ((atoms-by-source (make-hash-table :test #'equal)))
           (is = 0 (tally-diverged
                    (check-generated
                     'dump-load-roundtrip (generator (builder-atoms))
                     (lambda (atoms)
                       (let ((source (roundtrip-source atoms)))
                         (setf (gethash source atoms-by-source) atoms)
                         source))
                     (lambda (source) (roundtrip-verdict (gethash source atoms-by-source))))))))
        (t (skip "luatex or build/lisptex is not available"))))

;;; The serializer of the format file on its own: what is read back is the same structure, with
;;; the sharing and the cycles of what was written.

(def-generator format-datum (depth)
  (if (zerop depth)
      (generator (or (integer) (string) (character)))
      (generator (or (integer)
                     (string)
                     (list (format-datum (1- depth)) :max-length 4)
                     (tuple (format-datum (1- depth)) (format-datum (1- depth)))))))

(defun serializer-roundtrip (datum)
  (lisptex.engine::deserialize (lisptex.engine::serialize datum '()) '()))

(defstruct format-probe (word 0 :type (signed-byte 32)) (next nil) (items #()))

(define-test format-serializer
  (let ((check-it:*num-trials* 200))
    (true (check-it:check-it (generator (format-datum 3))
                             (lambda (datum) (equalp datum (serializer-roundtrip datum))))))
  (let* ((shared (list 1 2 3))
         (table (make-hash-table :test 'equal))
         (words (make-array 5 :element-type '(unsigned-byte 32) :initial-contents '(1 1 1 7 0)))
         (probe (make-format-probe :word -5 :items (vector shared shared words 1.5d0 :key 'car)))
         (adjustable (make-array 4 :adjustable t :fill-pointer 2 :initial-element shared)))
    (setf (format-probe-next probe) probe
          (gethash "name" table) probe
          (gethash 'adjustable table) adjustable)
    (let* ((copy (serializer-roundtrip table))
           (probe-copy (gethash "name" copy))
           (items (format-probe-items probe-copy)))
      (is eq probe-copy (format-probe-next probe-copy))
      (is = -5 (format-probe-word probe-copy))
      (is eq (svref items 0) (svref items 1))
      (is equal '(1 2 3) (svref items 0))
      (is equalp words (svref items 2))
      (is equal '(unsigned-byte 32) (array-element-type (svref items 2)))
      (is = 1.5d0 (svref items 3))
      (is eq :key (svref items 4))
      (is eq 'car (svref items 5))
      (is = 2 (fill-pointer (gethash 'adjustable copy)))
      (is eq (svref items 0) (aref (gethash 'adjustable copy) 0))))
  (let ((external (list :host)))
    (is eq external
        (first (lisptex.engine::deserialize
                (lisptex.engine::serialize (list external 1) (list external))
                (list external))))))

;;; --file-line-error: errors at the top of a file, in an \input file, in \scantokens inside
;;; it, in a macro, in an alignment and at the end of the run, with and without plain.

(defparameter *file-line-programs*
  '(("\\catcode`\\{=1 \\catcode`\\}=2 \\catcode`\\#=6 "
     "\\undefinedone"
     "\\def\\m#1{\\undefinedtwo #1}\\m{x}"
     "\\input inner"
     "\\directlua{tex.enableprimitives('',{'scantokens'})}"
     "\\scantokens{\\undefinedthree}"
     "\\count1=x \\dimen0=1qq"
     "\\hbox to 1pt{\\vrule width 5pt}}"
     "\\errmessage{mine}"
     "\\directlua{tex.error('from lua')}"
     "\\directlua{error('lua fails')}"
     "\\end")
    ("\\input plain"
     "\\tracingonline=1 "
     "\\centerline{a\\par b}"
     "$a\\over b\\over c$ \\input inner"
     "\\halign{#\\cr a&b\\cr}"
     "\\footline={\\undefinedfour\\hfil}"
     "\\magnification=1200 text\\eject \\magnification=1300"
     "{\\bye")))

(define-test file-line-error
  (if (engines-available-p)
      (dolist (lines *file-line-programs*)
        (dolist (arguments '(("--file-line-error") ("--file-line-error" "--no-file-line-error")
                             ("--file-line-error" "--halt-on-error")))
          (let ((comparison (harness:compare
                             lines :level 1 :timeout 30 :arguments arguments
                             :inputs '(("inner.tex" "\\undefinedinner"
                                         "\\csname scantokens\\endcsname{\\undefineddeep}"
                                         "\\relax")))))
            (unless (harness:clean-p comparison)
              (format t "~&--- file-line-error ~S~%" arguments)
              (harness:report-comparison comparison))
            (true (harness:clean-p comparison)))))
      (skip "luatex or build/lisptex is not available")))

;;; Command line parameters win over those of the format: main_body sets them after load_fmt_file.

(define-test format-and-output-format
  (if (engines-available-p)
      (if (dump-format (format nil "\\input plain~%\\outputmode=1 \\draftmode=0~%\\dump~%") "pdfmode")
          (dolist (arguments '(("--output-format=dvi") ("--output-format=dvi" "--draftmode") ()))
            (let ((comparison (harness:compare
                               (list "\\showthe\\outputmode \\showthe\\draftmode"
                                     (if arguments "A page.\\bye" "\\end"))
                               :level 1 :timeout 30 :format "pdfmode" :arguments arguments)))
              (unless (harness:clean-p comparison)
                (format t "~&--- format-and-output-format ~S~%" arguments)
                (harness:report-comparison comparison))
              (true (harness:clean-p comparison))))
          (fail "no format was dumped"))
      (skip "luatex or build/lisptex is not available")))

;;; push_input stops at stack_size levels.

(defparameter *input-stack-programs*
  '(("\\catcode123=1 \\catcode125=2 \\everypar={\\advance\\count1 1 \\message{\\the\\count1}a\\par $ }"
     "x" "\\end")
    ("\\catcode123=1 \\catcode125=2 \\def\\a{\\advance\\count1 1 \\message{\\the\\count1}\\a x}"
     "\\a" "\\end")
    ("\\catcode123=1 \\catcode125=2 \\def\\a{\\advance\\count1 1 \\message{\\the\\count1}\\expandafter\\a\\romannumeral 1 }"
     "\\a" "\\end")))

(define-test input-stack-size
  (if (engines-available-p)
      (dolist (lines *input-stack-programs*)
        (let ((comparison (harness:compare lines :level 1 :timeout 60)))
          (unless (harness:clean-p comparison)
            (format t "~&--- input-stack-size~%")
            (harness:report-comparison comparison))
          (true (harness:clean-p comparison))))
      (skip "luatex or build/lisptex is not available")))

;;; --recorder: the files the engine itself opens, in the order it opens them.

(defparameter *recorded-programs*
  '(("\\catcode`\\{=1 \\catcode`\\}=2 "
     "\\input inner"
     "\\immediate\\openout3=side.aux \\immediate\\write3{x}\\immediate\\closeout3"
     "\\openin1=inner \\read1 to\\x \\closein1 \\openin2=absent "
     "\\font\\f=cmr17 \\font\\g=cmr17 at 5pt \\font\\h=nosuchfont "
     "\\openout5=late.out \\shipout\\hbox{\\f a}"
     "\\shipout\\hbox{\\openout6=later \\g b}"
     "\\input inner"
     "\\end")
    ("\\input plain"
     "\\newwrite\\w \\immediate\\openout\\w=notes.txt \\immediate\\write\\w{y}"
     "Text\\footnote*{\\input inner } and \\write\\w{z}\\vfill\\eject more"
     "\\bye")
    ("\\input plain"
     "\\input inner"
     "\\dump")))

(defun recorded-files (engine lines)
  (let* ((run (harness:run-engine engine lines :timeout 30 :arguments '("--recorder")
                                               :inputs '(("inner.tex" "\\relax"))))
         (text (cdr (assoc "main.fls" (harness:run-files run) :test #'string=)))
         (directory (string-right-trim "/" (namestring (harness:run-directory run)))))
    (and text
         (with-output-to-string (out)
           (loop with start = 0
                 for found = (search directory text :start2 start)
                 do (write-string text out :start start :end found)
                 while found
                 do (write-string "<DIR>" out)
                    (setf start (+ found (length directory))))))))

(define-test recorded-files
  (if (engines-available-p)
      (dolist (lines *recorded-programs*)
        (let ((reference (recorded-files (harness:reference-engine) lines)))
          (true (and reference (search "INPUT ./inner.tex" reference)))
          (is equal reference (recorded-files (harness:subject-engine) lines))))
      (skip "luatex or build/lisptex is not available")))
