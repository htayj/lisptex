(in-package :lisptex.engine.tests)

(define-test parity)

(defmacro define-statement-family (name index statement-generator)
  `(define-family-test ,name
     (generator (list (,statement-generator) :min-length 1 :max-length 4))
     (lambda (statements) (family-program ,index statements))))

(define-statement-family macros 0 macro-statement)
(define-statement-family conditionals 1 condition-statement)
(define-statement-family expressions 2 expression-statement)
(define-statement-family registers 3 register-statement)
(define-statement-family csnames 4 csname-statement)
(define-statement-family groups 5 group-statement)
(define-statement-family token-lists 6 text-statement)
(define-statement-family files 7 file-statement)

(define-family-test mixed
  (generator (list (mixed-statement) :min-length 1 :max-length 6))
  #'mixed-program)

;;; Configurable limits (environment, --cnf-line, clamping, bad checks, overflows, wrapping, context, tracing)

(defparameter *limit-var-specs*
  #(("max_strings" 15000 (10 100000 250000 2097151 9999999))
    ("strings_free" 100 (10 100 500 2097151 9999999))
    ("buf_size" 3000 (100 500 1200 200000))
    ("nest_size" 50 (10 40 80 1000 4000 9000))
    ("max_in_open" 15 (2 6 12 600 999))
    ("param_size" 60 (5 60 120 20000 32767 99999))
    ("save_size" 4000 (100 600 1500 200000 500000 999999))
    ("stack_size" 300 (50 200 500 10000 50000 99999))
    ("dvi_buf_size" 16384 (100 800 1024 16384 65536 99992))
    ("hash_extra" 0 (0 5 50 5000 600000 2097151 9999999))
    ("pk_dpi" 72 (10 72 300 600 8000 99999))
    ("expand_depth" 10000 (100 500 10000))
    ("level_max" 0 (0 1 2 3 5 10))
    ("level_chr" 46 (42 43 46 62 126 200))))

(defparameter *bad-value-strings*
  #("-5" "-1" "0" "abc" "0x80" "2147483648" "99999999999" "  95" "105xyz"))

(defun pick-elt (seq n)
  (elt seq (mod n (length seq))))

(defun split-limit-delivery (pairs delivery)
  "Turn (NAME . VALUE) pairs into :ENVIRONMENT and :ARGUMENTS (--cnf-line) lists."
  (let ((env '())
        (args '()))
    (loop for (name . val) in pairs
          for i from 0
          for text = (if (stringp val) val (format nil "~D" val))
          do (ecase delivery
               (0 (push (format nil "~A=~A" name text) env))
               (1 (push (format nil "--cnf-line=~A=~A" name text) args))
               (2 (if (evenp i)
                      (push (format nil "~A=~A" name text) env)
                      (push (format nil "--cnf-line=~A=~A" name text) args)))
               (3 (push (format nil "~A=999" name) env)
                  (push (format nil "--cnf-line=~A=~A" name text) args))))
    (values (nreverse env) (nreverse args))))

(def-generator configurable-limit-case ()
  (generator (tuple (integer 0 10)
                    (integer 0 3)
                    (list (tuple (integer 0 13) (integer 0 20)) :min-length 1 :max-length 6)
                    (integer 0 20)
                    (integer 0 20)
                    (integer 0 20)
                    (integer 0 20))))

(defun valid-error-pair (a b)
  (let* ((err-choices #(45 46 55 65 79 100 150 255 300))
         (err (pick-elt err-choices a))
         (clamped (min err 255))
         (max-half (- clamped 15))
         (half (case (mod b 4)
                 (0 30)
                 (1 max-half)
                 (2 (min max-half (max 30 (truncate clamped 2))))
                 (t (+ 30 (mod (* b 17) (1+ (- max-half 30))))))))
    (values err half)))

(defun render-limit-case (spec)
  "Return (values source environment arguments inputs) for a generated configurable-limits case."
  (destructuring-bind (kind delivery extras p1 p2 p3 p4) spec
    (let ((pairs '())
          (inputs '())
          (source ""))
      (labels ((set-var (name value)
                 (setf pairs (remove name pairs :key #'car :test #'string=))
                 (push (cons name value) pairs))
               (add-random-safe-vars ()
                 (dolist (entry extras)
                   (destructuring-bind (idx choice) entry
                     (let* ((spec (aref *limit-var-specs* idx))
                            (name (first spec))
                            (vals (third spec)))
                       (set-var name (pick-elt vals choice)))))))
        (ecase kind
          (0
           (add-random-safe-vars)
           (let ((mpl (pick-elt #(60 61 65 79 80 93 120 200 1000 10000 2147483647) p1)))
             (multiple-value-bind (err half) (valid-error-pair p2 p3)
               (set-var "max_print_line" mpl)
               (set-var "error_line" err)
               (set-var "half_error_line" half)))
           (let* ((ascii (make-string (+ 65 (mod (* p4 13) 140)) :initial-element #\a))
                  (utf8 (apply #'concatenate 'string (make-list (+ 20 (mod p1 25)) :initial-element "é∀x"))))
             (setf source
                   (program
                    (list
                     "\\tracingstats=1 \\tracingonline=1"
                     (format nil "\\message{~A}" ascii)
                     (format nil "\\message{~A}" utf8)
                     (format nil "\\immediate\\write16{~A ~A}" ascii utf8)
                     (format nil "\\setbox0=\\hbox{\\mark{~A}}\\showboxbreadth=100 \\showboxdepth=10 \\showbox0 " ascii)
                     "\\tracingscantokens=1 \\scantokens{\\message{scan}}\\tracingscantokens=0"
                     (format nil "\\message{~A}\\shipout\\hbox{}" (make-string (+ 50 (mod p2 40)) :initial-element #\b))
                     "\\directlua{for _,k in ipairs({'max_strings','hash_extra','stack_size','nest_size','param_size','buf_size','save_size'}) do texio.write_nl('STAT '..k..'='..tostring(status[k])) end}")))))
          (1
           (let ((mpl (pick-elt #(60 68 79 120 400) p1)))
             (multiple-value-bind (err half) (valid-error-pair p2 p3)
               (set-var "max_print_line" mpl)
               (set-var "error_line" err)
               (set-var "half_error_line" half)))
           (let* ((left (make-string (+ 25 (mod (* p4 11) 120)) :initial-element #\L))
                  (right (make-string (+ 25 (mod (* p1 17) 120)) :initial-element #\R))
                  (mid (if (evenp p2) "é∀" "xy"))
                  (runaway (make-string (+ 60 (mod (* p3 19) 240)) :initial-element #\q)))
             (setf source
                   (program
                    (list
                     "\\tracingstats=1 \\errorcontextlines=5"
                     (format nil "\\def\\wrap#1{#1}\\wrap{~A~A\\undefinedcs ~A~A}" left mid mid right)
                     (format nil "\\def\\foo#1{}\\foo{~A~%\\par}" runaway))))))
          (2
           (let ((mpl (pick-elt #(60 79 120 500) p1))
                 (lmax (pick-elt #(0 1 2 3 5 10) p2))
                 (lchr (pick-elt #(42 43 46 62 126 200) p3)))
             (set-var "max_print_line" mpl)
             (set-var "level_max" lmax)
             (set-var "level_chr" lchr))
           (setf source
                 (program
                  (list
                   "\\tracingstats=1 \\tracingonline=1 \\tracingmacros=2"
                   "\\def\\a#1{\\b{#1}}\\def\\b#1{\\c{#1}}\\def\\c#1{\\d{#1}}\\def\\d#1{ok:#1}"
                   "\\a{hello}"
                   "\\everyeof{\\d{eof}}\\scantokens{\\a{in}}\\everyeof{}"
                   "\\tracingmacros=0"))))
          (3
           (set-var "stack_size" (pick-elt #(50 200 215 240) p1))
           (setf source (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%\\tracingstats=1~%\\def\\deep{\\deep x}\\deep~%\\end~%")))
          (4
           (set-var "nest_size" (pick-elt #(10 40 48 60) p1))
           (setf source (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%\\tracingstats=1~%\\def\\nest{\\hbox\\bgroup\\nest\\egroup}\\nest~%\\end~%")))
          (5
           (set-var "param_size" (pick-elt #(5 60 66 75) p1))
           (setf source (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%\\tracingstats=1~%\\def\\p#1#2#3{\\p{#1}{#2}{#3}x}\\p{a}{b}{c}~%\\end~%")))
          (6
           (set-var "save_size" (pick-elt #(100 600 640 700) p1))
           (setf source (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%\\tracingstats=1~%\\def\\s{\\begingroup\\advance\\count0 by 1 \\s\\endgroup}\\s~%\\end~%")))
          (7
           (set-var "max_in_open" (pick-elt #(2 6 8 11) p1))
           (setf source (program '("\\tracingstats=1" "\\def\\a{\\scantokens{\\a}}\\a"))))
          (8
           (set-var "expand_depth" (pick-elt #(1 2 5 15 40) p1))
           (setf source (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%\\tracingstats=1~%\\def\\n{\\number\\n}\\n~%\\end~%")))
          (9
           (let* ((raw-buf (pick-elt #(100 500 512 560 600) p1))
                  (eff-buf (max 500 raw-buf)))
             (set-var "buf_size" raw-buf)
             (cond ((evenp p2)
                    (let* ((delta (pick-elt #(-20 -3 -1 0 1 3 20) p3))
                           (trail (if (evenp p4) "" "    "))
                           (base-len (max 10 (- eff-buf 75 delta (length trail))))
                           (line (concatenate 'string (make-string base-len :initial-element #\x) trail)))
                      (setf inputs (list (cons "line.tex" (format nil "\\def\\tmp{~A}\\message{len}~%" line)))
                            source (format nil "\\catcode123=1 \\catcode125=2 \\tracingstats=1 \\input line.tex \\end~%"))))
                   (t
                    (let ((long (make-string (+ eff-buf 120) :initial-element #\z)))
                      (setf source
                            (program
                             (list
                              "\\tracingstats=1"
                              (if (evenp p3)
                                  (format nil "\\scantokens{\\def\\tmp{~A}}" long)
                                  (format nil "\\directlua{tex.print('\\\\def\\\\tmp{'..string.rep('z', ~D)..'}')}" (+ eff-buf 120)))
                              "\\directlua{texio.write_nl('BUFSIZE='..status.buf_size)}"))))))))
          (10
           (case (mod p1 3)
             (0
              (let ((all-vars #("max_strings" "strings_free" "buf_size" "nest_size" "max_in_open"
                                "param_size" "save_size" "stack_size" "dvi_buf_size" "error_line"
                                "half_error_line" "max_print_line" "hash_extra" "pk_dpi"
                                "expand_depth" "level_max" "level_chr")))
                (dotimes (k (1+ (mod p2 3)))
                  (let ((name (pick-elt all-vars (+ p3 (* k 5))))
                        (bad-val (pick-elt *bad-value-strings* (+ p4 (* k 3)))))
                    (when (and (string= name "buf_size") (string= bad-val "99999999999"))
                      (setf bad-val "-5"))
                    (set-var name bad-val))))
              (setf source
                    (program
                     '("\\tracingstats=1"
                       "\\directlua{for _,k in ipairs({'max_strings','hash_extra','stack_size','nest_size','param_size','buf_size','save_size'}) do texio.write_nl('STAT '..k..'='..tostring(status[k])) end}"))))
             (1
              (case (mod p2 7)
                (0 (set-var "half_error_line" 29))
                (1 (set-var "error_line" 44) (set-var "half_error_line" 30))
                (2 (set-var "error_line" 60) (set-var "half_error_line" 46))
                (3 (set-var "error_line" 300) (set-var "half_error_line" 241))
                (4 (set-var "max_print_line" 59))
                (5 (set-var "dvi_buf_size" 801))
                (t (set-var "half_error_line" 20) (set-var "max_print_line" 55) (set-var "dvi_buf_size" 803)))
              (setf source (format nil "\\relax\\end~%")))
             (t
              (set-var "max_print_line" "-7")
              (set-var "half_error_line" 25)
              (setf source (format nil "\\relax\\end~%")))))))
      (multiple-value-bind (env args) (split-limit-delivery (nreverse pairs) delivery)
        (values source env args inputs)))))

(defun limits-verdict (spec)
  (multiple-value-bind (source env args inputs) (render-limit-case spec)
    (let* ((comparison (harness:compare source :level 1 :timeout *program-timeout*
                                               :environment env :arguments args :inputs inputs))
           (reference (harness:comparison-reference comparison))
           (subject (harness:comparison-subject comparison)))
      (values (cond ((eq :timeout (harness:run-status reference)) :timed-out)
                    ((and (eq :signaled (harness:run-status reference))
                          (or (eq :signaled (harness:run-status subject))
                              (and (eq :exited (harness:run-status subject))
                                   (not (eql 0 (harness:run-code subject))))))
                     :crashed)
                    ((and (harness:clean-p comparison) (same-opaque-files-p comparison))
                     :agreed)
                    (t :diverged))
              comparison source env args))))

(defun check-limits-family (&key (trials (max *trials* 100)) (stream *standard-output*))
  (let ((tally (make-tally))
        (*random-state* (sb-ext:seed-random-state (+ *seed* (sxhash "CONFIGURABLE-LIMITS"))))
        (check-it:*size* 1000000)
        (check-it:*list-size* 6)
        (gen (generator (configurable-limit-case))))
    (dotimes (trial trials)
      (let ((spec (check-it:generate gen)))
        (incf (tally-programs tally))
        (multiple-value-bind (verdict comparison source env args) (limits-verdict spec)
          (ecase verdict
            (:agreed (incf (tally-agreed tally)))
            (:crashed (incf (tally-crashed tally)))
            (:timed-out (incf (tally-timed-out tally)))
            (:diverged
             (cond
               ((eq :diverged (limits-verdict spec))
                (incf (tally-diverged tally))
                (format stream "~&--- CONFIGURABLE-LIMITS env=~S args=~S~%" env args)
                (report-counterexample 'configurable-limits "counterexample" source comparison stream))
               (t (incf (tally-transient tally)))))))))
    (format stream "~&GATE CONFIGURABLE-LIMITS: programs=~D agreed=~D transient=~D diverged=~D timed-out=~D crashed=~D~%"
            (tally-programs tally) (tally-agreed tally)
            (tally-transient tally) (tally-diverged tally) (tally-timed-out tally)
            (tally-crashed tally))
    (finish-output stream)
    tally))

(define-test configurable-limits
  :parent parity
  (cond ((and *only-families*
              (not (member "CONFIGURABLE-LIMITS" *only-families* :test #'string=)))
         (skip "not among LISPTEX_ENGINE_FAMILIES"))
        ((engines-available-p)
         (is = 0 (tally-diverged (check-limits-family))))
        (t (skip "luatex or build/lisptex is not available"))))

(define-test format-does-not-carry-dumper-limits
  :parent parity
  (if (engines-available-p)
      (let* ((base (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (uiop:native-namestring
                                       (merge-pathnames "lisptex-fmt-limits-XXXXXX"
                                                        (uiop:temporary-directory))))))
             (ref-dir (merge-pathnames "ref/" base))
             (sub-dir (merge-pathnames "sub/" base))
             (dumper-env '("max_print_line=115" "error_line=105" "half_error_line=42"
                           "stack_size=500" "nest_size=75" "param_size=120" "save_size=1200"
                           "max_in_open=9" "buf_size=2000" "dvi_buf_size=2048"
                           "hash_extra=50000" "max_strings=150000" "expand_depth=400"
                           "level_max=4" "level_chr=43"))
             (dump-source
               (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%~
                            \\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                            \\count0=0 \\def\\mk{\\ifnum\\count0<400 \\advance\\count0 by 1 \\expandafter\\def\\csname x\\the\\count0\\endcsname{1}\\expandafter\\mk\\fi}\\mk~%~
                            \\dump~%"))
             (test-source
               (format nil "\\tracingstats=1 \\tracingonline=1 \\tracingmacros=2~%~
                            \\def\\a#1{\\b{#1}}\\def\\b#1{ok:#1}\\a{hi}~%~
                            \\tracingmacros=0~%~
                            \\message{~A}~%~
                            \\def\\wrap#1{#1}\\wrap{~A\\undefinedcs ~A}~%~
                            \\directlua{for _,k in ipairs({'max_strings','hash_extra','stack_size','nest_size','param_size','buf_size','save_size'}) do texio.write_nl('STAT '..k..'='..tostring(status[k])) end}~%~
                            \\end~%"
                       (make-string 140 :initial-element #\m)
                       (make-string 70 :initial-element #\L)
                       (make-string 70 :initial-element #\R))))
        (unwind-protect
             (progn
               (ensure-directories-exist ref-dir)
               (ensure-directories-exist sub-dir)
               (let ((ref-dump (harness:run-engine (harness:reference-engine) dump-source
                                                   :format :ini :arguments '("--jobname=myfmt")
                                                   :environment dumper-env))
                     (sub-dump (harness:run-engine (harness:subject-engine) dump-source
                                                   :format :ini :arguments '("--jobname=myfmt")
                                                   :environment dumper-env)))
                 (is = 0 (harness:run-code ref-dump))
                 (is = 0 (harness:run-code sub-dump))
                 (flet ((save-fmt (run dir)
                          (let ((data (cdr (assoc "myfmt.fmt" (harness:run-files run) :test #'string=))))
                            (true data)
                            (with-open-file (s (merge-pathnames "myfmt.fmt" dir)
                                               :direction :output :if-exists :supersede
                                               :element-type '(unsigned-byte 8))
                              (write-sequence (sb-ext:string-to-octets data :external-format :latin-1) s)))))
                   (save-fmt ref-dump ref-dir)
                   (save-fmt sub-dump sub-dir))
                 (dolist (loader-env
                          '(("max_print_line=65" "error_line=65" "half_error_line=35"
                             "stack_size=300" "nest_size=55" "param_size=80" "save_size=800"
                             "max_in_open=7" "buf_size=1200" "hash_extra=100000"
                             "max_strings=220000" "expand_depth=250" "level_max=2" "level_chr=42")
                            ("max_print_line=90" "error_line=80" "half_error_line=40"
                             "stack_size=400" "nest_size=60" "param_size=90" "save_size=900"
                             "max_in_open=8" "buf_size=1500" "hash_extra=0"
                             "max_strings=180000" "expand_depth=300" "level_max=0" "level_chr=46")))
                   (let ((comparison
                           (harness:compare test-source
                                            :level 1 :format "myfmt" :timeout 30
                                            :environment
                                            (list* (format nil "TEXFORMATS=~A:" (uiop:native-namestring ref-dir))
                                                   (format nil "LISPTEX_FORMATS=~A" (uiop:native-namestring sub-dir))
                                                   loader-env))))
                     (unless (harness:clean-p comparison)
                       (harness:report-comparison comparison))
                     (true (harness:clean-p comparison) "loader env ~S" loader-env)))))
          (uiop:delete-directory-tree base :validate t)))
      (skip "luatex or build/lisptex is not available")))
