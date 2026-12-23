(in-package #:lisptex.kpse.tests)

(defun strip-one-newline (s)
  (let ((len (length s)))
    (cond
      ((and (>= len 2)
            (char= (char s (- len 2)) #\Return)
            (char= (char s (- len 1)) #\Newline))
       (subseq s 0 (- len 2)))
      ((and (>= len 1)
            (char= (char s (- len 1)) #\Newline))
       (subseq s 0 (- len 1)))
      (t s))))

(defun split-lines-exact (s)
  (let ((trimmed (strip-one-newline s)))
    (if (zerop (length trimmed))
        nil
        (let ((lines nil)
              (start 0)
              (len (length trimmed)))
          (loop for i from 0 below len
                when (char= (char trimmed i) #\Newline)
                  do (let ((end (if (and (> i start)
                                         (char= (char trimmed (1- i)) #\Return))
                                    (1- i)
                                    i)))
                       (push (subseq trimmed start end) lines)
                       (setf start (1+ i)))
                finally (push (subseq trimmed start len) lines))
          (nreverse lines)))))

(defun split-n-lines-exact (s count)
  (let ((trimmed (strip-one-newline s))
        (lines nil)
        (start 0))
    (dotimes (k (1- count))
      (let ((nl (position #\Newline trimmed :start start)))
        (if nl
            (progn
              (push (subseq trimmed start
                            (if (and (> nl start)
                                     (char= (char trimmed (1- nl)) #\Return))
                                (1- nl)
                                nl))
                    lines)
              (setf start (1+ nl)))
            (progn
              (push (subseq trimmed start) lines)
              (setf start (length trimmed))))))
    (push (subseq trimmed start) lines)
    (nreverse lines)))

(defun run-kpsewhich (args &key env-alist unset-vars)
  (let ((cmd (append (list "env")
                     (loop for u in unset-vars
                           nconc (list "-u" u))
                     (loop for (k . v) in env-alist
                           collect (format nil "~A=~A" k v))
                     (list "kpsewhich")
                     args)))
    (multiple-value-bind (stdout stderr code)
        (uiop:run-program cmd
                          :output :string
                          :error-output :string
                          :ignore-error-status t)
      (values stdout stderr code))))

(define-test (kpse-suite oracle-random-variable-expressions)
  (let ((*num-trials* 60)
        (*recursive-bias-decay* 1.35)
        (*bias-sensitivity* 1.5))
    (true
     (check-it
      (generator (gen-cnf-scenario))
      (lambda (sc)
        (with-temp-dir (tmp)
          (let ((cnf-dirs nil))
            (loop for stmts in (cnf-scenario-files sc)
                  for idx from 0
                  for dir = (format nil "~A/c~D" tmp idx)
                  do (write-string-to-file (format nil "~A/texmf.cnf" dir)
                                           (render-cnf-file stmts))
                     (push dir cnf-dirs))
            (let* ((cnf-path (format nil "~{~A~^:~}" (nreverse cnf-dirs)))
                   (dedup-env (let ((ht (make-hash-table :test #'equal))
                                    (keys nil))
                                (dolist (b (cnf-scenario-env-bindings sc))
                                  (destructuring-bind (v prog vtree) b
                                    (let ((val (render-var-expr vtree)))
                                      (when (plusp (length val))
                                        (let ((k (if prog
                                                     (format nil "~A_~A" v prog)
                                                     v)))
                                          (unless (nth-value 1 (gethash k ht))
                                            (push k keys))
                                          (setf (gethash k ht) val))))))
                                (loop for k in (nreverse keys)
                                      collect (cons k (gethash k ht)))))
                   (full-env (append `(("TEXMFCNF" . ,cnf-path)
                                       ("HOME" . ,(cnf-scenario-home sc))
                                       ("KPATHSEA_WARNING" . "0"))
                                     dedup-env))
                   (unset '("V0" "V1" "V2" "V3" "V4"
                            "V0_luatex" "V1_luatex" "V2_luatex" "V3_luatex" "V4_luatex"
                            "V0_lualatex" "V1_lualatex" "V2_lualatex" "V3_lualatex" "V4_lualatex"
                            "V0_pdftex" "V1_pdftex" "V2_pdftex" "V3_pdftex" "V4_pdftex"
                            "UNDEF_KPSE_VAR" "KPSE_DOT"))
                   (progname (cnf-scenario-progname sc))
                   (qvar (cnf-scenario-query-var sc))
                   (qexpr (render-var-expr (cnf-scenario-query-expr sc)))
                   (kpse (make-kpse "kpsewhich" progname
                                    :isolated-env-p t
                                    :env full-env)))
              (kpse-init-prog kpse (string-upcase progname) 600 nil)
              (let ((stdout (run-kpsewhich
                             (list (format nil "-progname=~A" progname)
                                   (format nil "-expand-var=~A" qexpr)
                                   (format nil "-expand-braces=~A" qexpr)
                                   (format nil "-var-value=~A" qvar)
                                   (format nil "-var-brace-value=~A" qvar))
                             :env-alist full-env
                             :unset-vars unset)))
                (destructuring-bind (orc-ev orc-eb orc-vv orc-vbv)
                    (split-n-lines-exact stdout 4)
                  (and (string= (kpse-expand-var kpse qexpr) orc-ev)
                       (string= (kpse-expand-braces kpse qexpr) orc-eb)
                       (string= (or (kpse-var-value kpse qvar) "") orc-vv)
                       (string= (or (kpse-var-brace-value kpse qvar) "") orc-vbv))))))))))))

(define-test (kpse-suite oracle-all-formats-show-path)
  (dolist (progname '("lualatex" "luatex" "pdftex" "kpsewhich"))
    (let ((kpse (make-kpse "kpsewhich" progname :engine "luatex")))
      (kpse-init-prog kpse (string-upcase progname) 600 nil)
      (dolist (finfo (list-formats))
        (let* ((fname (format-info-name finfo))
               (ours (kpse-show-path kpse fname))
               (orc (strip-one-newline
                     (run-kpsewhich (list (format nil "-progname=~A" progname)
                                          "-engine=luatex"
                                          (format nil "-show-path=~A" fname))))))
          (is string= orc ours
              "show-path mismatch for progname=~A format=~A" progname fname))))))

(define-test (kpse-suite oracle-texlive-sampled-files)
  (let* ((buckets (texlive-sample-buckets))
         (nbuckets (length buckets))
         (kpse-cache (make-hash-table :test #'equal))
         (*num-trials* 100))
    (true (plusp nbuckets))
    (labels ((get-kpse (progname engine)
               (let ((key (cons progname engine)))
                 (or (gethash key kpse-cache)
                     (let ((inst (make-kpse "kpsewhich" progname :engine engine)))
                       (kpse-init-prog inst (string-upcase progname) 600 nil)
                       (setf (gethash key kpse-cache) inst))))))
      (true
       (check-it
        (generator (gen-tl-oracle-query))
        (lambda (q)
          (let* ((bucket (aref buckets (mod (tl-oracle-query-bucket-idx q) nbuckets)))
                 (fmt (car bucket))
                 (entries (cdr bucket))
                 (entry (aref entries (mod (tl-oracle-query-file-idx q) (length entries))))
                 (basename (car entry))
                 (dir (cdr entry))
                 (finfo (find-format-info fmt))
                 (default-ext (first (format-info-suffixes finfo)))
                 (query-name
                   (if (and (tl-oracle-query-strip-suffix-p q)
                            default-ext
                            (> (length basename) (length default-ext))
                            (string= basename default-ext
                                     :start1 (- (length basename) (length default-ext)))
                            (not (position #\. basename
                                           :end (- (length basename) (length default-ext)))))
                       (subseq basename 0 (- (length basename) (length default-ext)))
                       basename))
                 (subdir-arg
                   (when (tl-oracle-query-use-subdir-p q)
                     (let* ((clean (string-right-trim "/" dir))
                            (slash (position #\/ clean :from-end t)))
                       (if slash (subseq clean slash) clean))))
                 (progname (tl-oracle-query-progname q))
                 (engine (tl-oracle-query-engine q))
                 (all-p (or (tl-oracle-query-all-p q) (not (null subdir-arg))))
                 (must-exist-p (tl-oracle-query-must-exist-p q))
                 (kpse (get-kpse progname engine))
                 (ours (if (and (not all-p) (null subdir-arg))
                           (let ((one (kpse-find-file kpse query-name fmt must-exist-p)))
                             (if one (list one) nil))
                           (kpse-lookup-list kpse query-name
                                             :format fmt
                                             :all all-p
                                             :must-exist must-exist-p
                                             :subdir subdir-arg)))
                 (cli-args (append (list (format nil "-progname=~A" progname)
                                         (format nil "-engine=~A" engine)
                                         (format nil "-format=~A" fmt))
                                   (when all-p (list "-all"))
                                   (when must-exist-p (list "-must-exist"))
                                   (when subdir-arg
                                     (list (format nil "-subdir=~A" subdir-arg)))
                                   (list query-name)))
                 (orc (split-lines-exact (run-kpsewhich cli-args))))
            (equal ours orc))))))))

(define-test (kpse-suite oracle-synthetic-vfs-trees)
  (let ((*num-trials* 40))
    (true
     (check-it
      (generator (gen-vfs-scenario))
      (lambda (sc)
        (with-temp-dir (tmp)
          (let ((path-elts nil)
                (db-elts nil)
                (cnf-dir (format nil "~A/cnf" tmp)))
            (loop for tspec in (vfs-scenario-trees sc)
                  for idx from 0
                  for root = (format nil "~A/t~D" tmp idx)
                  do (ensure-directories-exist (format nil "~A/" root))
                     (materialize-vfs-dir root (vfs-tree-spec-root tspec))
                     (when (vfs-tree-spec-build-ls-r-p tspec)
                       (build-ls-r-for-root root)
                       (push (format nil "!!~A" root) db-elts)
                       (when (vfs-tree-spec-aliases tspec)
                         (write-string-to-file
                          (format nil "~A/aliases" root)
                          (with-output-to-string (aout)
                            (dolist (pair (vfs-tree-spec-aliases tspec))
                              (format aout "~A ~A~%" (first pair) (second pair)))))))
                     (dolist (uf (vfs-tree-spec-unindexed-files tspec))
                       (write-string-to-file (format nil "~A/~A" root uf) "late"))
                     (push (format nil "~A~A~A"
                                   (if (vfs-tree-spec-db-only-p tspec) "!!" "")
                                   root
                                   (if (vfs-scenario-recursive-p sc) "//" ""))
                           path-elts))
            (let* ((texinputs (format nil "~{~A~^:~}" (nreverse path-elts)))
                   (texmfdbs (if db-elts
                                 (format nil "~{~A~^:~}" (nreverse db-elts))
                                 "/nonesuch"))
                   (casefold-val (if (vfs-scenario-casefold-p sc) "1" "0")))
              (write-string-to-file
               (format nil "~A/texmf.cnf" cnf-dir)
               (format nil "TEXINPUTS = ~A~%TEXMFDBS = ~A~%texmf_casefold_search = ~A~%try_std_extension_first = t~%"
                       texinputs texmfdbs casefold-val))
              (let* ((env `(("TEXMFCNF" . ,cnf-dir)
                            ("KPATHSEA_WARNING" . "0")))
                     (unset '("TEXINPUTS" "TEXINPUTS_luatex" "TEXMFDBS"))
                     (qfile (if (vfs-scenario-upcase-query-p sc)
                                (string-upcase (vfs-scenario-target-file sc))
                                (vfs-scenario-target-file sc)))
                     (kpse (make-kpse "kpsewhich" "luatex"
                                      :isolated-env-p t
                                      :env env))
                     (ours (kpse-lookup-list kpse qfile
                                             :format "tex"
                                             :all (vfs-scenario-all-p sc)
                                             :must-exist (vfs-scenario-must-exist-p sc)))
                     (cli-args (append (list "-progname=luatex" "-format=tex")
                                       (when (vfs-scenario-all-p sc) (list "-all"))
                                       (when (vfs-scenario-must-exist-p sc)
                                         (list "-must-exist"))
                                       (list qfile)))
                     (orc (split-lines-exact
                           (run-kpsewhich cli-args
                                          :env-alist env
                                          :unset-vars unset))))
                (if (vfs-scenario-all-p sc)
                    (null (set-exclusive-or ours orc :test #'string=))
                    (equal ours orc)))))))))))

(define-test (kpse-suite oracle-luatex-luaonly-parity)
  (with-temp-dir (tmp)
    (let ((script (format nil "~A/probe.lua" tmp)))
      (write-string-to-file
       script
       "kpse.set_program_name('luatex', 'lualatex')
local function out(v) print(v == nil and '<NIL>' or tostring(v)) end
out(kpse.version())
out(kpse.default_texmfcnf())
out(kpse.var_value('progname'))
out(kpse.var_value('engine'))
out(kpse.var_value('NONEXISTENT_KPSE_XYZ'))
out(kpse.expand_var('$TEXMFDOTDIR/$NO_SUCH/${NO_SUCH}'))
out(kpse.expand_braces('x{a,b}{1,2}y'))
out(kpse.show_path('tex'))
out(kpse.show_path('lua'))
out(kpse.show_path('opentype fonts'))
out(kpse.show_path('pk'))
out(kpse.find_file('latex.ltx'))
out(kpse.find_file('cmr10', 'tfm'))
out(kpse.find_file('nonexistent_xyz_999.tex'))
out(kpse.lookup('texmf.cnf'))
out(kpse.in_name_ok('foo.tex'))
out(kpse.out_name_ok('/etc/passwd'))
out(kpse.out_name_ok_silent_extended(kpse.var_value('TEXMFVAR') .. '/luatex-cache'))
local k2 = kpse.new('luatex', 'tex')
out(k2:var_value('progname'))
out(k2:show_path('tex'))
")
      (let* ((lua-out (uiop:run-program (list "luatex" "--luaonly" script)
                                        :output :string
                                        :error-output :string))
             (orc-lines (split-lines-exact lua-out))
             (*default-kpse* nil))
        (set-program-name "luatex" "lualatex")
        (let* ((k2 nil)
               (texmfvar (var-value "TEXMFVAR"))
               (ours (list (version)
                           (default-texmfcnf)
                           (var-value "progname")
                           (var-value "engine")
                           (or (var-value "NONEXISTENT_KPSE_XYZ") "<NIL>")
                           (expand-var "$TEXMFDOTDIR/$NO_SUCH/${NO_SUCH}")
                           (expand-braces "x{a,b}{1,2}y")
                           (show-path "tex")
                           (show-path "lua")
                           (show-path "opentype fonts")
                           (show-path "pk")
                           (or (find-file "latex.ltx") "<NIL>")
                           (or (find-file "cmr10" "tfm") "<NIL>")
                           (or (find-file "nonexistent_xyz_999.tex") "<NIL>")
                           (or (lookup "texmf.cnf") "<NIL>")
                           (if (in-name-ok "foo.tex") "true" "false")
                           (if (out-name-ok "/etc/passwd") "true" "false")
                           (if (out-name-ok-silent-extended
                                (format nil "~A/luatex-cache" texmfvar))
                               "true"
                               "false")
                           (kpse-var-value (setf k2 (kpse-new "luatex" "tex")) "progname")
                           (kpse-show-path k2 "tex"))))
          (is equal orc-lines ours))))))
