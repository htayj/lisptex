(in-package #:lisptex.kpse.tests)

(define-test kpse-suite)

(define-test (kpse-suite brace-expansion-properties)
  (let ((*num-trials* 120)
        (*recursive-bias-decay* 1.3)
        (*bias-sensitivity* 1.5))
    (with-temp-dir (tmp)
      (write-string-to-file (format nil "~A/texmf.cnf" tmp)
                            "DUMMY = 1
")
      (let ((kpse (make-kpse "luatex" "lualatex"
                             :isolated-env-p t
                             :env `(("TEXMFCNF" . ,tmp)
                                    ("HOME" . "/home/texuser")))))
        (true
         (check-it
          (generator (pure-brace-tree 3))
          (lambda (tree)
            (let* ((expr (render-var-expr tree))
                   (expected (format nil "~{~A~^:~}" (eval-pure-brace-list tree)))
                   (actual (kpse-expand-braces kpse expr))
                   (twice (kpse-expand-braces kpse actual)))
              (and (string= expected actual)
                   (string= actual twice))))))))))

(define-test (kpse-suite cnf-precedence-and-invariance-properties)
  (let ((*num-trials* 80)
        (*recursive-bias-decay* 1.35)
        (*bias-sensitivity* 1.5))
    (true
     (check-it
      (generator (gen-cnf-scenario))
      (lambda (sc)
        (with-temp-dir (tmp)
          (let ((dirs-a nil)
                (dirs-b nil))
            (loop for stmts in (cnf-scenario-files sc)
                  for idx from 0
                  for da = (format nil "~A/a~D" tmp idx)
                  for db = (format nil "~A/b~D" tmp idx)
                  do (write-string-to-file (format nil "~A/texmf.cnf" da)
                                           (render-cnf-file stmts))
                     (let ((flipped
                             (mapcar (lambda (s)
                                       (make-cnf-assign
                                        :var (cnf-assign-var s)
                                        :prog (cnf-assign-prog s)
                                        :value (cnf-assign-value s)
                                        :equals-p (not (cnf-assign-equals-p s))
                                        :semi-p (not (cnf-assign-semi-p s))
                                        :comment (if (cnf-assign-comment s)
                                                     nil
                                                     "% flipped comment")
                                        :split-p (not (cnf-assign-split-p s))))
                                     stmts)))
                       (write-string-to-file (format nil "~A/texmf.cnf" db)
                                             (render-cnf-file flipped)))
                     (push da dirs-a)
                     (push db dirs-b))
            (let* ((env-base
                     (loop for (v prog vtree) in (cnf-scenario-env-bindings sc)
                           for val = (render-var-expr vtree)
                           when (plusp (length val))
                             collect (cons (if prog
                                               (format nil "~A_~A" v prog)
                                               v)
                                           val)))
                   (kpse-a (make-kpse "luatex" (cnf-scenario-progname sc)
                                      :isolated-env-p t
                                      :env (append `(("TEXMFCNF" . ,(format nil "~{~A~^:~}"
                                                                            (nreverse dirs-a)))
                                                     ("HOME" . ,(cnf-scenario-home sc)))
                                                   env-base)))
                   (kpse-b (make-kpse "luatex" (cnf-scenario-progname sc)
                                      :isolated-env-p t
                                      :env (append `(("TEXMFCNF" . ,(format nil "~{~A~^:~}"
                                                                            (nreverse dirs-b)))
                                                     ("HOME" . ,(cnf-scenario-home sc)))
                                                   env-base)))
                   (qvar (cnf-scenario-query-var sc))
                   (qexpr (render-var-expr (cnf-scenario-query-expr sc))))
              (and (equal (kpse-var-value kpse-a qvar)
                          (kpse-var-value kpse-b qvar))
                   (string= (kpse-expand-var kpse-a qexpr)
                            (kpse-expand-var kpse-b qexpr))
                   (string= (kpse-expand-braces kpse-a qexpr)
                            (kpse-expand-braces kpse-b qexpr)))))))))))

(define-test (kpse-suite variable-cycle-termination-properties)
  (let ((*num-trials* 50))
    (true
     (check-it
      (generator (tuple (or "A" "B" "C")
                        (gen-bool)
                        (gen-safe-token)))
      (lambda (spec)
        (destructuring-bind (entry braced-p prefix) spec
          (with-temp-dir (tmp)
            (write-string-to-file
             (format nil "~A/texmf.cnf" tmp)
             (if braced-p
                 "A = ${B}
B = ${C}
C = ${A}
"
                 "A = $B
B = $C
C = $A
"))
            (let* ((kpse (make-kpse "luatex" "luatex"
                                    :isolated-env-p t
                                    :env `(("TEXMFCNF" . ,tmp)
                                           ("HOME" . "/home/texuser"))))
                   (query (if braced-p
                              (format nil "~A${~A}" prefix entry)
                              (format nil "~A$~A" prefix entry)))
                   (res (kpse-expand-var kpse query)))
              (if braced-p
                  (string= res prefix)
                  (string= res (format nil "~A$~A" prefix entry)))))))))))

(define-test (kpse-suite ls-r-and-disk-equivalence-properties)
  (let ((*num-trials* 60))
    (true
     (check-it
      (generator (tuple (gen-vfs-dir 2)
                        (gen-vfs-filename)
                        (gen-bool)
                        (gen-bool)))
      (lambda (item)
        (destructuring-bind (raw-vdir target recursive-p all-p) item
          (let ((vdir (make-vfs-dir :name (vfs-dir-name raw-vdir)
                                    :hidden-p nil
                                    :files (vfs-dir-files raw-vdir)
                                    :subdirs (vfs-dir-subdirs raw-vdir))))
            (with-temp-dir (tmp)
              (let ((db-root (format nil "~A/tree_db" tmp))
                    (disk-root (format nil "~A/tree_disk" tmp))
                    (cnf-dir (format nil "~A/cnf" tmp)))
                (ensure-directories-exist (format nil "~A/" db-root))
                (ensure-directories-exist (format nil "~A/" disk-root))
                (materialize-vfs-dir db-root vdir)
                (materialize-vfs-dir disk-root vdir)
                (build-ls-r-for-root db-root)
                (write-string-to-file
                 (format nil "~A/texmf.cnf" cnf-dir)
                 (format nil "TEXMFDBS = !!~A~%texmf_casefold_search = 0~%try_std_extension_first = t~%"
                         db-root))
                (let* ((suffix (if recursive-p "//" ""))
                       (db-path (format nil "!!~A/~A~A"
                                        db-root
                                        (vfs-dir-name vdir)
                                        suffix))
                       (disk-path (format nil "~A/~A~A"
                                          disk-root
                                          (vfs-dir-name vdir)
                                          suffix))
                       (kpse-db (make-kpse "luatex" "luatex"
                                           :isolated-env-p t
                                           :env `(("TEXMFCNF" . ,cnf-dir)
                                                  ("TEXINPUTS" . ,db-path))))
                       (kpse-disk (make-kpse "luatex" "luatex"
                                             :isolated-env-p t
                                             :env `(("TEXMFCNF" . ,cnf-dir)
                                                    ("TEXINPUTS" . ,disk-path))))
                       (res-db (mapcar (lambda (p) (subseq p (length db-root)))
                                       (kpse-lookup-list kpse-db target
                                                         :format "tex"
                                                         :all all-p
                                                         :must-exist nil)))
                       (res-disk (mapcar (lambda (p) (subseq p (length disk-root)))
                                         (kpse-lookup-list kpse-disk target
                                                           :format "tex"
                                                           :all all-p
                                                           :must-exist t))))
                  (and (every (lambda (rel) (not (search "/." rel))) res-db)
                       (every (lambda (rel) (not (search "/." rel))) res-disk)
                       (if all-p
                           (null (set-exclusive-or res-db res-disk :test #'string=))
                           (equal (not (null res-db)) (not (null res-disk)))))))))))))))

(define-test (kpse-suite safe-filename-properties)
  (let ((*num-trials* 100))
    (true
     (check-it
      (generator
       (tuple (or "a" "r" "p")
              (gen-bool)
              (or "rel/out.tex"
                  "./out.tex"
                  ".hidden"
                  "sub/.hidden"
                  "../escape.tex"
                  "sub/../escape.tex"
                  "/etc/passwd"
                  "/tmp/allowed/out.tex"
                  "~/.texlive2025/texmf-var/cache.lua"
                  "~/.texlive2025/texmf-var"
                  "~/.ssh/authorized_keys")))
      (lambda (case-spec)
        (destructuring-bind (mode extended-p candidate) case-spec
          (with-temp-dir (tmp)
            (write-string-to-file
             (format nil "~A/texmf.cnf" tmp)
             (format nil "openout_any = ~A~%TEXMFOUTPUT = /tmp/allowed~%TEXMFVAR = ~~/.texlive2025/texmf-var~%TEXMFSYSVAR = /opt/tl/texmf-var~%"
                     mode))
            (let* ((kpse (make-kpse "luatex" "lualatex"
                                    :isolated-env-p t
                                    :env `(("TEXMFCNF" . ,tmp)
                                           ("HOME" . "/home/texuser"))))
                   (ok (if extended-p
                           (kpse-out-name-ok-silent-extended kpse candidate)
                           (kpse-out-name-ok-silent kpse candidate))))
              (cond
                ((string= mode "a") (eq ok t))
                ((and (string= mode "p")
                      (or (string= candidate "../escape.tex")
                          (string= candidate "sub/../escape.tex")
                          (string= candidate "/etc/passwd")
                          (string= candidate "~/.ssh/authorized_keys")
                          (string= candidate ".hidden")
                          (string= candidate "sub/.hidden")))
                 (null ok))
                ((and (string= mode "p")
                      (or (string= candidate "rel/out.tex")
                          (string= candidate "./out.tex")
                          (string= candidate "/tmp/allowed/out.tex")))
                 (eq ok t))
                ((and (string= mode "p")
                      (or (string= candidate "~/.texlive2025/texmf-var/cache.lua")
                          (string= candidate "~/.texlive2025/texmf-var")))
                 (eq ok extended-p))
                (t (typep ok 'boolean)))))))))))
