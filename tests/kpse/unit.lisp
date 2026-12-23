(in-package #:lisptex.kpse.tests)

(define-test (kpse-suite upstream-cnf-regressions)
  (with-temp-dir (tmp)
    (let ((d-line (format nil "~A/cnfline" tmp))
          (d-nl (format nil "~A/cnfnewline" tmp))
          (d-null (format nil "~A/cnfnull" tmp))
          (d-prog (format nil "~A/cnfprog" tmp)))
      (write-string-to-file
       (format nil "~A/texmf.cnf" d-line)
       "maxpr=100
maxpr.kpsewhich=200
othervar=300
")
      (let ((k1 (make-kpse "kpsewhich" "kpsewhich"
                           :isolated-env-p t
                           :env `(("TEXMFCNF" . ,d-line))))
            (k2 (make-kpse "kpsewhich" "foo"
                           :isolated-env-p t
                           :env `(("TEXMFCNF" . ,d-line)))))
        (is equal "200" (kpse-var-value k1 "maxpr"))
        (is equal "100" (kpse-var-value k2 "maxpr"))
        (is equal "300" (kpse-var-value k1 "othervar"))
        (kpse-apply-cnf-line k1 "maxpr=99")
        (is equal "99" (kpse-var-value k1 "maxpr")))

      (write-string-to-file
       (format nil "~A/texmf.cnf" d-nl)
       "lastvar = lastval # with comment, but no final newline")
      (let ((knl (make-kpse "kpsewhich" "kpsewhich"
                            :isolated-env-p t
                            :env `(("TEXMFCNF" . ,d-nl)))))
        (is equal "lastval" (kpse-var-value knl "lastvar")))

      (ensure-directories-exist (format nil "~A/" d-null))
      (with-open-file (out (format nil "~A/texmf.cnf" d-null)
                           :direction :output
                           :if-exists :supersede
                           :element-type '(unsigned-byte 8))
        (dolist (b (list (char-code #\x) 0 (char-code #\=) (char-code #\1) 10 0))
          (write-byte b out)))
      (let ((knull (make-kpse "kpsewhich" "kpsewhich"
                              :isolated-env-p t
                              :env `(("TEXMFCNF" . ,d-null)))))
        (is equal "1" (kpse-var-value knull "x")))

      (write-string-to-file
       (format nil "~A/texmf.cnf" d-prog)
       "justdot. = dval
noequals .;qval
braceprog.${var} = bval
valid = ok
")
      (let ((kprog (make-kpse "kpsewhich" "kpsewhich"
                              :isolated-env-p t
                              :env `(("TEXMFCNF" . ,d-prog)))))
        (false (kpse-var-value kprog "justdot"))
        (false (kpse-var-value kprog "noequals"))
        (false (kpse-var-value kprog "braceprog"))
        (is equal "ok" (kpse-var-value kprog "valid"))))))

(define-test (kpse-suite upstream-kpsesafe-regressions)
  (with-temp-dir (tmp)
    (write-string-to-file
     (format nil "~A/texmf.cnf" tmp)
     "openin_any = a
openout_any = p
")
    (flet ((mk (&rest extra-env)
             (make-kpse "kpsewhich" "kpsewhich"
                        :isolated-env-p t
                        :env (append `(("TEXMFCNF" . ,tmp)
                                       ("HOME" . "/home/texuser"))
                                     extra-env))))
      (let ((k (mk)))
        (true (kpse-in-name-ok-silent k "ifoo.tex"))
        (true (kpse-out-name-ok-silent k "ofoo.tex"))
        (true (kpse-in-name-ok-silent k "./ifoo.tex"))
        (true (kpse-out-name-ok-silent k "./ofoo.tex"))
        (true (kpse-in-name-ok-silent k "/ifoo.tex"))
        (false (kpse-out-name-ok-silent k "/ofoo.tex"))
        (false (kpse-out-name-ok-silent k ".ifoo.tex"))
        (false (kpse-out-name-ok-silent k ".idir/ifoo.tex")))
      (true (kpse-out-name-ok-silent
             (mk '("TEXMF_OUTPUT_DIRECTORY" . "/xdir")) "/xdir/ofoo.tex"))
      (true (kpse-out-name-ok-silent
             (mk '("TEXMFOUTPUT" . "/ydir")) "/ydir/ofoo.tex"))
      (false (kpse-out-name-ok-silent
              (mk '("TEXMFVAR" . "/xvar")) "/xvar/ofoo.tex"))
      (false (kpse-out-name-ok-silent
              (mk '("TEXMFSYSVAR" . "/yvar")) "/yvar/ofoo.tex"))
      (true (kpse-out-name-ok-silent-extended
             (mk '("TEXMFVAR" . "/avar")) "/avar/ofoo.tex"))
      (true (kpse-out-name-ok-silent-extended
             (mk '("TEXMFSYSVAR" . "/bvar")) "/bvar/ofoo.tex"))
      (false (kpse-out-name-ok-silent
              (mk '("TEXMFVAR" . "/xvar")) "/xvar"))
      (true (kpse-out-name-ok-silent-extended
             (mk '("TEXMFVAR" . "~/.xvar")) "~/.xvar/ofoo.tex"))
      (true (kpse-out-name-ok-silent-extended
             (mk '("TEXMFSYSVAR" . "~/.yvar")) "~/.yvar/ofoo.tex"))
      (true (kpse-out-name-ok-silent-extended
             (mk '("TEXMFVAR" . "~/.xvar")) "~/.xvar"))
      (false (kpse-out-name-ok-silent-extended
              (mk '("TEXMFVAR" . "~/.xvar")) "~/.xvarx"))
      (false (kpse-out-name-ok-silent-extended
              (mk '("TEXMFVAR" . "~/.xvarx")) "~/.xvar"))
      (false (kpse-out-name-ok-silent-extended
              (mk '("TEXMFVAR" . "~/.foo")) "~/.ssh/ofoo.tex")))))

(define-test (kpse-suite extension-order-kpse-dot-and-glyphs)
  (with-temp-dir (tmp)
    (let ((d1 (format nil "~A/d1" tmp))
          (d2 (format nil "~A/d2" tmp))
          (cnf (format nil "~A/cnf" tmp)))
      (write-string-to-file (format nil "~A/foo.bar" d1) "asis")
      (write-string-to-file (format nil "~A/foo.bar.tex" d1) "withtex")
      (write-string-to-file (format nil "~A/babel.sty" d1) "sty")
      (write-string-to-file (format nil "~A/babel.sty.tex" d1) "stytex")
      (write-string-to-file (format nil "~A/pk/dpi600/cmr10.pk" d2) "pkdata")
      (write-string-to-file (format nil "~A/lua/my/pkg.lua" d2) "return 1")
      (write-string-to-file (format nil "~A/lua/flat.mod.lua" d2) "return 2")
      (write-string-to-file (format nil "~A/map/texfonts.map" d2)
                            "include extra.map
")
      (write-string-to-file (format nil "~A/map/extra.map" d2)
                            "real-font alias-font
")
      (write-string-to-file (format nil "~A/tfm/real-font.tfm" d2) "tfmdata")

      (write-string-to-file
       (format nil "~A/texmf.cnf" cnf)
       (format nil "TEXINPUTS = ~A~%PKFONTS = ~A/pk//~%LUAINPUTS = ~A/lua//~%TEXFONTMAPS = ~A/map~%TFMFONTS = ~A/tfm~%try_std_extension_first = t~%"
               d1 d2 d2 d2 d2))
      (let ((kt (make-kpse "luatex" "luatex"
                           :isolated-env-p t
                           :env `(("TEXMFCNF" . ,cnf)))))
        (is equal (format nil "~A/foo.bar.tex" d1)
            (kpse-find-file kt "foo.bar" "tex" t))
        (is equal (format nil "~A/babel.sty" d1)
            (kpse-find-file kt "babel.sty" "tex" t))
        (is equal (format nil "~A/pk/dpi600/cmr10.pk" d2)
            (kpse-find-file kt "cmr10" "pk" 600))
        (is equal (format nil "~A/pk/dpi600/cmr10.pk" d2)
            (kpse-find-file kt "cmr10" "pk" 601))
        (is equal (format nil "~A/pk/dpi600/cmr10.pk" d2)
            (kpse-lookup kt "cmr10.pk" :path (format nil "~A//dpi600" d2)))
        (is equal (format nil "~A/tfm/real-font.tfm" d2)
            (kpse-find-file kt "alias-font" "tfm" t))
        (is equal (format nil "~A/lua/my/pkg.lua" d2)
            (kpse-find-lua-module kt "my.pkg"))
        (is equal (format nil "~A/lua/flat.mod.lua" d2)
            (kpse-find-lua-module kt "flat.mod")))

      (let ((kf (make-kpse "luatex" "luatex"
                           :isolated-env-p t
                           :env `(("TEXMFCNF" . ,cnf)
                                  ("try_std_extension_first" . "f")))))
        (is equal (format nil "~A/foo.bar" d1)
            (kpse-find-file kf "foo.bar" "tex" t)))

      (let ((kdot (make-kpse "luatex" "luatex"
                             :isolated-env-p t
                             :env `(("TEXMFCNF" . ,cnf)
                                    ("KPSE_DOT" . "/work/doc")))))
        (is equal "/work/doc:/work/doc/sub:!!/sys:/abs"
            (kpse-expand-braces kdot ".:./sub:!!/sys:/abs"))))))

(define-test (kpse-suite procedural-api-and-reset-progname)
  (with-temp-dir (tmp)
    (write-string-to-file
     (format nil "~A/texmf.cnf" tmp)
     "TEXINPUTS.alpha = /tree/alpha
TEXINPUTS.beta = /tree/beta
shell_escape = p
shell_escape_commands = kpsewhich,bibtex,
")
    (let ((*default-kpse* nil)
          (in-rec nil)
          (out-rec nil))
      (handler-case
          (progn
            (var-value "TEXINPUTS")
            (fail "Expected kpse-error before set-program-name"))
        (kpse-error () (true t)))
      (set-program-name "luatex" "alpha"
                        :isolated-env-p t
                        :env `(("TEXMFCNF" . ,tmp))
                        :record-input (lambda (f) (push f in-rec))
                        :record-output (lambda (f) (push f out-rec)))
      (is equal "/tree/alpha" (show-path "tex"))
      (set-program-name "luatex" "beta")
      (false (show-path "tex"))
      (find-file "nonexistent.tex")
      (is equal "/tree/beta" (show-path "tex"))
      (record-input-file "a.tex")
      (record-output-file "a.pdf")
      (is equal '("a.tex") in-rec)
      (is equal '("a.pdf") out-rec)
      (multiple-value-bind (ok cmd)
          (check-permission "kpsewhich plain.tex")
        (true ok)
        (true (stringp cmd)))
      (multiple-value-bind (ok msg)
          (check-permission "rm -rf /")
        (false ok)
        (true (stringp msg))))))
