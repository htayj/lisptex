(in-package #:lisptex.luakpse.tests)

(defparameter *tree*
  (format nil "~{write(~A, ~A)~%~}"
          (loop for (name . contents) in
                '(("mod.lua" . "return 'mod'") ("pkg/sub.lua" . "return 'sub'")
                  ("dot.name.lua" . "return 'dotted'") ("broken.lua" . "return (")
                  ("fail.lua" . "error('inside')") ("fake.so" . "not a library")
                  ("plain.tex" . "local") ("pkg/deep.tex" . "x") ("data" . "d")
                  ("font.tfm" . "f") ("x.map" . "m"))
                append (list (lua-literal name) (lua-literal contents)))))

(defparameter *tree-setup*
  (concatenate 'string "lfs.mkdir('pkg')" (string #\Newline) *tree*))

(defun gen-name ()
  (literals "plain.tex" "plain" "article.cls" "mod" "mod.lua" "pkg/sub" "pkg.sub" "data"
            "./data" "pkg/deep.tex" "deep" "cmr10" "cmr10.tfm" "cmr10.pfb" "texmf.cnf"
            "pdftex.map" "ls-R" "luaotfload-main.lua" "lualibs" "no-such-file" "" "font.tfm"
            "x.map" "plain.fmt" "../x" "/etc/hostname" ".hidden" "a b" "é.tex" "article.cls "))

(defun gen-format ()
  (one-of (gen-plain-format) (gen-glyph-format)))

(defun gen-plain-format ()
  (literals "tex" "lua" "tfm" "type1 fonts" "map" "cnf" "ls-R" "fmt" "clua" "bib"
            "other text files" "opentype fonts" "truetype fonts" "web2c files" "enc files"
            "vf" "texmfscripts" "nonsense" "TEX" "bltxml"))

(defun gen-glyph-format ()
  (literals "bitmap font" "pk" "gf"))

(defun gen-variable-text ()
  (literals "$TEXMF" "$TEXMFLOCAL:x" "{a,b}c" "a{b,c{d,e}}f" "$SELFAUTOLOC" "~" "~/x"
            "$undefined_x" "${TEXMFDIST}/tex" ".:$TEXMF//" "progname" "TEXINPUTS" "openin_any"
            "openout_any" "shell_escape" "shell_escape_commands" "no_such_variable" "" "{,x}y"
            "$TEXINPUTS" ":a:" "!!$TEXMFHOME" "pkg//" "./pkg:."))

(defun gen-junk ()
  (pick "nil" "true" "false" "3" "-1" "2.5" "600" "{}" "print" "'7'" "'tex\\0x'"))

(defun gen-argument (&rest generators)
  (apply #'one-of (append generators generators generators (list (gen-junk)))))

(defun gen-options ()
  (one-of
   (pick "" ", nil" ", 1" ", 'x'" ", {}")
   (formatted ", {~{~A~^, ~}}"
              (generator
               (list (one-of (formatted "format = ~A" (gen-argument (gen-format)))
                             (pick "dpi = 300" "dpi = 'x'" "all = true" "all = 1"
                                   "mustexist = true" "mustexist = 'x'" "debug = 0"
                                   "mktexpk = false" "mktextfm = false"
                                   "path = '.'" "path = './/'" "path = './pkg;.'"
                                   "path = '$TEXMFDIST/tex//'" "path = 3"
                                   "path = './pkg:.'" "path = './nope:./pkg:.:./pkg'"
                                   "subdir = {}" "subdir = 3"))
                     :max-length 4)))))

(defun gen-procedural-step (prefix separator)
  "PREFIX is `kpse.' or `kp:'; SEPARATOR is unused arguments before the first one."
  (flet ((call (name control &rest generators)
           (apply #'formatted (concatenate 'string prefix name "(" separator control ")")
                  generators)))
    (one-of
     (call "find_file" "~A" (gen-argument (gen-name)))
     (call "find_file" "~A, ~A" (gen-name) (gen-argument (gen-format)))
     ;; A negative resolution becomes a huge unsigned one, over which kpathsea's tolerance
     ;; search runs for minutes, so glyph formats only get the resolutions below.
     (call "find_file" "~A, ~A, ~A" (gen-name) (gen-argument (gen-plain-format))
           (gen-argument (gen-plain-format) (pick "true" "false" "0" "1" "-5")))
     (call "find_file" "~A, ~A, ~A" (gen-name) (gen-glyph-format) (pick "600" "300" "true"))
     (call "lookup" "~A~A" (gen-argument (gen-name)) (gen-options))
     (call "expand_path" "~A" (gen-argument (gen-variable-text)))
     (call "expand_braces" "~A" (gen-argument (gen-variable-text)))
     (call "expand_var" "~A" (gen-argument (gen-variable-text)))
     (call "var_value" "~A" (gen-argument (gen-variable-text)))
     (call "readable_file" "~A" (gen-argument (gen-name)))
     (call "in_name_ok" "~A" (gen-argument (gen-name)))
     (call "out_name_ok" "~A" (gen-argument (gen-name)))
     (call "in_name_ok_silent_extended" "~A" (gen-argument (gen-name)))
     (call "out_name_ok_silent_extended" "~A" (gen-argument (gen-name)))
     (call "version" "")
     (call "default_texmfcnf" "")
     (call "record_input_file" "~A" (gen-argument (gen-name)))
     (call "record_output_file" "~A" (gen-argument (gen-name)))
     (call "init_prog" "~A, ~A, ~A" (gen-argument (literals "TEX" "PDFTEX"))
           (gen-argument (pick "600")) (gen-argument (literals "ljfour" "/"))))))

(defun gen-show-path (prefix)
  (one-of
   (formatted (concatenate 'string prefix "show_path(~A)") (gen-argument (gen-format)))
   (pick (concatenate 'string prefix "show_path()"))))

(defun gen-program ()
  (literals "luatex" "lualatex" "pdftex" "texlua" "kpsewhich" "dvips" "nonesuch" "context"))

;;; kpathsea exits when it cannot find the executable, so the first name is always on PATH.
(defun gen-executable ()
  (literals "luatex" "texlua" "lualatex" "pdftex" "kpsewhich"))

(defun gen-renaming-step ()
  (one-of
   (formatted "kpse.set_program_name(~A)"
              (one-of (gen-executable) (pick "nil" "{}" "true")))
   (formatted "kpse.set_program_name(~A, ~A)" (gen-executable) (gen-argument (gen-program)))
   (formatted "(function() kp = kpse.new(~A, ~A) end)()" (gen-executable) (gen-program))))

(defun gen-kpse-step ()
  (one-of
   (gen-procedural-step "kpse." "")
   (gen-procedural-step "kpse." "")
   (gen-procedural-step "kpse." "")
   (gen-instance-step)
   (gen-renaming-step)
   (gen-show-path "kpse.")
   (formatted "kpse.new(~A)" (pick "nil" "{}" "true"))
   (formatted "kpse.check_permission(~A)" (gen-argument (literals "ls" "kpsewhich x" "")))
   (pick "pcall(kpse.find_file, 'plain.tex')" "pcall(kpse.show_path, 'x')"
         "os.getenv('progname')")))

(defun gen-instance-step ()
  (one-of
   (gen-show-path "kp:")
   (gen-procedural-step "kp:" "")
   (gen-procedural-step "kp:" "")
   (formatted "kp.~A(~A)"
              (pick "find_file" "lookup" "show_path" "var_value" "init_prog" "expand_var")
              (pick "" "1" "'a'" "{}" "io.stdout, 'a'"))
   (pick "pcall(kp.var_value, kp)")))

(define-test prop-kpse
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :texlua
                       (pair-of (pair-of (pick "kpse.set_program_name('luatex')"
                                               "kpse.set_program_name('lualatex')"
                                               "")
                                         (formatted "kp = kpse.new(~A, ~A)"
                                                    (gen-executable) (gen-program)))
                                (generator (list (gen-kpse-step))))
                       (lambda (case)
                         (destructuring-bind ((start instance) calls) case
                           (steps calls :setup (format nil "~A~A~%~A" *tree-setup*
                                                       start instance))))))))

(define-test prop-kpse-instances
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :texlua
                       (pair-of (formatted "local kp = kpse.new(~A, ~A)"
                                           (gen-executable) (gen-program))
                                (generator (list (one-of (gen-instance-step)
                                                         (gen-instance-step)
                                                         (gen-instance-step)
                                                         (gen-renaming-step)))))
                       (lambda (case)
                         (destructuring-bind (start calls) case
                           (steps calls :setup (format nil "~A~A" *tree-setup* start))))))))

(defun gen-module ()
  (literals "mod" "pkg.sub" "pkg/sub" "dot.name" "broken" "fail" "fake" "missing" "no.such.mod"
            "lualibs-nothing" "" "é"))

(defun gen-require-step ()
  (one-of
   (formatted "require(~A)" (gen-module))
   (formatted "package.searchers[2](~A)" (gen-argument (gen-module)))
   (formatted "package.searchers[3](~A)" (gen-argument (gen-module)))
   (formatted "(function() package.loaded[~A] = nil end)()" (gen-module))
   (pick "#package.searchers" "package.path == nil")))

(defun gen-require-case ()
  (pair-of (pick "kpse.set_program_name('luatex')" "")
           (generator (list (gen-require-step)))))

(define-test prop-searchers
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :texlua (gen-require-case)
                       (lambda (case)
                         (destructuring-bind (start calls) case
                           (steps calls :setup (format nil "~A~A" *tree-setup* start))))
                       :trials (ceiling *trials* 2)))))

(define-test prop-searchers-initex
  :parent lisptex-luakpse-suite
  (with-scratch
    (true (check-cases :luatex (gen-require-case)
                       (lambda (case)
                         (destructuring-bind (start calls) case
                           (declare (ignore start))
                           (steps calls :setup *tree-setup*)))
                       :trials (ceiling *trials* 4)))))

(define-test lookup-subdir
  :parent lisptex-luakpse-suite
  ;; lkpselib.c frees each subdirectory while its list still points at it, so LuaTeX is no oracle.
  (with-scratch
    (is string= "ok \"latex/base/article.cls\"
ok \"nil\""
        (subject-transcript
         :texlua
         (steps (list "(kpse.lookup('article.cls', {subdir = 'latex/base'})):match('latex/.*')"
                      "tostring(kpse.lookup('article.cls', {subdir = 'nope'}))")
                :setup "kpse.set_program_name('lualatex')")))))

(define-test kpse-key-sets
  :parent lisptex-luakpse-suite
  (with-scratch
    (let ((source (steps (list "keys(kpse)"
                               "keys(debug.getmetatable(kpse.new('luatex')))"
                               "package.loaded.kpse == kpse")
                         :setup *key-listing*)))
      (multiple-value-bind (same reference subject) (agree :texlua source)
        (declare (ignore same))
        (is string= reference subject)))))

(defmacro is-agreeing (engine source)
  `(multiple-value-bind (same reference subject) (agree ,engine ,source)
     (if same
         (true same)
         (is string= reference subject))))

(define-test progname-is-process-wide
  :parent lisptex-luakpse-suite
  (with-scratch
    (is-agreeing :texlua
                 (steps (list "kpse.set_program_name('luatex', 'first')"
                              "os.getenv('progname')"
                              "(function() kp = kpse.new('luatex', 'second') end)()"
                              "os.getenv('progname'), kpse.expand_var('$progname')"
                              "kpse.set_program_name('luatex', 'third')"
                              "kp:expand_var('$progname'), kp:var_value('progname')"
                              "kp:show_path('other text files')"
                              "kpse.set_program_name('luatex', 'third')"
                              "kpse.new('luatex', 'fourth') and nil"
                              "kpse.set_program_name('luatex', 'third')"
                              "kpse.expand_var('$progname'), kpse.show_path('lua')"
                              "os.setenv('progname', 'mine'), kpse.expand_var('$progname')"
                              "(os.getenv('SELFAUTOLOC') or 'unset'):match('[^/]*$')")))))

(define-test show-path-after-rename
  :parent lisptex-luakpse-suite
  (with-scratch
    (is-agreeing :texlua
                 (steps (list "kpse.set_program_name('luatex')"
                              "kpse.show_path('tex') ~= nil, kpse.show_path('lua') ~= nil"
                              "kpse.find_file('cmr10', 'tfm') ~= nil"
                              "kpse.set_program_name('luatex', 'latex')"
                              "kpse.show_path('tex'), kpse.show_path('lua'), kpse.show_path('tfm')"
                              "kpse.show_path('bib') ~= nil"
                              "kpse.show_path('cnf') ~= nil, kpse.show_path('ls-R') ~= nil"
                              "kpse.find_file('article.cls') ~= nil"
                              "kpse.show_path('tex') ~= nil, kpse.show_path('lua')"
                              "(function() kp = kpse.new('luatex') end)()"
                              "kp:show_path('tex') ~= nil")))))

(defparameter *path-searches*
  (list "kpse.lookup('plain.tex', {path = './pkg:.'})"
        "kpse.lookup('plain.tex', {path = './pkg:.', mustexist = true})"
        "kpse.lookup('plain.tex', {path = './pkg:.', all = true})"
        "kpse.lookup('pkg/deep.tex', {path = './pkg:.', all = true})"
        "kpse.lookup('deep.tex', {path = './pkg:.:./pkg', all = true})"
        "kpse.lookup('deep.tex', {path = './pkg:.'})"
        "kpse.lookup('plain.tex', {path = '$TEXMFLOCAL:./pkg:.'})"
        "kpse.find_file('fmtutil.cnf', 'cnf')"
        "kpse.find_file('nothing.cnf', 'cnf')"
        "kpse.expand_var('$TEXMFLOCAL') ~= nil"
        "kpse.lookup('plain.tex', {path = './nope:./pkg:.'})"))

(define-test first-path-search
  :parent lisptex-luakpse-suite
  ;; Each pair of statements runs on a fresh instance, whose texmf.cnf is still unread.
  (with-scratch
    (dolist (first *path-searches*)
      (dolist (second (list "kpse.lookup('plain.tex', {path = './pkg:.'})"
                            "kpse.lookup('data', {path = './pkg:.'})"))
        (is-agreeing :texlua
                     (steps (list first second second second)
                            :setup (format nil "~A~%kpse.set_program_name('luatex')"
                                           *tree-setup*)))))))
