(in-package :lisptex.main.tests)

(define-test options)

(defparameter *settings*
  '((:ini "ini" nil)
    (:halt "halt-on-error" nil)
    (:interaction "interaction" "batchmode")
    (:interaction "interaction" "nonstopmode")
    (:jobname "jobname" "job")
    (:jobname "jobname" "other.name")
    (:format "fmt" "plain")
    (:directory "output-directory" "out")))

(defun spell (setting dashes separator)
  (destructuring-bind (key name value) setting
    (declare (ignore key))
    (let ((option (concatenate 'string dashes name)))
      (cond ((null value) (list option))
            ((eq separator :equals) (list (format nil "~A=~A" option value)))
            (t (list option value))))))

(defun summary (options)
  (list (options-ini options) (options-halt-on-error options) (options-interaction options)
        (options-jobname options) (options-format options) (options-output-directory options)
        (options-first-line options) (options-warnings options)))

(defun expected-summary (settings operands)
  (flet ((lookup (key) (third (find key settings :key #'first :from-end t)))
         (present (key) (and (find key settings :key #'first) t)))
    (list (present :ini) (present :halt)
          (let ((mode (lookup :interaction))) (and mode (intern (string-upcase mode) :keyword)))
          (lookup :jobname) (lookup :format) (lookup :directory)
          (format nil "~{~A~^ ~}" operands) '())))

(defun decode-setting (n)
  (nth (mod n (length *settings*)) *settings*))

(define-test spelling-does-not-matter-and-operands-end-the-options
  :parent options
  (true
   (check-it:check-it
    (check-it:generator
     (check-it:tuple
      (list (check-it:tuple (integer 0 7) (boolean) (boolean)))
      (integer 0 10)))
    (lambda (input)
      (destructuring-bind (choices position) input
        (let* ((settings (mapcar (lambda (choice) (decode-setting (first choice))) choices))
               (spelled (mapcar (lambda (setting choice)
                                  (spell setting
                                         (if (second choice) "--" "-")
                                         (if (third choice) :equals :space)))
                                settings choices))
               (split (min position (length spelled)))
               (arguments (append (apply #'append (subseq spelled 0 split))
                                  (list "main.tex")
                                  (apply #'append (subseq spelled split)))))
          (equal (expected-summary (subseq settings 0 split)
                                   (cons "main.tex" (apply #'append (subseq spelled split))))
                 (summary (parse-arguments arguments)))))))))

(define-test unknown-input-is-reported
  :parent options
  (is = 1 (length (options-warnings (parse-arguments '("--bogus" "a.tex")))))
  (is = 1 (length (options-warnings (parse-arguments '("--interaction=foo" "a.tex")))))
  (is = 1 (length (options-warnings (parse-arguments '("--jobname")))))
  (is = 1 (length (options-warnings (parse-arguments '("--interaction=BATCHMODE" "a.tex")))))
  (is = 1 (length (options-warnings (parse-arguments '("--ini=1" "a.tex")))))
  (is equal '() (options-warnings (parse-arguments '("--luaonly" "--bogus" "a.lua"))))
  (is equal "a.tex" (options-first-line (parse-arguments '("--bogus" "a.tex")))))

(define-test unique-prefixes-are-accepted
  :parent options
  (is eq :batchmode (options-interaction (parse-arguments '("--inter=batchmode"))))
  (is = 1 (length (options-warnings (parse-arguments '("--output=x")))))
  (is = 1 (length (options-warnings (parse-arguments '("--eng=luahbtex"))))))

(define-test the-engine-is-chosen-by-name-or-option
  :parent options
  (flet ((engine (program &rest arguments)
           (options-engine (parse-arguments arguments :program program))))
    (loop for (program engine) in '(("lisptex" "luatex") ("/a/luahbtex" "luahbtex")
                                    ("lualatex" "luahbtex") ("lualatex-dev" "luahbtex")
                                    ("luatex" "luatex") ("texlua" "luatex") ("texluahb" "luahbtex")
                                    ("/lualatex/luatex" "luatex") ("dvilualatex" "luatex"))
          do (is equal engine (engine program) "~A" program))
    (is equal "luahbtex" (engine "lisptex" "--engine=luahbtex"))
    (is equal "luatex" (engine "luahbtex" "--engine=luatex"))
    (is equal "luatex" (engine "lisptex" "--engine=zork"))))

(define-test the-first-line-as-luatex-makes-it
  :parent options
  (flet ((line (&rest arguments) (options-first-line (parse-arguments arguments))))
    (is equal "\"a b.tex\" c d" (line "a b.tex" "c d"))
    (is equal "a.tex x" (line "*a.tex" "x"))
    (is equal "&plain a b" (line "&plain" "a b"))
    (is equal "a.tex --ini" (line "a.tex" "--ini"))
    (is equal "--ini" (line "--" "--ini")))
  (is equal "a b" (effective-jobname (parse-arguments '("a b.tex"))))
  (is equal "a" (effective-progname (parse-arguments '("--ini" "x/a.tex"))))
  (is equal "p" (effective-progname (parse-arguments '("--ini" "--progname=p" "x/a.tex")))))

(define-test jobname
  :parent options
  (flet ((job (&rest arguments) (effective-jobname (parse-arguments arguments))))
    (is equal "a" (job "a.tex"))
    (is equal "a" (job "dir.d/a"))
    (is equal "a.b" (job "a.b.tex"))
    (is equal "zz" (job "--jobname=zz" "a.tex"))
    (is equal "a" (job "a.tex" "\\end"))
    (is equal "texput" (job "\\relax" "a.tex"))
    (is equal "texput" (job))))

;;; Lua scripts and their options.

(define-test lua-options
  :parent options
  (let ((options (parse-arguments '("--lua=init.lua" "--safer" "--no-shell-escape" "file"))))
    (is equal "init.lua" (options-lua-init options))
    (false (options-lua-only options))
    (true (options-safer options))
    (is eq :disabled (options-shell-escape options))
    (is = 1 (options-script-index options))
    (is equal "file" (options-first-line options)))
  (let ((options (parse-arguments '("--shell-escape" "--lua" "init.lua" "file"))))
    (is equal "init.lua" (options-lua-init options))
    (is eq :unrestricted (options-shell-escape options))
    (is = 3 (options-script-index options)))
  (is eq :restricted (options-shell-escape (parse-arguments '("--shell-restricted"))))
  (let ((options (parse-arguments '("--luaonly"))))
    (true (options-lua-only options))
    (false (options-lua-init options)))
  (let ((options (parse-arguments '("--lua=init.lua" "a b.tex" "extra") :program "luatex")))
    (is equal "a b.tex" (options-input-name options))
    (is equal '("luatex" "--lua=init.lua" "\"a b.tex\"" "extra") (options-arguments options)))
  (let ((options (parse-arguments '("--lua=init.lua" "*main.tex") :program "luatex")))
    (is equal "main.tex" (options-input-name options))
    (is equal '("luatex" "--lua=init.lua" "main.tex") (options-arguments options)))
  (let ((options (parse-arguments '("--lua=init.lua" "&myfmt" "main.tex"))))
    (is equal "myfmt" (options-format options))
    (false (options-input-name options)))
  (let ((options (parse-arguments '("--lua=init.lua" "other.lua"))))
    (false (options-lua-only options))
    (false (options-input-name options)))
  (let ((options (parse-arguments '("--shell-escape"))))
    (is = 1 (options-shell-flag options))
    (false (options-shell-restricted options))
    (false (options-lua-debug options)))
  (let ((options (parse-arguments '("--shell-restricted" "--no-shell-escape"))))
    (is = -1 (options-shell-flag options))
    (true (options-shell-restricted options))))

(defparameter *script-words* #("a" "--ini" "-x" "--" "b c" "--lua=z.lua" "file.tex" "" "--luaonly"))

(define-test a-script-keeps-every-argument-after-it
  :parent options
  (true
   (check-it:check-it
    (check-it:generator
     (check-it:tuple (boolean)
                     (list (integer 0 2) :max-length 3)
                     (list (integer 0 8) :max-length 6)))
    (lambda (value)
      (destructuring-bind (flag before after) value
        (let* ((leading (append (and flag (list "--luaonly"))
                                (mapcar (lambda (n) (elt #("--ini" "--safer" "--halt-on-error") n))
                                        before)))
               (rest (mapcar (lambda (n) (elt *script-words* n)) after))
               (arguments (append leading (list "script.lua") rest))
               (options (parse-arguments arguments :program "prog")))
          (and (options-lua-only options)
               (equal "script.lua" (options-lua-init options))
               (equal (cons "prog" arguments) (options-arguments options))
               (equal (cons "script.lua" rest)
                      (nthcdr (options-script-index options) (options-arguments options)))
               (equal "" (options-first-line options))
               (null (options-warnings options)))))))))
