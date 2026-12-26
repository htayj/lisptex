(in-package :lisptex.engine.tests)

(defun terminal-of (&rest lines)
  (nth-value 1 (run-source (program lines))))

(defun says (expected &rest lines)
  (search expected (apply #'terminal-of lines)))

(define-test in-process)

(define-test macro-expansion
  :parent in-process
  (true (says "ba 42" "\\def\\swap#1#2{#2#1}\\count1=7 \\multiply\\count1 by 6 "
              "\\message{\\swap{a}{b} \\number\\count1}"))
  (true (says "(x)(y z)" "\\def\\d#1.#2\\relax{(#1)(#2)}\\message{\\d x.y z\\relax}"))
  (true (says "! Use of \\d doesn't match its definition." "\\def\\d.{}\\message{\\d x}")))

(define-test conditionals-in-process
  :parent in-process
  (true (says "<two>" "\\message{<\\ifcase 2 zero\\or one\\or two\\else many\\fi>}"))
  (true (says "<no>" "\\message{<\\unless\\ifnum1<2 yes\\else no\\fi>}"))
  (true (says "! Extra \\else." "\\else")))

(define-test scanning-in-process
  :parent in-process
  (true (says "<-2,3.0pt,1.5pt plus 1.0fil>"
              "\\skip1=1.5pt plus 1fil "
              "\\message{<\\the\\numexpr(1-7)/3\\relax,\\the\\dimexpr 1pt*3\\relax,\\the\\skip1>}"))
  (true (says "! Missing number, treated as zero." "\\count1=x"))
  (true (says "! Arithmetic overflow." "\\message{\\the\\numexpr 1/0\\relax}")))

(define-test exit-codes
  :parent in-process
  (is = 0 (run-source (program '("\\message{fine}"))))
  (is = 1 (run-source (program '("\\undefinedcontrolsequence"))))
  (is = 1 (run-source (format nil "~{~A~%~}" (append *preamble* '("\\message{no end}"))))))

(define-test transcript
  :parent in-process
  (multiple-value-bind (code terminal log) (run-source (program '("\\showthe\\count1")))
    (is = 1 code)
    (true (search "> 0." terminal))
    (true (search "**main.tex" log))
    (true (search "l.3 \\showthe\\count1" log))))

(define-test bound-variable-atoi-matches-c
  :parent in-process
  (flet ((parse (s) (lisptex.engine::c-atoi s)))
    (is = 0 (parse ""))
    (is = 0 (parse "abc"))
    (is = 0 (parse "0x80"))
    (is = 120 (parse "120xyz"))
    (is = 80 (parse "  +80"))
    (is = -5 (parse "-5"))
    (is = 2147483647 (parse "2147483647"))
    (is = -2147483648 (parse "2147483648"))
    (is = 1215752191 (parse "99999999999"))
    (is = -1 (parse "99999999999999999999"))))
