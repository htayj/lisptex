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

(define-test parse-source-date-epoch-matches-c
  :parent in-process
  (flet ((parse (s) (lisptex.engine::parse-source-date-epoch s)))
    (is = 0 (parse "0"))
    (is = 1000000000 (parse "1000000000"))
    (is = 1000000000 (parse "  +1000000000"))
    (is = 2147483647 (parse "2147483647"))
    (is = 0 (parse "invalid"))
    (is = 0 (parse "123abc"))
    (is = 0 (parse "123 "))
    (is = 0 (parse "   "))
    (is = 0 (parse "99999999999999999999999"))
    (is eq nil (parse "-1"))
    (is eq nil (parse "2147483648"))))

(define-test node-warnings-print-direct-numbers
  :parent in-process
  (multiple-value-bind (code terminal log)
      (run-source
       (program
        '("\\directlua{"
          "  local n = node.new('glyph')"
          "  local dn = node.direct.todirect(n)"
          "  node.set_attribute(n, 1, 10)"
          "  local u = node.new('whatsit', 'user_defined')"
          "  u.type = string.byte('a')"
          "  u.value = n.attr"
          "  node.flush_node(u)"
          "  local r = node.unset_attribute(n, 1)"
          "  node.set_attribute(n, 2, 20)"
          "  local g = node.new('glyph')"
          "  g.char = 97"
          "  local dg = node.direct.todirect(g)"
          "  node.set_attribute(g, 1, 5)"
          "  node.flush_node(g)"
          "  node.set_attribute(g, 2, 9)"
          "  local rg = node.unset_attribute(g, 1)"
          "  local cg = node.copy(g)"
          "  local k = node.new('kern')"
          "  local dk = node.direct.todirect(k)"
          "  node.flush_node(k)"
          "  local ck = node.copy(k)"
          "  node.flush_node(cg)"
          "  node.flush_node(ck)"
          "  texio.write_nl('IDS ' .. dn .. ' ' .. dg .. ' ' .. dk .. ' ' .. tostring(r) .. ' ' .. tostring(rg) .. ' END')"
          "}")))
    (is = 0 code)
    (false (search "#<" terminal))
    (false (search "#<" log))
    (let* ((start (search "IDS " terminal))
           (end (and start (position #\Newline terminal :start start)))
           (parts (and start (uiop:split-string (subseq terminal start end) :separator '(#\Space)))))
      (true (>= (length parts) 7))
      (destructuring-bind (tag dn dg dk r rg &rest rest) parts
        (declare (ignore tag rest))
        (is equal "nil" r)
        (is equal "nil" rg)
        (dolist (expected (list (format nil "warning  (nodes): node ~A has an attribute list that is free already, case 2" dn)
                                (format nil "warning  (nodes): node ~A has an attribute list that is free already, case 1" dn)
                                (format nil "warning  (nodes): attempt to copy free glyph (a) node ~A, ignored" dg)
                                (format nil "warning  (nodes): attempt to copy free kern node ~A, ignored" dk)))
          (true (search expected terminal) expected)
          (true (search expected log) expected))))))

(define-test status-node-mem-usage-resets-between-runs
  :parent in-process
  (dotimes (i 2)
    (multiple-value-bind (code terminal)
        (run-source
         (program
          '("\\directlua{texio.write_nl('USAGE=' .. status.node_mem_usage)}"
            "\\directlua{local k = node.new('kern') texio.write_nl('AFTER=' .. status.node_mem_usage)}")))
      (is = 0 code)
      (true (search "USAGE=1 dir" terminal))
      (true (search "AFTER=1 dir, 1 kern" terminal)))))
