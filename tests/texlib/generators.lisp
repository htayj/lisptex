(in-package :lisptex.texlib.tests)

;;; A statement is a shape and three picks. The shape selects a template of its family; the picks
;;; choose registers, values, texts and wrappers from fixed vocabularies. Every template keeps
;;; TeX inside the macro processor: what Lua prints is read by \message, \edef, \def or a
;;; scanner. Lua text avoids backslash, percent and hash, which the preamble binds to bs, pc, hs.

(def-generator statement ()
  (generator (tuple (integer 0 63) (integer 0 63) (integer 0 63) (integer 0 63))))

(defun render-with (templates statement)
  (destructuring-bind (shape a b c) statement
    (let ((lines (funcall (pick templates shape) a b c)))
      (if (listp lines) lines (list lines)))))

(defun lua (control &rest arguments)
  (format nil "\\directlua{~?}" control arguments))

(defparameter *registers* #(0 5 7 255 300 65535 65536 -1))
(defparameter *integers* #("0" "1" "-1" "7" "65536" "2147483647" "-2147483647" "1.0" "1.5"
                           "2147483648" "'x'" "nil" "{}" "'12'"))
(defparameter *dimensions* #("0" "65536" "-1" "'1pt'" "'1.5pt'" "'2em'" "'-3 true cm'" "'1,5 mm'"
                             "'12bp'" "'1in'" "'7sp'" "'3 dd'" "'2cc'" "'1nd'" "'1nc'" "'1px'"
                             "'1ex'" "'1 pt'" "'1xx'" "'pt'" "'16384pt'" "1.5" "'1pt x'" "'.5pc'"
                             "'\"10pt'" "''"))
(defparameter *global* #("" "'global', " "'local', "))
(defparameter *wrappers* #(("" . "") ("{" . "}") ("\\begingroup " . "\\endgroup ")
                           ("\\globaldefs=1 " . "\\globaldefs=0 ")
                           ("{\\globaldefs=-1 " . "}")))

(defun wrap (wrapper line)
  (destructuring-bind (open . close) (pick *wrappers* wrapper)
    (format nil "~A~A~A" open line close)))

;;; Registers and internal parameters.

(defparameter *int-parameters* #("tolerance" "pretolerance" "escapechar" "endlinechar" "year"
                                 "errorcontextlines" "tracingonline" "catcodetable" "newlinechar"
                                 "globaldefs" "nosuchparameter" "count"))
(defparameter *dimen-parameters* #("hsize" "parindent" "maxdepth" "hoffset" "pxdimen"
                                   "emergencystretch"))
(defparameter *glue-parameters* #("baselineskip" "parskip" "tabskip" "spaceskip" "thinmuskip"))
(defparameter *toks-parameters* #("everypar" "everyjob" "errhelp" "everyeof"))
(defparameter *read-only* #("lastpenalty" "inputlineno" "badness" "currentgrouplevel"
                            "currentiflevel" "luatexversion" "eTeXversion" "jobname"
                            "luatexrevision" "eTeXrevision" "prevdepth" "prevgraf" "spacefactor"
                            "lastnodetype" "currentgrouptype" "currentiftype" "currentifbranch"
                            "parshape" "interlinepenalties" "fontname" "relax" "romannumeral"))
(defparameter *toks-texts* #("'abc'" "'a b'" "bs..'M '" "'{x}'" "hs..'1'" "''" "12" "1.5"
                             "pc..'c'" "'$^_'" "bs..'par '"))

(defparameter *register-templates*
  (vector
   (lambda (a b c)
     (list (wrap c (lua "tex.count[~D]=~A" (pick *registers* a) (pick *integers* b)))
           (lua "show(tex.count[~D], tex.getcount(~:*~D))" (pick *registers* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setcount(~A~D, ~A)" (pick *global* (floor b 14))
                        (pick *registers* a) (pick *integers* b)))
           (format nil "\\showthe\\count~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.dimen[~D]=~A" (pick *registers* a) (pick *dimensions* b)))
           (lua "show(tex.dimen[~D], tex.getdimen(~:*~D))" (pick *registers* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setdimen(~A~D, ~A)" (pick *global* (floor b 26))
                        (pick *registers* a) (pick *dimensions* b)))
           (format nil "\\showthe\\dimen~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.attribute[~D]=~A" (pick *registers* a) (pick *integers* b)))
           (lua "show(tex.attribute[~D], tex.getattribute(~:*~D), tex.isattribute(~:*~D))"
                (pick *registers* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setglue(~A~D~{, ~A~})" (pick *global* (floor b 7))
                        (pick *registers* a)
                        (subseq '("65536" "-1" "2.5" "3" "1" "9") 0 (mod b 7))))
           (lua "show(tex.getglue(~D)) show(tex.getglue(~:*~D, false)) show(tex.glue[~:*~D])"
                (pick *registers* a))
           (format nil "\\showthe\\skip~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setmuglue(~A~D, ~A, ~A)" (pick *global* b) (pick *registers* a)
                        (pick *integers* b) (pick *integers* c)))
           (lua "show(tex.getmuglue(~D))" (pick *registers* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.toks[~D]=~A" (pick *registers* a) (pick *toks-texts* b)))
           (lua "show(tex.toks[~D], tex.gettoks(~:*~D))" (pick *registers* a))
           (format nil "\\showthe\\toks~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.settoks(~A~D, ~A)" (pick *global* (floor b 11))
                        (pick *registers* a) (pick *toks-texts* b)))
           (format nil "\\showthe\\toks~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.scantoks(~A~D, ~D, ~A)" (pick *global* (floor b 11))
                        (pick *registers* a) (pick #(0 1 2 3) c) (pick *toks-texts* b)))
           (format nil "\\showthe\\toks~D " (max 0 (min 65535 (pick *registers* a))))))
   (lambda (a b c)
     (list (wrap c (lua "tex.count.cA=~A tex.setdimen(~A'dA', ~A) tex.toks.tA=~A"
                        (pick *integers* a) (pick *global* c) (pick *dimensions* b)
                        (pick *toks-texts* a)))
           (lua "show(tex.count.cA, tex.dimen.dA, tex.toks.tA, tex.count.M, tex.getcount('zz'))")
           "\\showthe\\cA \\showthe\\dA \\showthe\\tA "))
   (lambda (a b c)
     (list (wrap c (lua "tex.~A=~A" (pick *int-parameters* a) (pick *integers* b)))
           (lua "show(tex.~A, tex.get('~:*~A'))" (pick *int-parameters* a))
           "\\catcodetable0 \\escapechar=92 \\endlinechar=13 \\newlinechar=-1 \\globaldefs=0 "))
   (lambda (a b c)
     (list (wrap c (lua "tex.set(~A'~A', ~A)" (pick *global* (floor b 14))
                        (pick *int-parameters* a) (pick *integers* b)))
           (format nil "\\showthe\\~A " (pick #("tolerance" "pretolerance" "year") a))
           "\\catcodetable0 \\escapechar=92 \\endlinechar=13 \\newlinechar=-1 \\globaldefs=0 "))
   (lambda (a b c)
     (list (wrap c (lua "tex.~A=~A" (pick *dimen-parameters* a) (pick *dimensions* b)))
           (lua "show(tex.~A)" (pick *dimen-parameters* a))
           (format nil "\\showthe\\~A " (pick *dimen-parameters* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.set(~A'~A', ~A)" (pick *global* (floor b 26))
                        (pick *dimen-parameters* a) (pick *dimensions* b)))
           (format nil "\\showthe\\~A " (pick *dimen-parameters* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.~A=~A" (pick *glue-parameters* a) (pick *integers* b)))
           (lua "show(tex.get('~A', false)) show(tex.get('~:*~A', true))"
                (pick *glue-parameters* a))
           (format nil "\\showthe\\~A " (pick *glue-parameters* a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.~A=~A" (pick *toks-parameters* a) (pick *toks-texts* b)))
           (lua "show(tex.~A)" (pick *toks-parameters* a))
           (format nil "\\showthe\\~A \\~:*~A={}" (pick *toks-parameters* a))))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(tex.~A) show(tex.get('~A'))" (pick *read-only* a) (pick *read-only* b)))
   (lambda (a b c)
     (declare (ignore c))
     (lua "tex.~A=~A show(tex.~:*~:*~A)" (pick *read-only* a) (pick *integers* b)))
   (lambda (a b c)
     (declare (ignore b c))
     (lua "show(tex.iscount(~D), tex.isdimen('dA'), tex.istoks('M'), tex.isskip(~:*~D), tex.isbox(~:*~D))"
          (pick *registers* a)))
   (lambda (a b c)
     (declare (ignore c))
     (lua "tex.mykey~D=~A show(type(tex.mykey~:*~:*~D), type(rawget(tex, 'mykey~:*~D')), tex.mykey~:*~D == ~*~A)"
          a (pick *integers* b) (pick *integers* b)))))

;;; Printing to TeX.

(defparameter *print-texts* #("'abz'" "'a b'" "' x '" "bs..'relax '" "bs..'M'" "bs..'M '" "'{g}'"
                              "'$'" "'^^41'" "12" "1.5" "''" "'~'" "'a  b  '" "bs..'P{q}'"
                              "'a'..nl..'b'" "pc..'c'" "'  '" "bs..'N '" "'M'" "'a\\string^^Mb'"
                              "bs..bs" "'&'" "bs..'par '"))
(defparameter *catcode-tables* #("" "1, " "2, " "3, " "0, " "-1, " "-2, " "9, " "65536, "))
(defparameter *print-functions* #("print" "sprint" "write"))

(defun print-arguments (a b c)
  (format nil "~{~A~^, ~}"
          (loop for i from 0 to (mod c 4)
                collect (pick *print-texts* (+ a (* i (1+ b)))))))

(defun consume (kind call)
  "A line that reads what the Lua call CALL prints without typesetting it."
  (ecase (mod kind 5)
    (0 (format nil "\\message{[\\directlua{~A}]}" call))
    (1 (format nil "\\edef\\R{\\directlua{~A}}\\show\\R" call))
    (2 (format nil "\\toks0=\\expandafter{\\directlua{~A}}\\showthe\\toks0 " call))
    (3 (format nil "\\directlua{tex.sprint(bs..'def'..bs..'R{') ~A tex.sprint('}')}\\show\\R" call))
    (4 (format nil "\\def\\R{\\directlua{~A}}\\message{<\\R|\\R>}" call))))

(defparameter *print-templates*
  (vector
   (lambda (a b c)
     (consume c (format nil "tex.~A(~A~A)" (pick *print-functions* a)
                        (pick *catcode-tables* (floor b 3)) (print-arguments a b c))))
   (lambda (a b c)
     (consume c (format nil "tex.~A({~A~A})" (pick *print-functions* a)
                        (pick *catcode-tables* (floor b 3)) (print-arguments a b c))))
   (lambda (a b c)
     (consume c (format nil "tex.tprint({~A~A}, {~A~A})"
                        (pick *catcode-tables* a) (print-arguments a b c)
                        (pick *catcode-tables* b) (print-arguments b a c))))
   (lambda (a b c)
     (consume c (format nil "tex.cprint(~D, ~A)" (pick #(12 11 10 7 8 3 4 6 16 -1 13 1 2) a)
                        (print-arguments b a c))))
   (lambda (a b c)
     (consume c (format nil "tex.sprint(~A) tex.print(~A) tex.sprint(~A)"
                        (pick *print-texts* a) (pick *print-texts* b) (pick *print-texts* c))))
   (lambda (a b c)
     (consume c (format nil "tex.print(~A) tex.write(~A) tex.sprint(~A~A)"
                        (pick *print-texts* a) (pick *print-texts* b)
                        (pick *catcode-tables* c) (pick *print-texts* (+ a b)))))
   (lambda (a b c)
     (consume c (format nil "tex.sprint(token.create(~A), ~A, token.create('M'))"
                        (pick #("65" "'relax'" "'N'" "32" "'P'") a) (pick *print-texts* b))))
   (lambda (a b c)
     (consume c (format nil "tex.~A(~A)" (pick #("print" "sprint" "write" "tprint" "cprint") a)
                        (pick #("" "nil" "{}" "true" "1" "1, 2" "{1, 2}" "print" "2, nil, 'x'") b))))
   (lambda (a b c)
     (list (format nil "\\def\\R{\\directlua{tex.print(~A~A)}}" (pick *catcode-tables* c)
                   (print-arguments a b c))
           "\\message{\\R}\\edef\\S{\\R\\R}\\show\\S"))
   (lambda (a b c)
     (list (lua "tex.print(bs..'message{1}', bs..[[directlua{tex.print(~A)}]], bs..'message{2}')"
                (pick #("bs..'message{in}'" "'{}'" "bs..'relax'" "bs..'message{'..bs..'N}'") a))
           (lua "tex.~A(bs..'message{'..~A..'}')" (pick #("print" "sprint") b)
                (pick *print-texts* c))))))

;;; The token library.

(defparameter *int-inputs* #("123 " "-7 " "\"FF " "'17 " "\\count5 " "\\N " "x" "99999999999 "
                             "+-+3 " "`a " "\\cA " "1.5 " "\\dimen0 " "\\relax "))
(defparameter *dimen-inputs* #("1pt " "2.5em " "-3 true cm " "\\dimen0 " "1fil " "3mu " "x"
                               "1,5pt " "\\N pt " "4 " "1fill " "16384pt " "\\skip0 " ".5\\dimen0 "))
(defparameter *keyword-inputs* #("to " "TO " " to" "tox" "t" "To be" "\\M" "{to}" "spread"))
(defparameter *text-inputs* #("{a b}" "abc def" "\\M " "\\relax x" "{a\\M b}" "x" "{}" "12.5pt "
                              "{\\P{q}}" "\\P{q}" "a1,b" "{#}" "\\N2 " "\\noexpand\\M "))
(defparameter *defined-inputs* #("\\relax " "x" "\\M " "\\par " "~" "\\N " "\\P " "\\cA "
                                 "\\directlua " "$" " " "\\count "))

(defparameter *cs-inputs* #("\\foo " "\\relax " "x" "\\M " "\\par " "~" "\\\\ " "\\P " "\\cA "
                            "\\directlua " "\\undefined " "$" " " "\\count "))
(defparameter *float-inputs* #("1.5e3 " "-.5 " "1,5 " "x" "12 " "+-1.25E-2 " "1e " ". " "007 "
                               "\\N.5 " "3.e2x"))
(defparameter *token-fields*
  "show(t.command, t.cmdname, t.csname, t.active, t.expandable, t.protected)")

(defun scan (call input)
  "The scanner CALL reading INPUT inside a \\message, which also takes whatever it leaves."
  (list (format nil "\\message{<\\directlua{R = table.pack(~A)}~A>}" call input)
        (lua "show(table.unpack(R, 1, R.n))")))

(defparameter *token-templates*
  (vector
   (lambda (a b c) (declare (ignore b c)) (scan "token.scan_int()" (pick *int-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (scan (format nil "token.scan_dimen(~A)" (pick #("" "true" "false, true" "true, true") b))
           (pick *dimen-inputs* a)))
   (lambda (a b c)
     (scan (format nil "token.scan_keyword~A('~A')" (pick #("" "_cs") c)
                   (pick #("to" "spread" "TO" "" "t") b))
           (pick *keyword-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (scan (format nil "token.~A()" (pick #("scan_word" "scan_string" "scan_argument") b))
           (pick *text-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (scan (format nil "token.scan_argument(~A)" (pick #("false" "true" "nil" "1") b))
           (pick *text-inputs* a)))
   (lambda (a b c) (declare (ignore b c)) (scan "token.scan_csname()" (pick *cs-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (scan (format nil "token.scan_code(~A)" (pick #("" "2048" "4096" "6" "0xFFFF" "0") b))
           (pick *cs-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (scan (format nil "token.~A()" (pick #("scan_float" "scan_real") b))
           (pick *float-inputs* a)))
   (lambda (a b c)
     (declare (ignore c))
     (list (format nil "\\message{<\\directlua{R = token.scan_toks(~A)}~A>}"
                   (pick #("" "false, true" "true" "true, true") b)
                   (pick #("{a\\M b}" "{}" "{##}" "{{x}\\N}" "#1{a#1}") a))
           (lua "show(type(R), R and select(hs, table.unpack(R))) for i, t in ipairs(R or {}) do show(i, t.cmdname, t.csname) end")))
   (lambda (a b c)
     (declare (ignore c))
     (list (format nil "\\message{<\\directlua{t = token.~A()}~A>}"
                   (pick #("get_next" "scan_token") b) (pick *cs-inputs* a))
           (lua "~A show(token.type(t), token.is_token(t), token.get_cmdname(t), token.get_csname(t))"
                *token-fields*)))
   (lambda (a b c)
     (list (format nil "\\message{<\\directlua{local x, y = token.get_next(), token.get_next() token.put_next(~A)}~A~A>}"
                   (pick #("y, x" "{y, x}" "x" "x, y, x" "{}" "" "x, 1" "{x}, y") c)
                   (pick *defined-inputs* a) (pick *defined-inputs* b))))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "t = token.create(~A)"
                (pick #("'relax'" "'M'" "65" "65, 12" "32" "'nosuchname'" "'P'" "123, 1" "'cA'"
                        "''" "nil" "126, 13" "37" "'par'" "'count'" "'hsize'")
                      a))
           (lua "if t then ~A else show(t) end" *token-fields*)
           (format nil "\\message{[\\directlua{if t and t.cmdname ~~= 'undefined_cs' then token.put_next(t~A) end}]}"
                   (pick #("" ", t") b))))
   (lambda (a b c)
     (list (lua "token.set_macro(~A'X', ~A~A)" (pick #("" "1, " "2, " "3, " "99, ") c)
                (pick *print-texts* a) (pick #("" ", 'global'" ", 'other'") b))
           (lua "show(token.get_macro('X'), token.get_meaning('X'))")
           "\\show\\X"))
   (lambda (a b c)
     (list (wrap c (lua "token.set_char('C', ~A~A)" (pick #("65" "0" "1114111" "-1" "'x'") a)
                        (pick #("" ", 'global'") b)))
           "\\show\\C"))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(token.get_macro('~A'), token.get_meaning('~:*~A'), token.is_defined('~:*~A'), token.is_defined('~A', true))"
          (pick #("M" "P" "relax" "nosuch" "cA" "N") a) (pick #("M" "zzz" "relax") b)))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(token.command_id('~A'), token.commands()[~D], token.biggest_char(), token.type(1), token.is_token('x'))"
          (pick #("letter" "relax" "call" "nosuch" "assign_int" "lua_call") a) (mod b 150)))
   (lambda (a b c)
     (list (lua "local f = lua.get_functions_table() f[~D] = function(...) show('called', ...) tex.sprint(~A) end token.set_lua('L', ~:*~:*~D~*~A)"
                (1+ (mod a 5)) (pick *print-texts* b)
                (pick #("" ", 'protected'" ", 'global'" ", 'global', 'protected'") c))
           "\\message{[\\L]}\\edef\\R{\\L}\\show\\R \\show\\L"))
   (lambda (a b c)
     (declare (ignore c))
     (list (format nil "\\message{<\\directlua{token.expand() t = token.get_next()}~A~A>}"
                   (pick #("\\M " "\\N " "\\P{z}" "\\relax " "\\expandafter\\M\\N " "x") a)
                   (pick *cs-inputs* b))
           (lua "show(t.cmdname, t.csname)")))))

;;; Callbacks.

(defparameter *side-file*
  '("\\immediate\\openout1=side.tex "
    "\\immediate\\write1{\\noexpand\\message{side A}}"
    "\\immediate\\write1{\\noexpand\\message{side B}}"
    "\\immediate\\closeout1 "))

(defparameter *line-rewrites*
  #("function(l) return (l:gsub('A', 'B')) end" "function(l) return nil end"
    "function(l) return '' end" "function(l) return l..' ' end"
    "function(l) return bs..'message{<'..l:gsub(bs..bs, '/')..'>}' end"
    "function(l) show(l) end" "function(l) return 12 end" "function(l) return l:upper() end"
    "function(l) error('rewrite failed') end" "function(l) return '  ' end" "false" "true"
    "function(l) return l, 'extra' end"))

(defparameter *callback-templates*
  (vector
   (lambda (a b c)
     (list (lua "show(callback.register('process_input_buffer', ~A))" (pick *line-rewrites* a))
           (pick #("\\message{AAA}" "\\message{A}\\message{a A}" "\\def\\R{A B}\\show\\R"
                   "\\message{trailing}   ")
                 b)
           (pick #("\\message{second A}" "") c)
           "\\directlua{callback.register('process_input_buffer', nil)}"
           "\\message{A restored}"))
   (lambda (a b c)
     (append *side-file*
             (list (lua "callback.register('find_read_file', function(id, name) show('find', id, name) return ~A end)"
                        (pick #("'side.tex'" "'./side.tex'" "name" "nil" "false" "'side'" "12"
                                "'nowhere.tex'")
                              a))
                   (pick #("\\input nonexistent " "\\input side " "\\openin3=other \\message{\\ifeof3 E\\else N\\fi}\\read3 to\\R \\show\\R \\closein3 "
                           "\\input{a b}")
                         b)
                   (pick #("\\message{after}" "\\directlua{callback.register('find_read_file', nil)}\\input side ") c))))
   (lambda (a b c)
     (append *side-file*
             (list (lua "local n = 0 callback.register('open_read_file', function(name) show('open', name) return ~A end)"
                        (pick #("{reader = function(t) n = n + 1 if n < 3 then return bs..'message{line '..n..'}' end end, close = function(t) show('close', n) end}"
                                "{reader = function() return nil end}"
                                "{reader = function() n = n + 1 if n == 1 then return '' elseif n == 2 then return bs..'message{x}  ' end end}"
                                "{}" "nil"
                                "{reader = function() n = n + 1 if n < 3 then return 5 end end}"
                                "{reader = function() error('reader failed') end}")
                              a))
                   (pick #("\\input side " "\\openin3=side \\read3 to\\R \\show\\R \\read3 to\\R \\show\\R \\closein3 ")
                         b)
                   (pick #("\\message{after}" "\\directlua{callback.register('open_read_file', nil)}\\input side ") c))))
   (lambda (a b c)
     (list (lua "callback.register('process_output_buffer', ~A)"
                (pick #("function(s) return (s:gsub('written', 'WRITTEN')) end"
                        "function(s) return nil end"
                        "function(s) return s..bs..'relax' end"
                        "function(s) return {} end" "false")
                      a))
           "\\immediate\\openout2=out.tex "
           (format nil "\\immediate\\write2{\\noexpand\\message{~A}}" (pick #("written" "a b" "") b))
           (format nil "\\immediate\\write~A{to terminal}" (pick #("16" "-1" "18") c))
           "\\immediate\\closeout2 \\directlua{callback.register('process_output_buffer', nil)}"
           "\\input out "))
   (lambda (a b c)
     (append *side-file*
             (list (lua "callback.register('~A', function(...) show('~:*~A', ...) end)"
                        (pick #("start_file" "stop_file") a))
                   (when (oddp b) (lua "callback.register('stop_file', function(...) show('stop', ...) end)"))
                   "\\input side "
                   (pick #("\\message{after}" "\\directlua{callback.register('start_file', nil) callback.register('stop_file', nil)}\\input side ") c))))
   (lambda (a b c)
     (list (lua "callback.register('~A', function() show('~:*~A', status.lasterrorstring, status.lastluaerrorstring, status.lastwarningstring, status.lastwarningtag) ~A end)"
                (pick #("show_error_message" "show_error_hook" "show_lua_error_hook"
                        "show_ignored_error_message" "show_warning_message")
                      a)
                (pick #("" "show(status.lasterrorcontext)" "status.resetmessages()") c))
           (pick #("\\undefinedcs " "\\directlua{error('lua failed')}" "\\count300=\\relax "
                   "\\directlua{tex.error('from lua', {'help'})}" "\\directlua{token.create(65, 9)}"
                   "\\errmessage{user error}")
                 b)
           "\\message{after}"))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(callback.register(~A)) show(callback.find(~A))"
          (pick #("'hpack_filter', print" "'nosuch', print" "1, print" "'kerning'"
                  "'kerning', 5" "'kerning', false" "'', print" "'start_run', true" "")
                a)
          (pick #("'hpack_filter'" "'kerning'" "'nosuch'" "1" "" "'start_run'") b)))
   (lambda (a b c)
     (declare (ignore b c))
     (list (lua "callback.register('~A', print)"
                (pick #("hpack_filter" "find_read_file" "linebreak_filter" "wrapup_run") a))
           (lua "local l = callback.list() local n, on = 0, {} for k, v in pairs(l) do n = n + 1 if v then on[rawlen(on) + 1] = k end end table.sort(on) show(n, table.concat(on, ','))")
           (lua "callback.register('find_read_file', nil) callback.register('wrapup_run', nil)")))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "callback.register('stop_run', ~A)"
                (pick #("function() texio.write_nl('bye') end" "false" "function() error('stop failed') end")
                      a))
           (pick #("\\message{x}" "\\undefinedcs ") b)))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "callback.register('process_jobname', ~A)"
                (pick #("function(s) return s..'-x' end" "function(s) return nil end"
                        "function(s) return 5 end" "false")
                      a))
           (pick #("\\message{\\jobname}" "\\edef\\R{\\jobname}\\show\\R"
                   "\\directlua{show(tex.jobname)}")
                 b)))))

;;; Lua errors, texio, status.

(defparameter *lua-failures*
  #("error('boom')" "local x = nil; x.y = 1" "tex.print(" "error({})" "error()" "error('lvl', 2)"
    "error('lvl0', 0)" "local function f() error('deep') end local function g() f() end g()"
    "tex.error('my error', {'help one', 'help two'})" "tex.error('plain')" "tex.error()"
    "tex.error('long', {'a','b','c','d','e','f','g'})" "nosuchfunction()" "error(12)"
    "error(setmetatable({}, {__tostring = function() return 'custom' end}))"
    "string.rep()" "tex.count[1]='x'" "tex.setcount(70000, 1)" "tex.dimen[1]={}"
    "tex.setcatcode(1114112, 1)" "tex.enableprimitives('a')" "token.scan_keyword()"
    "texio.write()" "texio.write({})" "texio.write('log', {})" "tex.settoks(1, 5)"
    "tex.sp({})" "tex.sp('1xx')" "tex.setlccode(1, -5)" "tex.runtoks(70000)"
    "local t = {} for i = 1, 30 do t = {t} end local function r(n) if n == 0 then error('nested') end r(n - 1) end r(25)"
    "coroutine.wrap(function() error('in coroutine') end)()" "pcall(error, 'caught') show('fine')"
    "tex.print(tex.nosuch.field)" "xpcall(function() error('traced') end, function(m) show(debug.traceback(m)) end)"
    "debug.traceback = nil error('no traceback')" "status.setexitcode('x')"
    "tex.scale('x', 1)" "tex.round(1e20)" "tex.scale(1e10, 1e10)"))

(defparameter *error-templates*
  (vector
   (lambda (a b c)
     (declare (ignore b c))
     (list (lua "~A" (pick *lua-failures* a)) "\\message{after}"))
   (lambda (a b c)
     (list (format nil "\\errorcontextlines=~D " (pick #(5 0 -1 1 100) b))
           (format nil "\\def\\A{\\directlua{~A}}\\def\\B{\\A}\\def\\C#1{\\B#1}" (pick *lua-failures* a))
           (pick #("\\A" "\\B" "\\C{}" "\\edef\\R{\\B}" "\\message{\\C y}") c)))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "lua.name[~D]='~A'" (1+ (mod b 3)) (pick #("myname" "=other" "@file.lua" "") b))
           (format nil "\\directlua~A{~A}" (pick #(" 1 " " 2 " " 3 " " 0 " " name{given}" " name{}" " 4 ") b)
                   (pick *lua-failures* a))))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "function F() ~A end" (pick *lua-failures* a))
           (pick #("\\directlua{F()}" "\\directlua{pcall(F) show(status.lastluaerrorstring)}"
                   "\\directlua{local ok, m = pcall(F) show(ok, type(m) == 'string' and m or type(m))}"
                   "\\directlua{tex.runtoks(function() F() end)}")
                 b)))
   (lambda (a b c)
     (lua "texio.~A(~A~{~A~^, ~})" (pick #("write" "write_nl") a)
          (pick #("" "'term and log', " "'log', " "'term', " "'other', " "16, " "1, " "-5, ") b)
          (subseq '("'x'" "12" "1.5" "'y z'" "''") 0 (1+ (mod c 5)))))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "texio.setescape(~A) texio.write_nl('a'..string.char(~D)..'b') texio.setescape(true)"
                (pick #("false" "true" "0" "1") a) (pick #(1 9 13 27 127 128 255) b))))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(status.~A, status.~A, type(status.list()), status.nosuch)"
          (pick #("ini_version" "luatex_version" "luatex_engine" "luatex_revision" "input_ptr"
                  "linenumber" "filename" "log_name" "output_active" "kpse_used" "safer_option"
                  "shell_escape" "lasterrorstring" "total_pages" "luatex_hashtype"
                  "luatex_hashchars" "development_id" "callbacks" "linenumber")
                a)
          (pick #("hash_size" "hash_extra" "buf_size" "stack_size" "nest_size" "param_size"
                  "save_size" "max_strings" "obj_tab_size" "dest_names_size" "pdf_mem_size")
                b)))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "tex.show_context()")
           (format nil "\\def\\A{\\directlua{tex.show_context() ~A}}\\A"
                   (pick #("" "tex.sprint(bs..'relax ') tex.show_context()") a))
           (format nil "\\message{\\directlua{~A}}"
                   (pick #("show(tex.getlocallevel())" "tex.show_context()") b))))))

;;; Lua functions, bytecode, escaping and the smaller parts of tex.

(defparameter *misc-templates*
  (vector
   (lambda (a b c)
     (list (lua "lua.get_functions_table()[~D] = function(...) show('fn', ...) tex.sprint(~A) end"
                (1+ (mod a 4))
                (pick #("bs..'relax '" "bs..'message{fn}'" "bs..'relax'..bs..'relax '" "''"
                        "bs..'show'..bs..'N'")
                      b))
           (format nil "\\message{[\\luafunction~D]}" (1+ (mod (+ a (floor c 4)) 5)))
           (format nil "\\luadef\\F~D \\message{[\\F]}\\show\\F" (1+ (mod a 4)))
           (format nil "~A\\luadef\\G~D \\count1=1\\G \\show\\G"
                   (pick #("" "\\protected" "\\global" "\\long") c) (1+ (mod a 4)))
           (format nil "\\count1=1\\luafunctioncall~D \\message{|}" (1+ (mod a 4)))))
   (lambda (a b c)
     (list (lua "lua.setbytecode(~D, ~A)" (1+ (mod a 3))
                (pick #("load('tex.sprint(bs..[[relax ]])')" "function() show('bc') end"
                        "load('show(...)')")
                      b))
           (format nil "\\message{[\\luabytecode~D]}\\luabytecodecall~:*~D " (1+ (mod a 3)))
           (lua "show(type(lua.getbytecode(~D)), lua.bytecode[~:*~D] ~A nil)" (1+ (mod a 3))
                (pick #("==" "~=") c))))
   (lambda (a b c)
     (declare (ignore c))
     (list (format nil "\\message{\\luaescapestring{~A}}"
                   (pick #("a\"b" "a\\string\\c'd" "x\\M y" "{n}" "a^^Jb" "\\par" "a\\noexpand\\M"
                           "#" "~" "\\N\\N")
                         a))
           (format nil "\\edef\\R{\\luaescapestring{~A}}\\show\\R"
                   (pick #("q'q" "\\string\\\\" "a b" "") b))))
   (lambda (a b c)
     (lua "local s = tex.scale(~*~A, ~A) show(tex.round(~:*~:*~:*~A), type(s), type(s) == 'table' and s[1] or s, type(s) == 'table' and s[2], type(s) == 'table' and s.x, tex.number(~*~*~A), tex.romannumeral(~A))"
          (pick #("1.5" "-1.5" "2.4" "0" "'7'" "2147483646.4") a)
          (pick #("10" "{1, 2.5, x = 3, 'y'}" "-7" "'z'") b) (pick #("2" "0.5" "-1.5" "1e3") c)
          (pick #("12" "-3" "1.9" "'4'") a) (pick #("1994" "0" "-5" "4999" "12.7") b)))
   (lambda (a b c)
     (lua "show(tex.sp(~A), tex.badness(~A, ~A))" (pick *dimensions* a)
          (pick #("0" "100" "65536" "7230585" "-1") b) (pick #("0" "100" "65536" "1663497") c)))
   (lambda (a b c)
     (list (lua "tex.init_rand(~D) show(tex.uniform_rand(~D), tex.uniformdeviate(~:*~D), tex.normal_rand())"
                (pick #(5 0 123456 -3) a) (pick #(100 1 65536 -10 0) b))
           (format nil "\\directlua{tex.lua_math_randomseed(~D) show(tex.lua_math_random(~A))}"
                   (pick #(1 42) a) (pick #("" "10" "5, 6" "0" "3, 1") c))
           "\\message{\\uniformdeviate 1000 }"))
   (lambda (a b c)
     (list (wrap c (lua "tex.setcatcode(~A~D, ~D)" (pick #("" "'global', " "2, " "'global', 3, ") b)
                        (pick #(65 126 37 1114111) a) (pick #(11 12 13 14 9 0 15) (floor b 4))))
           (lua "show(tex.getcatcode(~D), tex.getcatcode(2, ~:*~D), tex.catcode[~:*~D])"
                (pick #(65 126 37 1114111) a))
           (format nil "\\showthe\\catcode~D \\catcode~:*~D=~D " (pick #(65 126 37 1114111) a)
                   (pick #(11 12 14 12) a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.set~Acode(~A~D, ~D~A)" (pick #("lc" "uc" "sf") a)
                        (pick #("" "'global', ") b) (pick #(65 97 255 1114111) (floor a 3))
                        (pick #(97 0 65 999 32767) (floor b 2)) (pick #("" ", 66") c)))
           (lua "show(tex.getlccode(~D), tex.getuccode(~:*~D), tex.getsfcode(~:*~D), tex.lccode[~:*~D], tex.sfcode[~:*~D])"
                (pick #(65 97 255 1114111) (floor a 3)))
           (format nil "\\showthe\\lccode~D \\showthe\\uccode~:*~D \\showthe\\sfcode~:*~D "
                   (pick #(65 97 255 1114111) (floor a 3)))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setmathcode(~A~D, ~A)" (pick #("" "'global', ") b)
                        (pick #(65 43 1114111) a)
                        (pick #("1, 2, 3" "{7, 255, 1114111}" "0, 0, 0" "8, 0, 0" "1, 2") (floor b 2))))
           (lua "show(tex.getmathcodes(~D)) show(table.unpack(tex.getmathcode(~:*~D)))"
                (pick #(65 43 1114111) a))
           (format nil "\\showthe\\Umathcode~D " (pick #(65 43 1114111) a))))
   (lambda (a b c)
     (list (wrap c (lua "tex.setdelcode(~A~D, ~A)" (pick #("" "'global', ") b)
                        (pick #(40 91 1114111) a)
                        (pick #("1, 2, 3, 4" "{0, 40, 3, 0}" "-1, 0, 0, 0" "1, 2") (floor b 2))))
           (lua "show(tex.getdelcodes(~D)) show(table.unpack(tex.getdelcode(~:*~D)))"
                (pick #(40 91 1114111) a))
           (format nil "\\showthe\\delcode~D " (pick #(40 91 1114111) a))))
   (lambda (a b c)
     (declare (ignore c))
     (list (lua "local p = tex.primitives() local e = tex.extraprimitives(~A) table.sort(e) show(rawlen(p), rawlen(e), e[1], e[rawlen(e)])"
                (pick #("" "'etex'" "'tex'" "'core'" "'luatex'" "'etex', 'luatex'" "'nosuch'" "5")
                      a))
           (lua "tex.enableprimitives('~A', {~A})" (pick #("x" "" "zz") b)
                (pick #("'relax'" "'directlua', 'nosuch'" "" "'expanded', 5, 'par'") a))
           (format nil "\\show\\~Arelax \\show\\~:*~Adirectlua \\show\\~:*~Aexpanded "
                   (pick #("x" "" "zz") b))))
   (lambda (a b c)
     (declare (ignore c))
     (lua "local h = {} for _, n in ipairs(tex.hashtokens()) do h[n] = true end show(h.M, h.relax, h.nosuch~D, h.~A)"
          a (pick #("cA" "directlua" "P" "X") b)))
   (lambda (a b c)
     (list (format nil "\\toks~D={\\message{run ~D}\\count1=~D }" (pick #(0 5 300) a) b c)
           (lua "tex.runtoks(~A~A) show(tex.count[1], tex.getlocallevel())"
                (pick #("0" "5" "300" "'tA'" "'nosuch'") a)
                (pick #("" ", true" ", false, true" ", true, true") b))
           (lua "tex.runtoks(function() tex.sprint(bs..'message{fn ~D}') end) show('done')" c)))
   (lambda (a b c)
     (declare (ignore c))
     (list (format nil "\\toks0={\\def\\R{r~D}\\directlua{show(tex.getlocallevel())}}" a)
           (pick #("{\\directlua{tex.runtoks(0, false, true)}\\show\\R}"
                   "\\edef\\S{\\directlua{tex.runtoks(0)}}\\show\\R \\show\\S"
                   "\\def\\S{\\directlua{tex.runtoks(0, true)}\\relax}\\S \\show\\R"
                   "\\directlua{tex.runtoks(0) tex.quittoks()}\\show\\R")
                 b)))
   (lambda (a b c)
     (declare (ignore b c))
     (lua "local n = tex.getnest() show(tex.getnest('ptr'), n.mode, n.prevgraf, n.prevdepth, n.spacefactor, n.modeline, tex.nest[0].mode, tex.nest.ptr, tex.getnest(~D), tex.getmodevalues()[n.mode])"
          (pick #(1 5 -1) a)))
   (lambda (a b c)
     (declare (ignore b c))
     (list (lua "tex.definefont(~A'F', 0)" (pick #("" "true, " "false, ") a))
           "\\show\\F"
           (lua "show(tex.fontname(0), tex.fontidentifier(0))")))
   (lambda (a b c)
     (declare (ignore c))
     (lua "show(lua.getcalllevel(), lua.getstacktop(), lua.version, type(lua.get_functions_table()), lua.name[~D], lua.getluaname(~:*~D)) lua.setluaname(~:*~D, ~A) show(lua.name[~:*~:*~D])"
          (1+ (mod a 3)) (pick #("'nm'" "nil" "'=x'") b)))))

;;; Programs.

(defparameter *families*
  (vector *register-templates* *print-templates* *token-templates* *callback-templates*
          *error-templates* *misc-templates*))

(defun family-program (index statements)
  (program (loop for statement in statements
                 append (remove nil (render-with (aref *families* index) statement)))))

(def-generator mixed-statement ()
  (generator (tuple (integer 0 5) (statement))))

(defun mixed-program (statements)
  (program (loop for (family statement) in statements
                 append (remove nil (render-with (aref *families* family) statement)))))
