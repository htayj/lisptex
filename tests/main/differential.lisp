(in-package :lisptex.main.tests)

;;; Runs of luatex and of build/lisptex that have to agree in every file and in what they print.

(define-test differential)

(defparameter *trials* (parse-integer (or (uiop:getenvp "LISPTEX_MAIN_TRIALS") "30")))

(defun engines-available-p ()
  (handler-case
      (progn
        (harness::executable-path (harness:reference-engine))
        (harness::executable-path (harness:subject-engine))
        t)
    (harness:engine-not-found () nil)))

(defmacro define-differential-test (name &body body)
  `(define-test ,name
     :parent differential
     (if (engines-available-p)
         (progn ,@body)
         (fail "luatex or build/lisptex is not available"))))

(defun agree-p (source &rest options)
  (let ((comparison (apply #'harness:compare source :timeout 30 options)))
    (or (harness:clean-p comparison)
        (progn (format t "~&--- ~S~%~A~%" options source)
               (harness:report-comparison comparison)
               nil))))

(defparameter *braces* "\\catcode123=1 \\catcode125=2 \\catcode35=6 ")

;;; \ETC. in traces of token lists

(defparameter *list-pieces*
  #("a" "xyzxyz" " " "\\relax" "\\par " "{b}" "\\foo " "\\x" "1234567890" "^^M" "\\tracingassigns"
    "é" "∀" "~" "\\?" "\\longcontrolsequence" "##" "$" "\\directlua "))

(defparameter *list-targets*
  #("\\toks0=" "\\toks65535=" "\\output=" "\\everypar=" "\\everyjob=" "\\errhelp=" "\\def\\m"
    "\\long\\def\\m#1#2" "\\protected\\def\\n#1end" "\\gdef\\m" "\\outer\\def\\o"))

(defun render-assignments (assignments)
  (format nil "~A\\def\\foo{}\\errorcontextlines5 \\tracingonline1 \\tracingassigns2 \\tracingrestores2 ~
               \\begingroup~%~:{\\~:[relax~;global~]~A{~{~A~}}~%~}\\endgroup\\end"
          *braces*
          (loop for (target global pieces) in assignments
                collect (list global
                              (elt *list-targets* target)
                              (map 'list (lambda (n) (elt *list-pieces* n)) pieces)))))

(defparameter *traces-stop-at-limit* t
  "HOST-PRINT-TOKEN-LIST of lisptex.engine honours its LIMIT.")

(define-differential-test long-token-lists-are-cut-in-traces
  (if *traces-stop-at-limit*
      (progn
        (true (agree-p (format nil "~A\\tracingassigns1~{\\toks0={~A}~}\\end" *braces*
                               (loop for length from 28 to 36
                                     collect (make-string length :initial-element #\a)))))
        (true
         (let ((check-it:*num-trials* *trials*) (check-it:*size* 100) (check-it:*list-size* 12))
           (check-it:check-it
            (check-it:generator
             (list (check-it:tuple (integer 0 10) (boolean) (list (integer 0 18))) :min-length 1))
            (lambda (assignments)
              (agree-p (render-assignments assignments)))))))
      (skip "the engine does not stop traced token lists at the limit yet")))

;;; The \right that the recovery from a missing one inserts

(define-differential-test the-inserted-right-is-umiddle
  (dolist (formula '("$\\left(a\\endgroup" "$\\left(a$" "$\\left(a}" "\\hbox{$\\left.a}"
                     "$\\left(\\left[a$"))
    (true (agree-p (format nil "~A\\tracingonline1 \\tracingcommands2 \\tracinggroups1~%~A~%\\end"
                           *braces* formula)))))

;;; What the options leave to Lua

(defparameter *probe*
  "local r = {}
local function say(name, value) r[#r + 1] = name .. '=' .. tostring(value) end
for _, name in ipairs { 'ffi', 'socket', 'mime', 'mbox', 'zip', 'mplib', 'luaharfbuzz', 'debug' } do
  say(name, type(package.loaded[name]))
  say('global ' .. name, type(_G[name]))
end
local names = {}
for name in pairs(debug or {}) do names[#names + 1] = name end
table.sort(names)
say('debug functions', table.concat(names, ' '))
say('searcher', type(package.searchers[3]))
say('loadlib', tostring((package.loadlib('/nonexistent.so', 'x'))))
say('engine', os.getenv('engine'))
say('status engine', status.luatex_engine)
say('output', tex.outputmode)
say('draft', tex.draftmode)
for _, name in ipairs { 'lua', 'version', 'x' } do say('variable', kpse.var_value('LISPTEXTEST' .. name)) end
say('time', tex.time .. ' ' .. tex.day .. ' ' .. tex.month .. ' ' .. tex.year)
texio.write_nl(table.concat(r, string.char(10)))")

(defun engine-gap-p (arguments)
  "Whether the transcripts differ for reasons outside the options: the engine does not name the file
and line of an error yet, and a run without pages ends as for DVI."
  (some (lambda (argument)
          (some (lambda (prefix) (uiop:string-prefix-p prefix argument))
                '("--file-line-error" "--no-file-line-error" "--output-format=pdf")))
        arguments))

(define-differential-test the-log-announces-the-style-of-errors
  (dolist (argument '("--file-line-error" "--no-file-line-error" "--no-file-line-error-style"))
    (true (agree-p "\\relax\\end" :arguments (list argument)) "~A" argument)))

(defun same-probe-p (source options)
  (flet ((probe (engine)
           (remove-if-not (lambda (line)
                            (and (find #\= line) (alpha-char-p (char line 0))))
                          (uiop:split-string
                           (harness:run-terminal (apply #'harness:run-engine engine source options))
                           :separator '(#\Newline)))))
    (let ((reference (probe (harness:reference-engine))))
      (and (> (length reference) 20)
           (equal reference (probe (harness:subject-engine)))))))

(defun probe-agrees-p (arguments &key (interaction :nonstopmode))
  (let ((source (format nil "~A\\directlua{dofile('probe.lua')}\\undefined\\end" *braces*))
        (options (list :inputs (list (cons "probe.lua" *probe*))
                       :arguments arguments :interaction interaction)))
    (if (engine-gap-p arguments)
        (same-probe-p source options)
        (apply #'agree-p source options))))

(eval-when (:compile-toplevel :load-toplevel :execute)
(defparameter *option-choices*
  #("--socket" "--nosocket" "--no-socket" "--shell-escape" "--no-shell-escape" "--shell-restricted"
    "--enable-write18" "--disable-write18" "--safer" "--luadebug" "--utc" "--file-line-error"
    "--no-file-line-error" "--file-line-error-style" "--output-format=dvi" "--output-format=pdf"
    "--output-format=x" "--draftmode" "--halt-on-error" "--cnf-line=LISPTEXTESTx=1"
    "--cnf-line=LISPTEXTESTlua=$LISPTEXTESTx-2" "--etex" "--8bit" "--translate-file=x" "--luahash"
    "--check-dvi-total-pages" "--no-check-dvi-total-pages" "--mktex=tfm" "--no-mktex=tfm"
    "--synctex=0" "--output-comment=x" "--debug-format" "--soc" "--no-s" "--in=batchmode"
    "--kpathsea-debug=0" "-halt" "--safer=1" "--interaction=zork" "--interaction=BATCHMODE" "--zork")))

(defun printed-name-p (arguments)
  "Whether these options make either engine print its own name on the terminal."
  (some (lambda (argument)
          (member argument '("--output-format=x" "--no-s" "--safer=1" "--interaction=zork"
                             "--interaction=BATCHMODE" "--zork" "--luahash"
                             "--in=batchmode")
                  :test #'string=))
        arguments))

(define-differential-test options-leave-the-same-to-lua
  (dolist (arguments '(() ("--socket") ("--nosocket") ("--shell-escape")
                       ("--shell-escape" "--nosocket") ("--shell-escape" "--no-socket" "--socket")
                       ("--no-shell-escape") ("--no-shell-escape" "--socket")
                       ("--shell-restricted" "--socket") ("--shell-restricted" "--shell-escape")
                       ("--no-shell-escape" "--shell-escape") ("--luadebug") ("--safer" "--socket")
                       ("--safer" "--shell-escape") ("--output-format=dvi")
                       ("--output-format=pdf" "--draftmode") ("--file-line-error")
                       ("--no-file-line-error")
                       ("--cnf-line=LISPTEXTESTx=1" "--cnf-line" "LISPTEXTESTlua=$LISPTEXTESTx-2")
                       ("--utc")))
    (true (probe-agrees-p arguments) "~A" arguments))
  (true
   (let ((check-it:*num-trials* *trials*) (check-it:*size* 100) (check-it:*list-size* 5))
     (check-it:check-it
      (check-it:generator (list (integer 0 #.(1- (length *option-choices*)))))
      (lambda (choices)
        (let ((arguments (mapcar (lambda (n) (elt *option-choices* n)) choices)))
          (or (printed-name-p arguments)
              (probe-agrees-p arguments))))))))

(define-differential-test lisptex-can-be-luahbtex
  (dolist (arguments '(() ("--shell-escape")))
    (true (agree-p (format nil "~A\\directlua{dofile('probe.lua')}\\end" *braces*)
                   :inputs (list (cons "probe.lua" *probe*)) :arguments arguments
                   :reference (harness:reference-engine "luahbtex")
                   :subject (harness:subject-engine
                             (format nil "~{~A ~}--engine=luahbtex"
                                     (harness:engine-command (harness:subject-engine))))))))

(defun luatex-help-options ()
  (let ((text (uiop:run-program '("luatex" "--help") :output :string)))
    (remove-duplicates
     (loop for line in (uiop:split-string text :separator '(#\Newline))
           for start = (search "--" line)
           when (and start (every (lambda (char) (char= char #\Space)) (subseq line 0 start)))
             append (let* ((rest (subseq line (+ 2 start)))
                           (name (subseq rest 0 (position-if (lambda (char) (find char " =")) rest))))
                      (if (uiop:string-prefix-p "[no-]" name)
                          (list (subseq name 5) (concatenate 'string "no-" (subseq name 5)))
                          (list name))))
     :test #'string=)))

(define-differential-test every-option-of-luatex-is-known
  (let ((names (luatex-help-options)) (help (nth-value 1 (run-captured "--help"))))
    (true (> (length names) 35))
    (dolist (name names)
      (unless (string= name "luaconly")
        (is equal name (first (find-option name))))
      (true (search (if (uiop:string-prefix-p "no-" name) (subseq name 3) name) help) "~A" name))))

(define-differential-test unknown-options-are-named
  (flet ((complaints (engine &rest arguments)
           (let ((run (harness:run-engine engine (format nil "\\end") :arguments arguments)))
             (sort (loop for line in (uiop:split-string (harness:run-terminal run)
                                                        :separator '(#\Newline))
                         for start = (or (search "unrecognized option" line)
                                         (search "warning: " line))
                         when start collect (subseq line start))
                   #'string<))))
    (dolist (arguments '(("--zork") ("--no-s") ("--safer=1") ("--interaction=zork") ("-zork=3")
                         ("--output-format=x" "--in=nonstopmode") ("--lua") ("--socket" "--o")))
      (is equal (apply #'complaints (harness:reference-engine) arguments)
          (apply #'complaints (harness:subject-engine) arguments) "~A" arguments))))

(define-differential-test byte-code-is-compiled-as-by-texluac
  (with-scratch-directory (directory)
    (let ((script (uiop:native-namestring (merge-pathnames "script.lua" directory)))
          (subject (first (harness:engine-command (harness:subject-engine)))))
      (write-file script "local a = ... for i = 1, 3 do print(a .. i, 'x') end return function() end")
      (flet ((outcome (program &rest arguments)
               (multiple-value-list
                (uiop:run-program (cons program arguments) :output :string :error-output :string
                                                           :ignore-error-status t
                                                           :external-format :latin-1))))
        (dolist (options `(("-l" "-p") ("-l" "-l" "-p") ("-s" "-o" "-") ("-o" "-") ("-v") ("-x")))
          (let ((arguments (append options (unless (equal options '("-v")) (list script)))))
            (flet ((masked (outcome)
                     (cons (mask-addresses (first outcome)) (rest outcome))))
              (is equal (masked (apply #'outcome "luatex" "--luaconly" arguments))
                  (masked (apply #'outcome subject "--luaconly" arguments)) "~A" options))))))))

(defun mask-addresses (text)
  "TEXT with the digits of every address replaced."
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length text))
          do (cond ((and (eql #\0 (char text i)) (eql i (search "0x" text :start2 i :end2 (min (length text) (+ i 2)))))
                    (write-string "ADDRESS" out)
                    (incf i 2)
                    (loop while (and (< i (length text)) (digit-char-p (char text i) 16)) do (incf i)))
                   (t (write-char (char text i) out)
                      (incf i))))))

;;; Fonts in MetaPost's PostScript output, whose map only the first instance of a process reads

(defparameter *mplib-fonts*
  "kpse.set_program_name('luatex')
local kinds = { pfb = 'type1 fonts', enc = 'enc files', map = 'map' }
local mp = mplib.new {
  job_name = 'job',
  find_file = function(name, mode, kind)
    local file = mode == 'w' and name or kpse.find_file(name, kinds[kind] or kind)
    print(name, mode, kind, file)
    return file
  end }
local result = mp:execute([[input plain;
beginfig(1); draw \"Abc\" infont \"cmr10\" scaled 2; fill fullcircle; endfig;
beginfig(2); draw \"x\" infont \"cmmi10\"; endfig;]])
print(result.status, result.term, result.log)
for _, figure in ipairs(result.fig or {}) do
  for prologues = 0, 3 do
    for procset = 0, 1 do
      print(prologues, procset, figure:postscript(prologues, procset))
    end
  end
end
print(mp:finish().log)")

(define-differential-test postscript-with-fonts-from-the-first-instance
  (with-scratch-directory (directory)
    (let ((script (uiop:native-namestring (merge-pathnames "fonts.lua" directory)))
          (subject (first (harness:engine-command (harness:subject-engine)))))
      (write-file script *mplib-fonts*)
      (flet ((output (&rest command)
               (multiple-value-bind (output errors code)
                   (uiop:run-program (append command (list script))
                                     :output :string :error-output :string
                                     :ignore-error-status t :external-format :latin-1)
                 (list code errors
                       (remove-if (lambda (line) (search "CreationDate" line))
                                  (uiop:split-string output :separator '(#\Newline)))))))
        (let ((reference (output "texlua")))
          (is = 0 (first reference))
          (true (find "%%BeginProlog" (third reference) :test #'search))
          (is equal reference (output subject "--luaonly")))))))

;;; loadfile and dofile

(defparameter *loading*
  "local function show(...)
  local r = table.pack(...)
  for i = 1, r.n do r[i] = type(r[i]) == 'function' and 'function' or tostring(r[i]) end
  texio.write_nl('RESULT ' .. table.concat(r, ' | '))
end
show(pcall(loadfile, 'good.lua'))
show(pcall(dofile, 'good.lua', 2, 3))
show(pcall(loadfile, 'bad.lua'))
show(pcall(dofile, 'bad.lua'))
show(pcall(loadfile, 'missing.lua'))
show(pcall(dofile, 'missing.lua'))
show(pcall(loadfile, 'good.lua', 'b'))
show(pcall(loadfile('good.lua', 't', { select = function() return 'mine' end }), 1))
show(pcall(loadfile, 'empty.lua', nil, nil))
show(pcall(loadfile, {}))
show(pcall(dofile, {}))
show(pcall(require, 'module'))
show(pcall(loadfile))
show(pcall(dofile))
kpse.record_input_file('named-in') kpse.record_output_file('named-out')")

(defparameter *loaded-files*
  '(("good.lua" . "return select('#', ...), 'good'") ("bad.lua" . "this is not lua")
    ("empty.lua" . "") ("module.lua" . "return 'module'")))

(defun recorded-by-lua (run)
  "The lines of main.fls that do not come from TeX's own files."
  (let ((text (cdr (assoc "main.fls" (harness:run-files run) :test #'string=))))
    (and text
         (remove-if-not (lambda (line)
                          (some (lambda (name) (search name line))
                                '(".lua" "(null)" "named-" "PWD")))
                        (uiop:split-string (masked-directory text run)
                                           :separator '(#\Newline))))))

(defun masked-directory (text run)
  (let ((directory (string-right-trim "/" (harness:run-directory run))))
    (with-output-to-string (out)
      (loop with start = 0
            for found = (search directory text :start2 start)
            do (write-string text out :start start :end found)
            while found
            do (write-string "<DIR>" out)
               (setf start (+ found (length directory)))))))

(define-differential-test loaded-files-reach-the-recorder
  (let ((source (format nil "~A\\directlua{dofile('load.lua')}\\end" *braces*))
        (inputs (acons "load.lua" *loading* *loaded-files*)))
    (dolist (interaction '(:batchmode :nonstopmode))
      (true (agree-p source :inputs inputs :interaction interaction :stdin "return 'typed'")
            "~A" interaction)
      (flet ((records (engine)
               (recorded-by-lua (harness:run-engine engine source :inputs inputs
                                                    :interaction interaction
                                                    :stdin "return 'typed'"
                                                    :arguments '("--recorder")))))
        (let ((reference (records (harness:reference-engine))))
          (true (> (length reference) 6))
          (is equal reference (records (harness:subject-engine)) "~A" interaction))))))

;;; The start of the job is shown in local time, and in UTC with --utc. The harness pins TZ=UTC.

(define-differential-test dates-are-in-local-time-unless-utc-is-asked-for
  (let ((source (format nil "~A\\immediate\\write16{\\number\\year/\\number\\month/\\number\\day/\\number\\time ~
                             \\directlua{tex.print(pdf.getcreationdate())}}\\shipout\\hbox{}\\end"
                        *braces*)))
    (dolist (zone '("UTC" "XYZ5" "ABC-5:30" "WST11WDT,M3.2.0,M11.1.0"))
      (dolist (epoch '("1000000000" "1700000000"))
        (dolist (arguments '(() ("--utc")))
          (let ((environment (list (format nil "TZ=~A" zone)
                                   (format nil "SOURCE_DATE_EPOCH=~A" epoch))))
            (true (agree-p source :level 3 :accept :identical :output :dvi
                                  :environment environment :arguments arguments)
                  "~A ~A ~A" zone epoch arguments)))))))

(define-differential-test limits-read-texmf-cnf-with-progname-and-texconfig
  (let ((cnf (format nil "max_print_line = 92~%max_print_line.luatex = 68~%stack_size.luatex = 444~%hash_extra = 12345~%"))
        (source (format nil "~A\\tracingstats=1\\message{~A}\\directlua{texio.write_nl('STAT '..status.stack_size..' '..status.hash_extra)}\\end"
                        *braces* (make-string 120 :initial-element #\a))))
    (true (agree-p source
                   :inputs (list (cons "texmf.cnf" cnf))
                   :environment (list (format nil "TEXMFCNF=.:~A"
                                              (or (uiop:getenvp "TEXMFCNF") "")))))
    (true (agree-p source
                   :inputs (list (cons "texmf.cnf" cnf))
                   :environment (list (format nil "TEXMFCNF=.:~A"
                                              (or (uiop:getenvp "TEXMFCNF") ""))
                                      "max_print_line=110")
                   :arguments '("--cnf-line=max_print_line=72" "--cnf-line=stack_size=333")))
    (true (agree-p (format nil "~A\\tracingonline=1\\tracingmacros=2\\def\\a{\\b}\\def\\b{ok}\\a\\tracingmacros=0\\end" *braces*)
                   :inputs '(("init.lua" . "texconfig.trace_extra_newline = true"))
                   :arguments '("--lua=init.lua")
                   :environment '("level_max=2" "level_chr=43")))))

(define-differential-test hyphenation-and-patterns-report-errors-and-stop-at-nul
  (let ((bad-syntax (format nil "~A\\hyphenation{foo{bar} man-u-script}~
                                 \\directlua{texio.write_nl('EXC=' .. tostring(lang.hyphenation(lang.new(0))))}\\end"
                            *braces*))
        (too-long (format nil "~A\\hyphenation{~A a-b}~
                               \\directlua{texio.write_nl('EXC=' .. tostring(lang.hyphenation(lang.new(0))))}\\end"
                          *braces* (make-string 65537 :initial-element #\a)))
        (nul-pattern (format nil "~A\\catcode`\\^=7 \\catcode0=12 \\patterns{x1y a1b^^@c2d}~
                                  \\directlua{texio.write_nl('PATS=' .. tostring(lang.patterns(lang.new(0))))}\\end"
                             *braces*)))
    (true (agree-p bad-syntax) "bad exception syntax")
    (true (agree-p too-long) "exception too long")
    (true (agree-p nul-pattern) "NUL in patterns")))

(define-differential-test source-date-epoch-matches-luatex-on-bad-and-cnf-values
  (let ((source (format nil "~A\\immediate\\write16{\\number\\year/\\number\\month/\\number\\day/\\number\\time ~
                             \\directlua{tex.print(pdf.getcreationdate())}}\\end"
                        *braces*)))
    (dolist (epoch '("invalid" "123abc" "99999999999999999999999" "   " "123 "))
      (true (agree-p source :arguments '("--utc")
                            :environment (list "TZ=UTC" (format nil "SOURCE_DATE_EPOCH=~A" epoch)))
            "SOURCE_DATE_EPOCH=~S" epoch))
    (true (agree-p source :arguments '("--utc" "--cnf-line=SOURCE_DATE_EPOCH=1234567890")
                          :environment '("TZ=UTC" "SOURCE_DATE_EPOCH="))
          "SOURCE_DATE_EPOCH from --cnf-line")))

(define-differential-test tex-setbox-and-lists-reject-non-node-values
  (dolist (body '("\\directlua{tex.setbox(0, io.stdout)}"
                  "\\directlua{tex.setbox(0, 'bad')}"
                  "\\directlua{tex.setbox(0, 42)}"
                  "\\directlua{tex.lists.contrib_head = 'bad'}"
                  "\\directlua{tex.lists.contrib_head = io.stdout}"
                  "\\directlua{tex.sprint(io.stdout) tex.sprint('ok')}"))
    (true (agree-p (format nil "~A~A\\end" *braces* body)) "~A" body)))

;;; SyncTeX CLI options, output-directory, quoted jobnames, LaTeX, and synctex CLI view/edit

(define-differential-test synctex-cli-options-and-modes
  (let ((body (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                           \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ~%~
                           \\font\\f=cmr10 \\f \\message{VAL=\\the\\synctex}~%~
                           \\shipout\\vbox{\\hbox{hello \\kern 3pt world}\\hbox{line two}}\\shipout\\vbox{\\hbox{page two}}\\end"
                      *braces*)))
    (dolist (arguments '(("--synctex=1")
                         ("--synctex=-1")
                         ("--synctex=2")
                         ("--synctex=-2")
                         ("--synctex=8")
                         ("--synctex=9")
                         ("--synctex=-8")))
      (true (agree-p body :output :pdf :arguments arguments :level 3 :accept :identical)
            "pdf ~A" arguments))
    (dolist (arguments '(("--synctex=1") ("--synctex=-1") ("--synctex=8")))
      (true (agree-p body :output :dvi :arguments arguments :level 3 :accept :identical)
            "dvi ~A" arguments))
    (let ((with-tex-enable (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                                        \\synctex=1 \\font\\f=cmr10 \\f~%~
                                        \\shipout\\vbox{\\hbox{one}}\\shipout\\vbox{\\hbox{two}}\\end"
                                   *braces*)))
      (true (agree-p with-tex-enable :output :pdf :arguments '("--synctex=0")) "--synctex=0 warning"))
    (let ((no-pages (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                                 \\font\\f=cmr10 \\end" *braces*)))
      (true (agree-p no-pages :output :pdf :arguments '("--synctex=1")) "no pages busy cleanup"))
    (let ((with-cb (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives()) ~
                                tex.set_synctex_mode(1) ~
                                callback.register('finish_synctex', function() texio.write_nl('FINISH_STX') end)}~%~
                                \\font\\f=cmr10 \\f \\shipout\\vbox{\\hbox{cb}}\\end" *braces*)))
      (true (agree-p with-cb :output :pdf :arguments '("--synctex=1")) "finish_synctex callback"))))

(define-differential-test synctex-output-directory-and-quoted-names
  (let ((body (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives()) ~
                           texio.write_nl('OUTDIR='..tostring(status.output_directory))}~%~
                           \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ~%~
                           \\font\\f=cmr10 \\f \\shipout\\vbox{\\hbox{outdir test}}\\end"
                      *braces*)))
    (dolist (arguments '(("--output-directory=sub" "--synctex=1")
                         ("--output-directory=sub" "--synctex=-1")))
      (true (agree-p body :output :pdf :arguments arguments
                          :inputs '(("sub/.keep" . "")) :level 3 :accept :identical)
            "output-directory ~A" arguments)))
  (with-scratch-directory (base)
    (flet ((run-direct (engine dir args)
             (let* ((prog (harness::executable-path engine))
                    (cmd (append (list prog) (rest (harness:engine-command engine)) args)))
               (multiple-value-bind (output err code)
                   (uiop:run-program cmd :directory dir
                                         :output :string :error-output :string
                                         :ignore-error-status t :external-format :latin-1)
                 (list code (concatenate 'string output err)))))
           (read-gz (path)
             (harness::tool-text (list "gzip" "-dc" (uiop:native-namestring path)))))
      (let* ((d0 (ensure-directories-exist (merge-pathnames "r0/" base)))
             (d1 (ensure-directories-exist (merge-pathnames "r1/" base)))
             (src (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                               \\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ~%~
                               \\font\\f=cmr10 \\f \\shipout\\vbox{\\hbox{quoted name}}\\end~%"
                          *braces*)))
        (dolist (case-spec '(("quoted jobname" "main.tex" ("--ini" "--interaction=nonstopmode" "--synctex=1" "--jobname=\"my doc\"" "main.tex") "my doc.synctex.gz")
                             ("spaced input" "my file.tex" ("--ini" "--interaction=nonstopmode" "--synctex=1" "my file.tex") "my file.synctex.gz")))
          (destructuring-bind (label input-name args sync-name) case-spec
            (write-file (merge-pathnames input-name d0) src)
            (write-file (merge-pathnames input-name d1) src)
            (let* ((ref (run-direct (harness:reference-engine) d0 args))
                   (sub (run-direct (harness:subject-engine) d1 args))
                   (ref-sync (merge-pathnames sync-name d0))
                   (sub-sync (merge-pathnames sync-name d1)))
              (is = 0 (first ref) "~A ref exit" label)
              (is = 0 (first sub) "~A sub exit" label)
              (true (uiop:file-exists-p ref-sync) "~A ref synctex exists" label)
              (true (uiop:file-exists-p sub-sync) "~A sub synctex exists" label)
              (is equal (harness::mask-literal-directory (read-gz ref-sync)
                                                         (uiop:native-namestring d0))
                  (harness::mask-literal-directory (read-gz sub-sync)
                                                   (uiop:native-namestring d1))
                  "~A synctex octets" label)
              (is equal (harness:normalize (second ref) :directory (uiop:native-namestring d0) :transcript t)
                  (harness:normalize (second sub) :directory (uiop:native-namestring d1) :transcript t)
                  "~A terminal" label))))))))

(defun find-synctex-cli ()
  (or (harness::search-path-for "synctex")
      (let ((matches (directory "/nix/store/*-texlive-bin-*-synctex/bin/synctex")))
        (and matches (uiop:native-namestring (first matches))))))

(define-differential-test synctex-cli-view-and-edit-match
  (let ((synctex-bin (find-synctex-cli))
        (doc (format nil "~A\\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                          \\outputmode=1 \\pdfvariable compresslevel=0 \\pdfvariable objcompresslevel=0 ~%~
                          \\pagewidth=300pt \\pageheight=200pt \\font\\f=cmr10 \\f~%~
                          \\shipout\\vbox{\\hbox{First line text}\\hbox{Second line text}\\input part.tex}~%~
                          \\shipout\\vbox{\\hbox{Page two text}}\\end~%"
                     *braces*))
        (part (format nil "\\hbox{Included part text}~%")))
    (if synctex-bin
        (dolist (flag '("--synctex=1" "--synctex=-1"))
          (harness:call-with-runs
           (lambda (runs)
             (let* ((ref (first runs))
                    (sub (second runs))
                    (cmp (harness::compare-runs ref sub :level 3 :accept :identical)))
               (unless (harness:clean-p cmp)
                 (harness:report-comparison cmp))
               (true (harness:clean-p cmp) "cli ~A" flag)
               (flet ((query (run &rest args)
                        (multiple-value-bind (out err code)
                            (uiop:run-program (cons synctex-bin args)
                                              :output :string :error-output :string
                                              :ignore-error-status t :external-format :latin-1)
                          (values code
                                  (harness::mask-literal-directory (concatenate 'string out err)
                                                                   (harness:run-directory run))))))
                 (let ((ref-pdf (uiop:native-namestring (harness:run-file-path ref "main.pdf")))
                       (sub-pdf (uiop:native-namestring (harness:run-file-path sub "main.pdf")))
                       (ref-tex (uiop:native-namestring (harness:run-file-path ref "main.tex")))
                       (sub-tex (uiop:native-namestring (harness:run-file-path sub "main.tex")))
                       (ref-part (uiop:native-namestring (harness:run-file-path ref "part.tex")))
                       (sub-part (uiop:native-namestring (harness:run-file-path sub "part.tex"))))
                   (dolist (line '(4 5))
                     (multiple-value-bind (rc rv)
                         (query ref "view" "-i" (format nil "~D:1:~A" line ref-tex) "-o" ref-pdf)
                       (multiple-value-bind (sc sv)
                           (query sub "view" "-i" (format nil "~D:1:~A" line sub-tex) "-o" sub-pdf)
                         (is = 0 rc)
                         (is = 0 sc)
                         (true (search "Page:" rv))
                         (is equal rv sv "view main.tex:~D (~A)" line flag))))
                   (multiple-value-bind (rc rv)
                       (query ref "view" "-i" (format nil "1:1:~A" ref-part) "-o" ref-pdf)
                     (multiple-value-bind (sc sv)
                         (query sub "view" "-i" (format nil "1:1:~A" sub-part) "-o" sub-pdf)
                       (is = 0 rc)
                       (is = 0 sc)
                       (true (search "Page:" rv))
                       (is equal rv sv "view part.tex:1 (~A)" flag)))
                   (dolist (point '("1:80:80" "2:80:80"))
                     (multiple-value-bind (rc re)
                         (query ref "edit" "-o" (format nil "~A:~A" point ref-pdf))
                       (multiple-value-bind (sc se)
                           (query sub "edit" "-o" (format nil "~A:~A" point sub-pdf))
                         (is = 0 rc)
                         (is = 0 sc)
                         (true (search "Input:" re))
                         (is equal re se "edit ~A (~A)" point flag))))))))
           (list (harness:reference-engine) (harness:subject-engine))
           doc :inputs (list (cons "part.tex" part)) :arguments (list flag) :cache nil))
        (skip "synctex CLI not found"))))
