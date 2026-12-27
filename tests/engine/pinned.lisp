(in-package :lisptex.engine.tests)

(defparameter *programs-directory*
  (merge-pathnames "programs/" (asdf:system-relative-pathname "lisptex-engine" "tests/engine/")))

(define-test pinned-programs
  (if (engines-available-p)
      (dolist (path (sort (directory (merge-pathnames "*.tex" *programs-directory*))
                          #'string< :key #'namestring))
        (let ((comparison (harness:compare (uiop:read-file-string path :external-format :latin-1)
                                           :level 1 :timeout 30)))
          (unless (harness:clean-p comparison)
            (format t "~&--- ~A~%" (pathname-name path))
            (harness:report-comparison comparison))
          (true (harness:clean-p comparison) (pathname-name path))
          (true (same-opaque-files-p comparison) (pathname-name path))))
      (skip "luatex or build/lisptex is not available")))

(define-test pinned-mktexpk
  (if (engines-available-p)
      (let* ((path (merge-pathnames "pdf-mktexpk.tex" *programs-directory*))
             (comparison (harness:compare (uiop:read-file-string path :external-format :latin-1)
                                          :level 3 :accept :identical :timeout 30
                                          :environment '("MKTEXPK=1"))))
        (unless (harness:clean-p comparison)
          (format t "~&--- pdf-mktexpk (MKTEXPK=1)~%")
          (harness:report-comparison comparison))
        (true (harness:clean-p comparison) "pdf-mktexpk")
        (is = 0 (harness:run-code (harness:comparison-subject comparison))))
      (skip "luatex or build/lisptex is not available")))

(defun run-direct-engine (engine directory arguments &key inputs environment stdin (timeout 30))
  (let* ((program (harness::executable-path engine))
         (command (append (list program) (rest (harness:engine-command engine)) arguments))
         (dir-s (string-right-trim "/" (uiop:native-namestring directory)))
         (out-path (sb-ext:parse-native-namestring (concatenate 'string dir-s ".out")))
         (err-path (sb-ext:parse-native-namestring (concatenate 'string dir-s ".err")))
         (in-path (sb-ext:parse-native-namestring (concatenate 'string dir-s ".in")))
         (input-texts '()))
    (ensure-directories-exist directory)
    (loop for (name . content) in inputs
          do (let ((path (merge-pathnames (sb-ext:parse-native-namestring name) directory)))
               (ensure-directories-exist path)
               (if (pathnamep content)
                   (uiop:copy-file content path)
                   (with-open-file (stream path :direction :output :if-exists :supersede
                                                :external-format :utf-8)
                     (write-string content stream)))
               (push (cons name (harness::read-octets path)) input-texts)))
    (with-open-file (stream in-path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (or stdin "") stream))
    (let ((process
            (sb-ext:run-program
             "sh"
             (list* "-c"
                    (format nil "ulimit -c 0; ulimit -f 65536; exec timeout --kill-after=5 ~D \"$@\""
                            timeout)
                    "sh" command)
             :search t :wait t :directory directory
             :environment (append environment (harness::run-environment environment))
             :input in-path
             :output out-path :if-output-exists :supersede
             :error err-path :if-error-exists :supersede)))
      (values (sb-ext:process-exit-code process)
              (harness::read-output out-path)
              (harness::read-output err-path)
              (harness::collect-files dir-s input-texts)))))

(defun compare-direct (label arguments &key inputs environment stdin (timeout 30)
                                         ref-environment sub-environment
                                         (check-files t))
  (let* ((base (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring
                  (merge-pathnames "lisptex-texcfg-XXXXXX" (uiop:temporary-directory))))))
         (ref-dir (merge-pathnames "run0/" base))
         (sub-dir (merge-pathnames "run1/" base)))
    (unwind-protect
         (multiple-value-bind (ref-code ref-out ref-err ref-files)
             (run-direct-engine (harness:reference-engine) ref-dir arguments
                                :inputs inputs :environment (append ref-environment environment)
                                :stdin stdin :timeout timeout)
           (multiple-value-bind (sub-code sub-out sub-err sub-files)
               (run-direct-engine (harness:subject-engine) sub-dir arguments
                                  :inputs inputs :environment (append sub-environment environment)
                                  :stdin stdin :timeout timeout)
             (let* ((ref-dir-s (string-right-trim "/" (uiop:native-namestring ref-dir)))
                    (sub-dir-s (string-right-trim "/" (uiop:native-namestring sub-dir)))
                    (n-ref-out (harness::normalize ref-out :directory ref-dir-s :transcript t))
                    (n-sub-out (harness::normalize sub-out :directory sub-dir-s :transcript t))
                    (n-ref-err (harness::normalize ref-err :directory ref-dir-s :transcript t))
                    (n-sub-err (harness::normalize sub-err :directory sub-dir-s :transcript t))
                    (ok (and (eql ref-code sub-code)
                             (equal n-ref-out n-sub-out)
                             (equal n-ref-err n-sub-err))))
               (when (and ok check-files)
                 (let ((ref-names (sort (mapcar #'car ref-files) #'string<))
                       (sub-names (sort (mapcar #'car sub-files) #'string<)))
                   (unless (equal ref-names sub-names)
                     (setf ok nil))
                   (when ok
                     (dolist (name ref-names)
                       (unless (or (uiop:string-suffix-p name ".dvi")
                                   (uiop:string-suffix-p name ".pdf")
                                   (uiop:string-suffix-p name ".fmt"))
                         (let ((a (harness::normalize (cdr (assoc name ref-files :test #'string=))
                                                      :directory ref-dir-s
                                                      :transcript (uiop:string-suffix-p name ".log")))
                               (b (harness::normalize (cdr (assoc name sub-files :test #'string=))
                                                      :directory sub-dir-s
                                                      :transcript (uiop:string-suffix-p name ".log"))))
                           (unless (equal a b)
                             (setf ok nil)
                             (format t "~&--- ~A file ~A diverged~%REF: ~S~%SUB: ~S~%"
                                     label name a b))))))))
               (unless ok
                 (format t "~&--- ~A diverged (ref=~A sub=~A)~%REF OUT: ~S~%SUB OUT: ~S~%REF ERR: ~S~%SUB ERR: ~S~%"
                         label ref-code sub-code n-ref-out n-sub-out n-ref-err n-sub-err))
               ok)))
      (uiop:delete-directory-tree base :validate t))))

(defun compare-pinned (label source &rest options)
  (let ((comparison (apply #'harness:compare source :timeout 30 options)))
    (unless (and (harness:clean-p comparison) (same-opaque-files-p comparison))
      (format t "~&--- ~A~%" label)
      (harness:report-comparison comparison))
    (and (harness:clean-p comparison) (same-opaque-files-p comparison))))

(define-test pinned-texconfig-ini
  (if (engines-available-p)
      (let ((braces "\\catcode123=1 \\catcode125=2 \\catcode35=6 "))
        (let ((date-doc (format nil "~A\\immediate\\write16{\\number\\year/\\number\\month/\\number\\day/\\number\\time ~
                                     \\directlua{tex.print(pdf.getcreationdate())}}\\shipout\\hbox{}\\end" braces)))
          (true (compare-pinned "texconfig start_time overrides env"
                                date-doc :level 3 :accept :identical :output :dvi
                                :arguments '("--lua=init.lua")
                                :environment '("TZ=ABC-5:30" "SOURCE_DATE_EPOCH=1000000000")
                                :inputs '(("init.lua" . "texconfig.start_time = 1700000000"))))
          (true (compare-pinned "texconfig SOURCE_DATE_EPOCH fallback when start_time < 0"
                                date-doc :level 3 :accept :identical :output :dvi
                                :arguments '("--lua=init.lua")
                                :environment '("TZ=ABC-5:30" "SOURCE_DATE_EPOCH=1000000000")
                                :inputs '(("init.lua" . "texconfig.start_time = -1 texconfig.SOURCE_DATE_EPOCH = 1600000000"))))
          (true (compare-pinned "texconfig start_time = 0 does not fall back"
                                date-doc :level 3 :accept :identical :output :dvi
                                :arguments '("--lua=init.lua")
                                :environment '("TZ=UTC" "SOURCE_DATE_EPOCH=1000000000")
                                :inputs '(("init.lua" . "texconfig.start_time = 0 texconfig.SOURCE_DATE_EPOCH = 1600000000"))))
          (true (compare-pinned "texconfig use_utc_time=false overrides --utc"
                                date-doc :level 3 :accept :identical :output :dvi
                                :arguments '("--utc" "--lua=init.lua")
                                :environment '("TZ=ABC-5:30" "SOURCE_DATE_EPOCH=1000000000")
                                :inputs '(("init.lua" . "texconfig.use_utc_time = false"))))
          (true (compare-pinned "texconfig use_utc_time=true overrides local TZ"
                                date-doc :level 3 :accept :identical :output :dvi
                                :arguments '("--lua=init.lua")
                                :environment '("TZ=ABC-5:30" "SOURCE_DATE_EPOCH=1000000000")
                                :inputs '(("init.lua" . "texconfig.use_utc_time = true")))))

        (let ((base (uiop:ensure-directory-pathname
                     (sb-posix:mkdtemp
                      (uiop:native-namestring
                       (merge-pathnames "lisptex-kpse-time-XXXXXX" (uiop:temporary-directory)))))))
          (unwind-protect
               (let ((init "texconfig.kpse_init = false
callback.register('find_write_file', function(n, name) return name end)
callback.register('find_read_file', function(n, name) return name end)
callback.register('open_read_file', function(name)
  local sent = false
  return { reader = function() if sent then return nil end sent = true return '\\\\catcode123=1 \\\\catcode125=2 \\\\directlua{texio.write_nl(\"YEAR=\"..tex.year)}\\\\end' end }
end)"))
                 (multiple-value-bind (rc rout)
                     (run-direct-engine (harness:reference-engine) (merge-pathnames "r/" base)
                                        '("--ini" "--interaction=nonstopmode" "--lua=init.lua" "main.tex")
                                        :inputs `(("init.lua" . ,init))
                                        :environment '("TZ=UTC" "SOURCE_DATE_EPOCH=1000000000"))
                   (multiple-value-bind (sc sout)
                       (run-direct-engine (harness:subject-engine) (merge-pathnames "s/" base)
                                          '("--ini" "--interaction=nonstopmode" "--lua=init.lua" "main.tex")
                                          :inputs `(("init.lua" . ,init))
                                          :environment '("TZ=UTC" "SOURCE_DATE_EPOCH=1000000000"))
                     (is = 0 rc)
                     (is = 0 sc)
                     (true (search "YEAR=" rout))
                     (true (search "YEAR=" sout))
                     (false (search "YEAR=2001" rout))
                     (false (search "YEAR=2001" sout)))))
            (uiop:delete-directory-tree base :validate t)))

        (let ((err-doc (format nil "~A\\immediate\\write16{INT=\\the\\interactionmode}\\undefinedcs\\immediate\\write16{AFTER}\\end" braces)))
          (dolist (spec '(("interaction=0 overrides nonstop" ("--interaction=nonstopmode" "--lua=init.lua")
                           "texconfig.interaction = 0" nil)
                          ("interaction=2 overrides batch" ("--interaction=batchmode" "--lua=init.lua")
                           "texconfig.interaction = 2" nil)
                          ("interaction=3 overrides nonstop" ("--interaction=nonstopmode" "--lua=init.lua")
                           "texconfig.interaction = 3" "x~%")
                          ("interaction=4 becomes errorstop in ini" ("--interaction=nonstopmode" "--lua=init.lua")
                           "texconfig.interaction = 4" "x~%")
                          ("interaction out-of-range becomes 4" ("--interaction=batchmode" "--lua=init.lua")
                           "texconfig.interaction = 99" "x~%")
                          ("halt_on_error=false overrides CLI" ("--halt-on-error" "--lua=init.lua")
                           "texconfig.halt_on_error = false" nil)
                          ("halt_on_error=true without CLI" ("--lua=init.lua")
                           "texconfig.halt_on_error = true" nil)
                          ("file_line_error=false overrides CLI" ("--file-line-error" "--lua=init.lua")
                           "texconfig.file_line_error = false" nil)
                          ("file_line_error=true without CLI" ("--lua=init.lua")
                           "texconfig.file_line_error = true" nil)))
            (destructuring-bind (label args init stdin-fmt) spec
              (true (compare-pinned label err-doc :arguments args
                                                  :inputs `(("init.lua" . ,init))
                                                  :stdin (and stdin-fmt (format nil stdin-fmt)))
                    label))))

        (let ((shell-doc
                (format nil "~A\\directlua{
local p1, m1 = kpse.check_permission('echo hi')
local p2, m2 = kpse.check_permission('kpsewhich plain.tex')
texio.write_nl('SHELL='..status.shell_escape..' DEBUG='..status.luadebug_option..' KPSE='..status.kpse_used
  ..' DINFO='..type(debug and debug.getinfo)..' FFI='..type(ffi)
  ..' P1='..tostring(p1)..':'..tostring(m1)..' P2='..tostring(p2)..':'..tostring(m2))
}\\end" braces)))
          (dolist (spec '(("shell_escape=p downgrades --shell-escape"
                           ("--shell-escape" "--lua=init.lua")
                           "texconfig.shell_escape = 'p' texconfig.shell_escape_commands = 'echo'")
                          ("shell_escape=t upgrades --no-shell-escape"
                           ("--no-shell-escape" "--lua=init.lua")
                           "texconfig.shell_escape = 't'")
                          ("shell_escape=t keeps restricted when cnf set p"
                           ("--lua=init.lua")
                           "texconfig.shell_escape = 't' texconfig.shell_escape_commands = 'echo,true'")
                          ("shell_escape_commands empty denies all"
                           ("--lua=init.lua")
                           "texconfig.shell_escape_commands = ''")
                          ("no-shell-escape with kpse_init=false leaves -1 status"
                           ("--no-shell-escape" "--lua=init.lua")
                           "texconfig.kpse_init = false
texconfig.start_time = 1000000000
callback.register('find_write_file', function(n, name) return name end)
callback.register('find_read_file', function(n, name) return name end)
callback.register('open_read_file', function(name)
  local f = io.open(name, 'rb')
  if not f then return nil end
  return { reader = function() return f:read('*l') end, close = function() f:close() end }
end)")))
            (destructuring-bind (label args init) spec
              (true (compare-pinned label shell-doc :arguments args :inputs `(("init.lua" . ,init)))
                    label))))

        (true (compare-direct "kpse_init=false missing find_read_file"
                              '("--ini" "--interaction=nonstopmode" "--lua=init.lua" "main.tex")
                              :inputs '(("init.lua" . "texconfig.kpse_init = false")
                                        ("main.tex" . "\\end"))))
        (true (compare-direct "kpse_init=false missing find_font_file"
                              '("--ini" "--interaction=nonstopmode" "--lua=init.lua" "main.tex")
                              :inputs '(("init.lua" . "texconfig.kpse_init = false
texconfig.start_time = 1000000000
callback.register('find_write_file', function(n, name) return name end)
callback.register('find_read_file', function(n, name) return name end)
callback.register('open_read_file', function(name)
  local sent = false
  return { reader = function() if sent then return nil end sent = true return '\\\\font\\\\f=cmr10\\\\end' end }
end)"))))
        (let ((tfm-path (let ((k (lisptex.kpse:make-kpse "luatex" "luatex")))
                          (lisptex.kpse:kpse-find-file k "cmr10" :tfm t)))
              (virt-init "texconfig.kpse_init = false
texconfig.start_time = 1600000000
texconfig.use_utc_time = true
texconfig.trace_file_names = false
texconfig.trace_extra_newline = true
texconfig.max_print_line = 68
texconfig.stack_size = 444
texconfig.hash_extra = 1234
texconfig.nest_size = 77
texconfig.param_size = 88
texconfig.save_size = 900
texconfig.buf_size = 1234
texconfig.max_strings = 150000
texconfig.shell_escape = 'p'
texconfig.shell_escape_commands = 'echo'
local tfm = assert(io.open('cmr10.tfm', 'rb')):read('*a')
local files = {
  ['main.tex'] = {
    '\\\\catcode123=1 \\\\catcode125=2 \\\\catcode35=6',
    '\\\\tracingstats=1 \\\\input sub.tex',
    '\\\\font\\\\f=cmr10 \\\\f Hello',
    '\\\\openin0=data.txt \\\\read0 to \\\\line \\\\closein0',
    '\\\\directlua{local ok, err = pcall(kpse.find_file, \"plain.tex\") texio.write_nl(\"KPSE=\"..status.kpse_used..\" ERR=\"..tostring(ok)..\" SE=\"..status.shell_escape..\" ST=\"..status.stack_size..\" HE=\"..status.hash_extra..\" Y=\"..tex.year)}',
    '\\\\shipout\\\\hbox{\\\\f \\\\line}\\\\end'
  },
  ['sub.tex'] = { '\\\\message{from-sub}' },
  ['data.txt'] = { 'VirtualText' }
}
callback.register('find_read_file', function(n, name) return files[name] and name or nil end)
callback.register('open_read_file', function(name)
  local lines, i = files[name], 0
  if not lines then return nil end
  return { reader = function() i = i + 1 return lines[i] end }
end)
callback.register('find_font_file', function(name) return name == 'cmr10' and 'cmr10.tfm' or nil end)
callback.register('read_font_file', function(name) return true, tfm, #tfm end)
callback.register('find_vf_file', function(name) return nil end)
callback.register('find_write_file', function(n, name) return name end)
callback.register('find_output_file', function(name) return name end)
texconfig.init = function() texio.write_nl('INIT_RAN:'..tex.outputmode) end"))
          (true tfm-path "cmr10.tfm found in TeX Live")
          (when tfm-path
            (true (compare-pinned "kpse_init=false full callbacks and sizes"
                                  "unused" :level 3 :accept :identical :output :dvi
                                  :arguments '("--lua=init.lua")
                                  :environment '("max_print_line=120" "stack_size=999")
                                  :inputs `(("init.lua" . ,virt-init)
                                            ("cmr10.tfm" . ,(sb-ext:parse-native-namestring tfm-path)))))))

        (true (compare-pinned "kpse_init=true forces trace_file_names=true"
                              (format nil "~A\\input sub.tex\\end" braces)
                              :arguments '("--lua=init.lua")
                              :inputs '(("init.lua" . "texconfig.trace_file_names = false")
                                        ("sub.tex" . "\\message{sub}"))))

        (let ((cnf (format nil "myvar = default~%myvar.cfgjob = from_jobname~%myvar.cfgfmt = from_formatname~%myvar.cliprog = from_cli~%"))
              (probe "\\catcode123=1\\catcode125=2\\directlua{texio.write_nl('P='..tostring(kpse.var_value('progname'))..' V='..tostring(kpse.var_value('myvar')))}\\end"))
          (let ((cnf-env (list (format nil "TEXMFCNF=.:~A" (or (uiop:getenvp "TEXMFCNF") "")))))
            (true (compare-direct "texconfig.jobname sets progname when no CLI input file"
                                  (list "--ini" "--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" probe)
                                  :inputs `(("texmf.cnf" . ,cnf)
                                            ("init.lua" . "texconfig.jobname = 'dir/cfgjob.tex'"))
                                  :environment cnf-env))
            (true (compare-direct "texconfig.formatname wins over jobname for progname"
                                  (list "--ini" "--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" probe)
                                  :inputs `(("texmf.cnf" . ,cnf)
                                            ("init.lua" . "texconfig.jobname = 'cfgjob.tex' texconfig.formatname = 'cfgfmt'"))
                                  :environment cnf-env))
            (true (compare-direct "--progname wins over texconfig.formatname and jobname"
                                  (list "--ini" "--interaction=nonstopmode" "--jobname=main" "--progname=cliprog" "--lua=init.lua" probe)
                                  :inputs `(("texmf.cnf" . ,cnf)
                                            ("init.lua" . "texconfig.jobname = 'cfgjob.tex' texconfig.formatname = 'cfgfmt'"))
                                  :environment cnf-env))
            (true (compare-direct "CLI input file wins over texconfig.jobname"
                                  '("--ini" "--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" "main.tex")
                                  :inputs `(("texmf.cnf" . ,cnf)
                                            ("init.lua" . "texconfig.jobname = 'cfgjob.tex'")
                                            ("main.tex" . ,probe))
                                  :environment cnf-env))))

        (true (compare-direct "missing --lua script"
                              '("--ini" "--lua=no_such_init.lua" "\\end")))
        (true (compare-direct "empty --lua script"
                              '("--ini" "--lua=" "\\end")))
        (true (compare-direct "missing --luaonly script"
                              '("--luaonly" "no_such_script.lua")))
        (true (compare-direct "no --luaonly script"
                              '("--luaonly")))
        (true (compare-direct "--lua found via LUATEXDIR"
                              '("--ini" "--interaction=nonstopmode" "--jobname=main" "--lua=in_dir.lua" "\\end")
                              :inputs '(("sub/in_dir.lua" . "texconfig.init = function() texio.write_nl('STARTUP='..tostring(lua.startupfile)) end"))
                              :environment '("LUATEXDIR=sub")))
        (let ((arg-init "local keys = {}
for k in pairs(arg) do keys[#keys+1] = k end
table.sort(keys)
local out = {}
for i, k in ipairs(keys) do
  local v = (i == 1) and '<PROG>' or arg[k]
  out[#out+1] = k .. '=' .. v
end
texconfig.init = function() texio.write_nl('ARG:' .. table.concat(out, '|')) end"))
          (true (compare-direct "arg table with --lua=init.lua and spaces"
                                '("--ini" "--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" "a b.tex" "\\end")
                                :inputs `(("init.lua" . ,arg-init) ("a b.tex" . "\\relax"))))
          (true (compare-direct "arg table with --lua init.lua and *file"
                                '("--ini" "--interaction=nonstopmode" "--jobname=main" "--lua" "init.lua" "*main.tex")
                                :inputs `(("init.lua" . ,arg-init) ("main.tex" . "\\end")))))

        (true (compare-pinned "texconfig.init error halts when halt_on_error=true"
                              "\\end"
                              :arguments '("--lua=init.lua")
                              :inputs '(("init.lua" . "texconfig.halt_on_error = true texconfig.init = function() error('boom-init') end"))))

        (let ((pages-doc (format nil "~A\\setbox0=\\hbox{}\\directlua{
callback.register('start_page_number', function() end)
callback.register('stop_page_number', function() end)
local tpl = node.copy(tex.box[0])
for i = 1, 65536 do
  tex.box[0] = node.copy(tpl)
  tex.shipout(0)
end
node.free(tpl)
}\\end" braces)))
          (true (compare-pinned "check_dvi_total_pages=false allows 65536 DVI pages"
                                pages-doc :level 1 :output :dvi
                                :arguments '("--lua=init.lua")
                                :inputs '(("init.lua" . "texconfig.check_dvi_total_pages = false"))))
          (let ((comparison
                  (harness:compare pages-doc :level 1 :output :dvi :timeout 30
                                             :arguments '("--no-check-dvi-total-pages" "--lua=init.lua")
                                             :inputs '(("init.lua" . "texconfig.check_dvi_total_pages = true")))))
            (unless (harness:clean-p comparison)
              (format t "~&--- check_dvi_total_pages=true overrides --no-check-dvi-total-pages~%")
              (harness:report-comparison comparison))
            (true (harness:clean-p comparison)
                  "check_dvi_total_pages=true overrides --no-check-dvi-total-pages")
            (true (search "total_pages>=65536"
                          (harness:run-terminal (harness:comparison-reference comparison))))
            (true (search "total_pages>=65536"
                          (harness:run-terminal (harness:comparison-subject comparison)))))))
      (skip "luatex or build/lisptex is not available")))

(define-test pinned-texconfig-formats
  (if (engines-available-p)
      (let* ((base (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp
                     (uiop:native-namestring
                      (merge-pathnames "lisptex-texcfg-fmt-XXXXXX" (uiop:temporary-directory))))))
             (ref-dir (merge-pathnames "ref/" base))
             (sub-dir (merge-pathnames "sub/" base))
             (dump-source
               (format nil "\\catcode123=1 \\catcode125=2 \\catcode35=6~%~
                            \\directlua{tex.enableprimitives('',tex.extraprimitives())}~%~
                            \\def\\fmtmark{FROMFMT}\\scrollmode\\dump~%")))
        (unwind-protect
             (progn
               (ensure-directories-exist ref-dir)
               (ensure-directories-exist sub-dir)
               (let ((ref-dump (harness:run-engine (harness:reference-engine) dump-source
                                                   :format :ini :arguments '("--jobname=myfmt")))
                     (sub-dump (harness:run-engine (harness:subject-engine) dump-source
                                                   :format :ini :arguments '("--jobname=myfmt"))))
                 (is = 0 (harness:run-code ref-dump))
                 (is = 0 (harness:run-code sub-dump))
                 (flet ((save-fmt (run dir)
                          (let ((data (cdr (assoc "myfmt.fmt" (harness:run-files run) :test #'string=))))
                            (true data)
                            (with-open-file (stream (merge-pathnames "myfmt.fmt" dir)
                                                    :direction :output :if-exists :supersede
                                                    :element-type '(unsigned-byte 8))
                              (write-sequence (sb-ext:string-to-octets data :external-format :latin-1) stream)))))
                   (save-fmt ref-dump ref-dir)
                   (save-fmt sub-dump sub-dir))
                 (let ((ref-env (list (format nil "TEXFORMATS=~A:" (uiop:native-namestring ref-dir))))
                       (sub-env (list (format nil "LISPTEX_FORMATS=~A" (uiop:native-namestring sub-dir))))
                       (both-env (list (format nil "TEXFORMATS=~A:" (uiop:native-namestring ref-dir))
                                       (format nil "LISPTEX_FORMATS=~A" (uiop:native-namestring sub-dir))))
                       (doc "\\immediate\\write16{M=\\fmtmark INT=\\the\\interactionmode D=\\number\\year/\\number\\month/\\number\\day/\\number\\time}\\end"))
                   (true (compare-direct "format loaded via texconfig.formatname"
                                         '("--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" "main.tex")
                                         :inputs `(("init.lua" . "texconfig.formatname = 'myfmt'")
                                                   ("main.tex" . ,doc))
                                         :ref-environment ref-env :sub-environment sub-env))
                   (true (compare-pinned "CLI --fmt overrides texconfig.formatname"
                                         doc :format "myfmt"
                                         :arguments '("--lua=init.lua")
                                         :inputs '(("init.lua" . "texconfig.formatname = 'no_such_fmt'"))
                                         :environment both-env))
                   (true (compare-direct "CLI &fmt overrides texconfig.formatname"
                                         '("--interaction=nonstopmode" "--jobname=main" "--lua=init.lua" "&myfmt" "main.tex")
                                         :inputs `(("init.lua" . "texconfig.formatname = 'no_such_fmt'")
                                                   ("main.tex" . ,doc))
                                         :ref-environment ref-env :sub-environment sub-env))
                   (true (compare-direct "kpse_init=false without formatname quits"
                                         '("--interaction=nonstopmode" "--progname=myfmt" "--lua=init.lua" "main.tex")
                                         :inputs `(("init.lua" . "texconfig.kpse_init = false")
                                                   ("main.tex" . ,doc))))
                   (let ((ref-fmt-path (uiop:native-namestring (merge-pathnames "myfmt.fmt" ref-dir)))
                         (sub-fmt-path (uiop:native-namestring (merge-pathnames "myfmt.fmt" sub-dir)))
                         (cb-init "texconfig.kpse_init = false
texconfig.formatname = 'myfmt'
texconfig.start_time = 1700000000
texconfig.use_utc_time = true
texconfig.stack_size = 555
texconfig.init = function() texio.write_nl('FMT_INIT:'..tex.outputmode..':'..tex.draftmode) end
local fmtpath = assert(os.getenv('TEST_FMT_PATH'))
callback.register('find_format_file', function(name) return name == 'myfmt.fmt' and fmtpath or nil end)
callback.register('find_write_file', function(n, name) return name end)
callback.register('find_read_file', function(n, name) return name end)
callback.register('open_read_file', function(name)
  local sent = false
  return { reader = function() if sent then return nil end sent = true return '\\\\immediate\\\\write16{M=\\\\fmtmark INT=\\\\the\\\\interactionmode ST=\\\\directlua{tex.print(status.stack_size)} D=\\\\number\\\\year/\\\\number\\\\month/\\\\number\\\\day/\\\\number\\\\time}\\\\end' end }
end)"))
                     (true (compare-direct "kpse_init=false loads format via find_format_file"
                                           '("--interaction=nonstopmode" "--jobname=main" "--draftmode" "--lua=init.lua" "main.tex")
                                           :inputs `(("init.lua" . ,cb-init))
                                           :ref-environment (list (format nil "TEST_FMT_PATH=~A" ref-fmt-path))
                                           :sub-environment (list (format nil "TEST_FMT_PATH=~A" sub-fmt-path)))))
                   (true (compare-pinned "format interaction=4 restores dumped scrollmode"
                                         doc :format "myfmt"
                                         :arguments '("--interaction=nonstopmode" "--lua=init.lua")
                                         :inputs '(("init.lua" . "texconfig.interaction = 4"))
                                         :environment both-env))
                   (true (compare-pinned "format interaction=0 overrides dumped scrollmode"
                                         doc :format "myfmt"
                                         :arguments '("--interaction=nonstopmode" "--lua=init.lua")
                                         :inputs '(("init.lua" . "texconfig.interaction = 0"))
                                         :environment both-env)))))
          (uiop:delete-directory-tree base :validate t)))
      (skip "luatex or build/lisptex is not available")))

(define-test pinned-output-directory-kpse
  (if (engines-available-p)
      (let ((doc (format nil "\\catcode123=1 \\catcode125=2~%~
                              \\immediate\\openout1=side.aux~%~
                              \\immediate\\write1{hello-from-outdir}~%~
                              \\immediate\\closeout1~%~
                              \\immediate\\write16{KPSE=\\directlua{tex.print(tostring(kpse.find_file('side.aux','tex',true)))}}~%~
                              \\immediate\\write16{DIR=\\directlua{tex.print(tostring(status.output_directory))}}~%~
                              \\input side.aux~%~
                              \\end~%")))
        (let ((cmp (harness:compare doc :level 1 :output-directory "out" :timeout 30)))
          (unless (harness:clean-p cmp)
            (format t "~&--- pinned-output-directory-kpse~%")
            (harness:report-comparison cmp))
          (true (harness:clean-p cmp) "output-directory kpse.find_file"))
        (let ((cmp (harness:compare doc :level 1 :output-directory "out" :jobname "my paper" :timeout 30)))
          (unless (harness:clean-p cmp)
            (format t "~&--- pinned-output-directory-jobname-spaces~%")
            (harness:report-comparison cmp))
          (true (harness:clean-p cmp) "output-directory with spaces in jobname"))
        (let ((cmp (harness:compare doc :level 1 :environment '("TEXMF_OUTPUT_DIRECTORY=out")
                                        :inputs '(("out/.keep" . "")) :timeout 30)))
          (unless (harness:clean-p cmp)
            (format t "~&--- pinned-texmf-output-directory-env~%")
            (harness:report-comparison cmp))
          (true (harness:clean-p cmp) "TEXMF_OUTPUT_DIRECTORY env var")))
      (skip "luatex or build/lisptex is not available")))

(define-test pinned-jobname-with-spaces
  (if (engines-available-p)
      (let ((raw-doc (format nil "\\catcode123=1 \\catcode125=2~%~
                                  \\immediate\\write16{JOB=[\\jobname]}~%~
                                  \\immediate\\openout1=\\jobname.aux~%~
                                  \\immediate\\write1{ok}~%~
                                  \\immediate\\closeout1~%~
                                  \\end~%"))
            (cb-doc (format nil "\\catcode123=1 \\catcode125=2~%~
                                 \\directlua{callback.register('process_jobname', function(s) return s:find(' ') and ('\"' .. s .. '\"') or s end)}~%~
                                 \\immediate\\write16{JOB=[\\jobname]}~%~
                                 \\immediate\\openout1=\\jobname.aux~%~
                                 \\immediate\\write1{ok}~%~
                                 \\immediate\\closeout1~%~
                                 \\end~%")))
        (true (compare-direct "input file with spaces without process_jobname"
                              '("--ini" "--interaction=nonstopmode" "my paper.tex")
                              :inputs `(("my paper.tex" . ,raw-doc))))
        (let ((cmp (harness:compare raw-doc :level 1 :jobname "my paper" :timeout 30)))
          (unless (harness:clean-p cmp)
            (format t "~&--- pinned-jobname-spaces-raw~%")
            (harness:report-comparison cmp))
          (true (harness:clean-p cmp) "jobname with spaces without callback"))
        (let ((cmp (harness:compare cb-doc :level 1 :jobname "my paper" :timeout 30)))
          (unless (harness:clean-p cmp)
            (format t "~&--- pinned-jobname-spaces-callback~%")
            (harness:report-comparison cmp))
          (true (harness:clean-p cmp) "jobname with spaces with process_jobname callback")))
      (skip "luatex or build/lisptex is not available")))
