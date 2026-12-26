(in-package :lisptex.main.tests)

(define-test command-line)

(defun run-captured (&rest arguments)
  (let* ((code nil)
         (output (with-output-to-string (output)
                   (setf code (run-command-line arguments :output output
                                                          :errors (make-broadcast-stream))))))
    (values code output)))

(define-test informational-actions
  :parent command-line
  (multiple-value-bind (code output) (run-captured "--version")
    (is = 0 code)
    (true (search "This is lisptex, Version" output)))
  (multiple-value-bind (code output) (run-captured "--help")
    (is = 0 code)
    (true (search "Usage: lisptex" output))))

(define-test first-line-commands-run-and-write-a-log
  :parent command-line
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp (uiop:native-namestring
                                       (merge-pathnames "lisptex-main-XXXXXX"
                                                        (uiop:temporary-directory)))))))
    (unwind-protect
         (multiple-value-bind (code output)
             (run-captured "--ini" "--interaction=nonstopmode" "--jobname=job"
                           (format nil "--output-directory=~A" (uiop:native-namestring directory))
                           "\\message{hello}\\undefined\\end")
           (is = 1 code)
           (true (search "(INITEX)" output))
           (true (search "hello" output))
           (true (search "! Undefined control sequence." output))
           (true (search "**\\message{hello}"
                         (uiop:read-file-string (merge-pathnames "job.log" directory)))))
      (uiop:delete-directory-tree directory :validate t))))

(defmacro with-scratch-directory ((directory) &body body)
  `(let ((,directory (uiop:ensure-directory-pathname
                      (sb-posix:mkdtemp (uiop:native-namestring
                                         (merge-pathnames "lisptex-main-XXXXXX"
                                                          (uiop:temporary-directory)))))))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,directory :validate t))))

(defun write-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-string text out)))

(define-test a-lua-script-runs-without-tex
  :parent command-line
  (with-scratch-directory (directory)
    (let ((script (uiop:native-namestring (merge-pathnames "script.lua" directory)))
          (result (merge-pathnames "result.txt" directory)))
      (write-file script
                  "local out = io.open(arg[1], 'w')
out:write(arg[0], '|', arg[2], '|', tostring(arg[3]), '|', type(tex), '|', tostring(token), '|',
          type(texio), '|', type(kpse), '|', type(callback), '|', tostring(arg[-1]))
out:close()
")
      (dolist (leading '(("--luaonly") ()))
        (multiple-value-bind (code output)
            (apply #'run-captured
                   (append leading
                           (list script (uiop:native-namestring result) "--ini" "last")))
          (declare (ignore output))
          (is = 0 code)
          (is equal (format nil "~A|--ini|last|table|nil|table|table|table|~A" script
                            (if leading "--luaonly" "lisptex"))
              (uiop:read-file-string result))))
      (write-file script "error('script failed')")
      (is = 1 (run-captured "--luaonly" script))
      (write-file script "this is not lua")
      (is = 1 (run-captured "--luaonly" script))
      (is = 1 (run-captured "--luaonly" (uiop:native-namestring
                                         (merge-pathnames "missing.lua" directory))))
      (is = 1 (run-captured "--luaonly")))))

(define-test an-initialization-script-runs-before-the-job
  :parent command-line
  (with-scratch-directory (directory)
    (let ((script (uiop:native-namestring (merge-pathnames "init.lua" directory))))
      (write-file script
                  "texconfig.halt_on_error = true
callback.register('start_run', function() texio.write_nl('custom start ' .. type(tex.print)) end)
callback.register('stop_run', function() texio.write_nl('custom stop') end)
")
      (multiple-value-bind (code output)
          (run-captured "--ini" "--interaction=nonstopmode" "--jobname=job"
                        (format nil "--lua=~A" script)
                        (format nil "--output-directory=~A" (uiop:native-namestring directory))
                        "\\catcode`\\{=1 \\catcode`\\}=2 \\message{one}\\undefined\\message{\\number\\numexpr 2222*2\\relax}\\end")
        (is = 1 code)
        (true (search "custom start function" output))
        (false (search "This is lisptex" output))
        (true (search "one" output))
        (false (search "4444" output))
        (true (search "custom stop" output)))
      (multiple-value-bind (code output)
          (run-captured "--ini" "--lua=/nonexistent/init.lua" "\\end")
        (is = 1 code)
        (is equal (format nil "Configuration file /nonexistent/init.lua not found~%") output))
      (multiple-value-bind (code output)
          (run-captured "--ini" "--lua=" "\\end")
        (is = 1 code)
        (is equal (format nil "Configuration file  not found~%") output))
      (multiple-value-bind (code output)
          (run-captured "--luaonly")
        (is = 1 code)
        (is equal (format nil "No script file given~%") output))
      (multiple-value-bind (code output)
          (run-captured "--luaonly" "/nonexistent/script.lua")
        (is = 1 code)
        (is equal (format nil "Script file /nonexistent/script.lua not found~%") output))
      (let ((subdir (merge-pathnames "luatexdir/" directory)))
        (ensure-directories-exist subdir)
        (write-file (merge-pathnames "fromdir.lua" subdir)
                    "texconfig.init = function() texio.write_nl('FROMDIR:' .. tostring(lua.startupfile)) end")
        (let ((saved (sb-ext:posix-getenv "LUATEXDIR")))
          (sb-posix:setenv "LUATEXDIR" (uiop:native-namestring subdir) 1)
          (unwind-protect
               (multiple-value-bind (code output)
                   (run-captured "--ini" "--interaction=nonstopmode" "--jobname=job"
                                 "--lua=fromdir.lua"
                                 (format nil "--output-directory=~A" (uiop:native-namestring directory))
                                 "\\end")
                 (is = 0 code)
                 (true (search "FROMDIR:fromdir.lua" output)))
            (if saved
                (sb-posix:setenv "LUATEXDIR" saved 1)
                (sb-posix:unsetenv "LUATEXDIR")))))
      (write-file script "texconfig.kpse_init = false")
      (multiple-value-bind (code output)
          (run-captured "--interaction=nonstopmode"
                        (format nil "--lua=~A" script)
                        "\\end")
        (is = 1 code)
        (is equal (format nil "no format given, quitting~%") output))
      (multiple-value-bind (code output)
          (run-captured "--ini" "--interaction=nonstopmode" "--jobname=job"
                        (format nil "--lua=~A" script)
                        (format nil "--output-directory=~A" (uiop:native-namestring directory))
                        "main.tex")
        (is = 1 code)
        (true (search "missing kpse replacement callback 'find_read_file', quitting" output))))))

(defparameter *known-differences*
  ;; pdf, img, vf and most of font are the engine's. The registry
  ;; holds metatables of theirs, and our handles need __gc where LuaTeX has none.
  '("_G.font" "_G.img" "_G.vf"
    "package.loaded.img" "package.loaded.node" "package.loaded.pdf"
    "package.loaded.vf" "registry[lua.functions]"
    "registry[lua.bytecodes.indirect]" "registry[pdfscanner]" "registry[image.meta]"
    "registry[image.dict]" "registry[tex." "registry[pdf."
    "registry[luatex."))

(defun census (path)
  (remove-if (lambda (line)
               (some (lambda (prefix)
                       (and (eql 0 (search prefix line))
                            (or (uiop:string-suffix-p prefix ".")
                                (find (char line (length prefix)) ". "))))
                     *known-differences*))
             (uiop:read-file-lines path :external-format :latin-1)))

(defun check-census (reference &rest options)
  (with-scratch-directory (directory)
    (let ((script (uiop:native-namestring
                   (asdf:system-relative-pathname "lisptex" "tests/lualibs/census.lua")))
          (ours (merge-pathnames "ours" directory))
          (theirs (merge-pathnames "theirs" directory)))
      (is = 0 (apply #'run-captured
                     (append options
                             (list "--luaonly" script (uiop:native-namestring ours)))))
      (uiop:run-program (append reference (list script (uiop:native-namestring theirs))))
      (let ((ours (census ours)) (theirs (census theirs)))
        (true (> (length theirs) 700))
        (is equal '() (set-difference theirs ours :test #'string=))
        (is equal '() (set-difference ours theirs :test #'string=))
        (true (find "mplib" theirs :test #'search))))))

(define-test the-names-a-lua-script-sees-are-texlua-s
  :parent command-line
  (check-census '("texlua"))
  (check-census '("luahbtex" "--luaonly") "--engine=luahbtex"))
