(in-package #:lisptex.lualibs.tests)

(defun text-eval (state code &rest arguments)
  (lua-eval state code :args arguments :strings :utf-8))

(define-test arguments-and-startup-file
  :parent lisptex-lualibs-suite
  (with-luatex-state (state libraries :startup-file "x.lua" :self-directory "/opt/bin"
                                      :arguments '("texlua" "x.lua" "a") :script-index 1)
    (is string= "texlua x.lua a x.lua /opt/bin"
        (text-eval state "return table.concat({arg[-1], arg[0], arg[1], lua.startupfile, os.selfdir}, ' ')"))))

(define-test registers-are-visible-from-lisp
  :parent lisptex-lualibs-suite
  (with-luatex-state (state libraries)
    (lua-eval state "lua.setluaname(7, 'chunk') lua.bytecode[3] = function() return 42 end")
    (is equalp (lua-octets "chunk") (gethash 7 (libraries-names libraries)))
    (let ((code (gethash 3 (libraries-bytecodes libraries))))
      (with-luatex-state (other others)
        (setf (gethash 3 (libraries-bytecodes others)) code)
        (is = 42 (lua-eval other "return lua.bytecode[3]()"))))
    (lua-push-lisp state (libraries-functions libraries))
    (lua-push-integer state 9)
    (lua-set-field state -2 "x")
    (lua-pop state 1)
    (is = 9 (lua-eval state "return lua.get_functions_table().x"))
    (setf (libraries-call-level libraries) 2)
    (is = 2 (lua-eval state "return lua.getcalllevel()"))))

(define-test module-finder
  :parent lisptex-lualibs-suite
  (call-with-scratch
   (lambda (directory)
     (let ((file (format nil "~A/a.lua" directory))
           (broken (format nil "~A/broken.lua" directory))
           (asked '()))
       (with-open-file (out file :direction :output) (write-string "return { name = ... }" out))
       (with-open-file (out broken :direction :output) (write-string "return +" out))
       (with-luatex-state (state libraries)
         (setf (libraries-module-finder libraries)
               (lambda (name kind)
                 (let ((name (lua-text name)))
                   (push (cons name kind) asked)
                   (cond ((string= name "some/module") file)
                         ((string= name "broken") broken)))))
         (is string= "some.module" (text-eval state "return require('some.module').name"))
         (is equal '(("some/module" . "lua")) asked)
         (setf asked '())
         (true (search (format nil "~%~C[kpse lua searcher] file not found: 'no.such'~%~C[kpse C searcher] file not found: 'no.such'"
                               #\Tab #\Tab)
                       (nth-value 1 (text-eval state "return pcall(require, 'no.such')"))))
         (is equal '(("no/such" . "lua") ("no.such" . "lua") ("no/such" . "clua") ("no.such" . "clua"))
             (subseq (reverse asked) 0 4))
         (true (search "error loading module broken from file"
                       (nth-value 1 (text-eval state "return pcall(require, 'broken')"))))
         (setf (libraries-module-finder libraries) nil)
         (is string= "plain"
             (text-eval state "package.path = ... return require('a').name == 'a' and 'plain'"
                        (format nil "~A/?.lua" directory))))))))

(define-test c-module-finder
  :parent lisptex-lualibs-suite
  (call-with-scratch
   (lambda (directory)
     (sb-ext:run-program "sh" (list "-c" "mkdir \"$1/deep\" && ln -s \"$LISPTEX_LUALIBS\" \"$1/deep/lpeg.so\""
                                    "sh" directory)
                         :search t)
     (with-luatex-state (state libraries
                         :module-finder (lambda (name kind)
                                          (when (and (string= kind "clua")
                                                     (string= (lua-text name) "deep/lpeg"))
                                            (format nil "~A/deep/lpeg.so" directory))))
       ;; The symbol luaopen_deep_lpeg does not exist, which proves the file was found and opened.
       (true (search "luaopen_deep_lpeg"
                     (nth-value 1 (text-eval state "return pcall(require, 'deep.lpeg')"))))
       (is eq t (lua-eval state "local before = package.cpath
                                 pcall(require, 'deep.lpeg')
                                 return before == package.cpath"))))))

(defun open-restricted (state &rest options)
  (let ((libraries (apply #'open-libraries state :kpse-used t options)))
    (lua-eval state "reported = {}
texio = { write_nl = function(s) reported[#reported + 1] = s end }
recorded = {}
kpse = {
  in_name_ok_silent_extended = function(n) return not n:find('secret') end,
  out_name_ok_silent_extended = function(n) return not n:find('secret') and not n:find('readonly') end,
  record_input_file = function(n, m) recorded[#recorded + 1] = m .. n end,
  record_output_file = function(n, m) recorded[#recorded + 1] = m .. n end }")
    (finish-libraries state libraries)))

(define-test restricted-shell-escape
  :parent lisptex-lualibs-suite
  (let ((state (make-lua-state)))
    (unwind-protect
         (progn
           (open-restricted state :shell-escape :restricted :debug-library nil
                                  :command-filter (lambda (command)
                                                    (let ((command (lua-text command)))
                                                      (cond ((eql 0 (search "echo" command))
                                                             (values 2 "echo filtered"))
                                                            ((string= command "'bad") -1)
                                                            (t 0)))))
           (is string= "filtered
" (text-eval state "return io.popen('echo anything'):read('a')"))
           (is string= "specific command execution disabled"
               (nth-value 1 (text-eval state "return io.popen('rm x')")))
           (is string= "bad command line quoting"
               (nth-value 1 (text-eval state "return io.popen(\"'bad\")")))
           (is string= "Command execution disabled via shell_escape='p'"
               (nth-value 1 (text-eval state "return os.execute('rm x')")))
           (is string= "Quoting error in system command line."
               (nth-value 1 (text-eval state "return os.execute(\"'bad\")")))
           (is = 2 (lua-eval state "return os.execute()"))
           (is eq nil (lua-eval state "return io.open('secret')"))
           (is string= "LuaTeX: operation not permitted"
               (nth-value 1 (text-eval state "return os.remove('readonly')")))
           (is = -1 (nth-value 2 (lua-eval state "return lfs.mkdir('secret')")))
           (is eq :false (lua-eval state "return (pcall(lfs.dir, 'secret'))"))
           (is eq :false (lua-eval state "return (pcall(io.lines, 'secret'))"))
           (call-with-scratch
            (lambda (directory)
              (is string= "a|b"
                  (text-eval state "local name = ... .. '/f'
local f = io.open(name, 'w') f:write('a\\rb\\n') f:close()
local lines = {} for line in io.lines(name) do lines[#lines + 1] = line end
assert(recorded[1] == 'w' .. name)
return table.concat(lines, '|')" directory)))))
      (close-lua-state state))))

(define-test disabled-shell-escape
  :parent lisptex-lualibs-suite
  (let ((state (make-lua-state)))
    (unwind-protect
         (progn
           (open-restricted state :shell-escape :disabled)
           (dolist (call '("os.execute('x')" "os.spawn('x')" "os.exec('x')"))
             (is string= "All command execution disabled."
                 (nth-value 1 (text-eval state (concatenate 'string "return " call)))))
           (is = 0 (lua-eval state "return os.execute()"))
           (is string= "all command execution is disabled"
               (nth-value 1 (text-eval state "return io.popen('x')"))))
      (close-lua-state state))))

(define-test safer-mode
  :parent lisptex-lualibs-suite
  (let ((state (make-lua-state)))
    (unwind-protect
         (progn
           (open-restricted state :shell-escape :restricted :safer t)
           (is eq t (lua-eval state "return debug == nil and package.searchers[3] == nil"))
           (is equalp #() (coerce (multiple-value-list (lua-eval state "return io.open('f')")) 'vector))
           (lua-eval state "io.open('f') os.remove('f')")
           (is equal '("safer option set, function \"io.open\" is disabled"
                       "safer option set, function \"os.remove\" is disabled")
               (let ((reported (text-eval state "return reported")))
                 (list (gethash 1 reported) (gethash 2 reported)))))
      (close-lua-state state))))

(define-test gzip-survives-failed-close
  :parent lisptex-lualibs-suite
  (call-with-scratch
   (lambda (directory)
     (with-luatex-state (state libraries)
       (is string= "one,two"
           (text-eval state "local name = ... .. '/f.gz'
local f = gzip.open(name, 'wb') f:write('one\\ntwo\\n') f:close()
local lines = {}
for i = 1, 50 do
  lines = {} for line in gzip.lines(name) do lines[#lines + 1] = line end
end
local data = io.open(name, 'rb'):read('a')
local cut = io.open(name, 'wb') cut:write(data:sub(1, -6)) cut:close()
for i = 1, 50 do local g = gzip.open(name) g:read(100) g:close() end
local w = gzip.open(name, 'wb') w:read(10) w:close()
collectgarbage()
return table.concat(lines, ',')" directory))))))

(define-test children-can-get-sigpipe
  :parent lisptex-lualibs-suite
  (with-luatex-state (state libraries)
    (dolist (run '("os.execute('grep SigIgn /proc/self/status > \"$OUT\"')"
                   "os.spawn{'sh', '-c', 'grep SigIgn /proc/self/status > \"$OUT\"'}"))
      (call-with-scratch
       (lambda (directory)
         (let ((mask (text-eval state (format nil "os.setenv('OUT', ... .. '/out') ~A
return io.open(os.getenv('OUT')):read('a'):match('%x+$') or io.open(os.getenv('OUT')):read('a'):match('SigIgn:%s*(%x+)')" run)
                                directory)))
           (false (logbitp 12 (parse-integer mask :radix 16)))))))))

(define-test readline-on-a-pipe
  :parent lisptex-lualibs-suite
  (with-luatex-state (state libraries)
    (is string= "a|b||c|d"
        (text-eval state "local f = io.popen([[printf 'a\\rb\\r\\rc\\r\\nd']])
local lines = {} for line in function() return fio.readline(f) end do lines[#lines + 1] = line end
return table.concat(lines, '|')"))))

(define-test exec-replaces-the-process
  :parent lisptex-lualibs-suite
  (with-luatex-state (state libraries)
    (let ((pid (sb-posix:fork)))
      (when (zerop pid)
        (handler-case (lua-eval state "os.exec{'sh', '-c', 'exit 41'}")
          (serious-condition () nil))
        (sb-ext:exit :code 1 :abort t))
      (is = 41 (sb-posix:wexitstatus (nth-value 1 (sb-posix:waitpid pid 0)))))))

(define-test missing-modules
  :parent lisptex-lualibs-suite
  (let ((path (sb-posix:getenv "LISPTEX_LUALIBS")))
    (unwind-protect
         (progn (sb-posix:setenv "LISPTEX_LUALIBS" "/nonexistent.so" 1)
                (fail (make-luatex-state) modules-not-found))
      (sb-posix:setenv "LISPTEX_LUALIBS" path 1))))
