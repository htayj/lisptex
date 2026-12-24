(in-package #:lisptex.lualibs.tests)

;;; Which libraries the command line options of luatex leave. --safer takes away io.open, so the
;;; answers go to standard output.

(defparameter *gating-probe*
  "local function has(name)
  local ok, result = pcall(require, name)
  return name .. '=' .. type(_G[name]) .. '/' .. (ok and type(result) or tostring(result):match('^[^\\n]*'))
end
local r = {}
for _, name in ipairs { 'ffi', 'socket', 'socket.core', 'mime', 'ltn12', 'mbox', 'zip', 'debug' } do
  r[#r + 1] = has(name)
end
r[#r + 1] = tostring((select(2, pcall(tonumber)))) .. ' ' .. tostring((select(2, pcall(type))))
for i = 1, 5 do r[#r + 1] = type(package.searchers[i]) end
r[#r + 1] = tostring((package.loadlib('x', 'y'))) .. ' ' .. type(package.preload.ffi)
RESULT = 'PROBE ' .. table.concat(r, ' ; '):gsub('%s+', ' ')
")

(defun reference-gating (options)
  (call-with-scratch
   (lambda (directory)
     (with-open-file (out (format nil "~A/probe.tex" directory) :direction :output)
       (format out "\\catcode123=1 \\catcode125=2 \\directlua{dofile('probe.lua')}\\end~%"))
     (with-open-file (out (format nil "~A/probe.lua" directory) :direction :output)
       (format out "~A~%print() print(RESULT)~%" *gating-probe*))
     (let ((text (with-output-to-string (out)
                   (sb-ext:run-program "luatex"
                                       (append '("--ini" "--interaction=nonstopmode") options
                                               '("probe.tex"))
                                       :search t :output out
                                       :directory (concatenate 'string directory "/")))))
       (find-if (lambda (line) (eql 0 (search "PROBE" line)))
                (uiop:split-string text :separator '(#\Newline)))))))

(defun subject-gating (options)
  (let ((state (make-lua-state)))
    (unwind-protect
         (let ((libraries (apply #'open-libraries state :kpse-used t options)))
           (lua-eval state *engine-stubs*)
           (finish-libraries state libraries)
           (lua-eval state *gating-probe*)
           (lua-eval state "return RESULT" :strings :latin-1))
      (close-lua-state state))))

(define-test libraries-the-options-leave
  :parent lisptex-lualibs-suite
  (loop for (reference . subject)
          in '((() :shell-escape :restricted :debug-library nil)
               (("--shell-escape") :shell-escape :unrestricted)
               (("--no-shell-escape") :shell-escape :disabled :debug-library nil)
               (("--safer") :shell-escape :restricted :debug-library nil :safer t)
               (("--safer" "--shell-escape") :shell-escape :unrestricted :safer t)
               (("--safer" "--socket") :shell-escape :restricted :debug-library nil :safer t)
               (("--socket") :shell-escape :restricted :debug-library nil :socket t)
               (("--shell-escape" "--nosocket") :shell-escape :unrestricted :socket nil))
        do (is equal (reference-gating reference) (subject-gating subject) "~A" reference)))
