(in-package #:lisptex.lualibs.tests)

(defparameter *key-lister*
  "local seen, out = {}, {}
local function add(line) out[#out + 1] = line end
local function walk(prefix, t)
  local keys = {}
  for k in next, t do
    if type(k) == 'string' then keys[#keys + 1] = k end
  end
  table.sort(keys)
  for _, k in ipairs(keys) do
      local v = rawget(t, k)
      local name = prefix .. k
      add(name .. ' ' .. type(v))
      if type(v) == 'table' and not seen[v] and name ~= 'os.env'
         and name ~= 'package.loaded' then
        seen[v] = true
        walk(name .. '.', v)
      end
  end
end
seen[_G] = true
walk('', _G)
for k in next, package.loaded do add('package.loaded.' .. k .. ' module') end
for k, v in ipairs(package.searchers) do add('package.searchers[' .. k .. '] ' .. type(v)) end
local function meta(name, v)
  local getmeta = debug and debug.getmetatable or getmetatable
  for k, x in next, (getmeta(v)) do add('metatable ' .. name .. '.' .. tostring(k) .. ' ' .. type(x)) end
end
meta('file', io.stdout)
meta('zstream', zlib.compressobj())
meta('lpeg', lpeg.P(1))
meta('lua.name', lua.name)
meta('lua.bytecode', lua.bytecode)
meta('string', '')
do
  local ok, message = pcall(require, 'ffi')
  add('require-ffi ' .. tostring(ok) .. ' ' .. (ok and '' or tostring(message)))
end
table.sort(out)
KEYS = table.concat(out, '\\n')"
  "Lua source that leaves one line per name reachable from the globals in KEYS.")

(defparameter *foreign-tables*
  ;; Everything here belongs to the engine or to a library outside this module.
  '("callback" "font" "fontloader" "img" "kpse" "lang" "mplib" "node" "pdf" "pdfe" "pdfscanner"
    "status" "tex" "texconfig" "texio" "token" "vf"))

(defun foreign-key-p (line)
  (let* ((name (subseq line 0 (position #\Space line)))
         (name (if (eql 0 (search "package.loaded." name)) (subseq name 15) name)))
    (member (subseq name 0 (position #\. name)) *foreign-tables* :test #'string=)))

(defun key-lines (text)
  (remove-if #'foreign-key-p (remove "" (uiop:split-string text :separator '(#\Newline))
                                     :test #'string=)))

(defun subject-keys ()
  (with-luatex-state (state libraries :startup-file "keys.lua")
    (lua-eval state *key-lister*)
    (key-lines (lua-eval state "return KEYS" :strings :latin-1))))

(defun file-text (path)
  (with-open-file (in path :external-format :latin-1)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun call-with-scratch (function)
  (let ((directory (sb-posix:mkdtemp
                    (concatenate 'string
                                 (string-right-trim "/" (uiop:native-namestring
                                                         (truename (uiop:temporary-directory))))
                                 "/lualibs-XXXXXX"))))
    (unwind-protect (funcall function directory)
      (delete-scratch directory))))

(defun reference-keys (program &rest arguments)
  "The keys PROGRAM reports. luatex gets the lister through \\directlua, texlua as its script."
  (call-with-scratch
   (lambda (directory)
     (flet ((write-file (name text)
              (with-open-file (out (format nil "~A/~A" directory name) :direction :output)
                (write-string text out))))
       (write-file "keys.lua"
                   (format nil "~A~%local f = io.open('keys.txt', 'w') f:write(KEYS) f:close()"
                           *key-lister*))
       (write-file "keys.tex"
                   "\\catcode123=1 \\catcode125=2 \\directlua{dofile('keys.lua')}\\end")
       (sb-ext:run-program program
                           (append arguments
                                   (list (if (string= program "texlua") "keys.lua" "keys.tex")))
                           :search t :directory (concatenate 'string directory "/"))
       (key-lines (file-text (concatenate 'string directory "/keys.txt")))))))

(defun check-keys (reference subject)
  (let ((missing (set-difference reference subject :test #'string=))
        (extra (set-difference subject reference :test #'string=)))
    (format t "~&~@[missing: ~{~A~^, ~}~%~]~@[extra: ~{~A~^, ~}~%~]" missing extra)
    (true (> (length reference) 200))
    (is equal '() missing)
    (is equal '() extra)))

(defparameter *engine-stubs*
  "kpse = setmetatable({}, { __index = function() return function() return true end end })
texio = { write_nl = function() end }
tex = {}"
  "What luatex-core.lua needs of the engine's libraries when shell escape is restricted.")

(defun engine-keys (&rest options)
  "Keys of a state opened as the TeX engine would open it."
  (let ((state (make-lua-state)))
    (unwind-protect
         (let ((libraries (apply #'open-libraries state :kpse-used t options)))
           (lua-eval state *engine-stubs*)
           (finish-libraries state libraries)
           (lua-eval state *key-lister*)
           (key-lines (lua-eval state "return KEYS" :strings :latin-1)))
      (close-lua-state state))))

(define-test keys-texlua
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "texlua") (subject-keys)))

(define-test keys-luatex-restricted
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "luatex" "--ini" "--interaction=batchmode")
              (engine-keys :shell-escape :restricted :debug-library nil)))

(define-test keys-luatex-no-shell-escape
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "luatex" "--ini" "--interaction=batchmode" "--no-shell-escape")
              (engine-keys :shell-escape :disabled :debug-library nil)))

(define-test keys-luatex-socket
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "luatex" "--ini" "--interaction=batchmode" "--socket")
              (engine-keys :shell-escape :restricted :debug-library nil :socket t)))

(define-test keys-luatex-no-socket
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "luatex" "--ini" "--interaction=batchmode" "--shell-escape"
                              "--nosocket")
              (engine-keys :shell-escape :unrestricted :socket nil)))

(define-test keys-luatex-shell-escape
  :parent lisptex-lualibs-suite
  (check-keys (reference-keys "luatex" "--ini" "--interaction=batchmode" "--shell-escape")
              (engine-keys :shell-escape :unrestricted)))
