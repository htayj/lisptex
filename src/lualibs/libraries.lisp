(in-package #:lisptex.lualibs)

(define-condition modules-not-found (error)
  ((path :initarg :path :reader modules-not-found-path))
  (:report (lambda (condition stream)
             (format stream "LISPTEX_LUALIBS does not name the compiled Lua modules: ~S"
                     (modules-not-found-path condition)))))

(deftype shell-escape () '(member :disabled :unrestricted :restricted))

(defstruct (libraries (:constructor %make-libraries))
  "What the libraries of one Lua state share with the engine."
  (shell-escape :unrestricted :type shell-escape)
  (safer-p nil :type boolean)
  (debug-library-p t :type boolean)
  (kpse-used-p nil :type boolean)
  ;; Called with a command's octets in :RESTRICTED mode. Returns shell_cmd_is_allowed's code
  ;; (-1, 0, 1 or 2) and, for 2, the command to run instead.
  (command-filter (constantly 0) :type function)
  ;; Called with a module name's octets and "lua" or "clua". Returns a file name or NIL. While this
  ;; is NIL itself, or returns :INACTIVE, `require' searches package.path and package.cpath.
  (module-finder nil :type (or null function))
  (call-level 0 :type fixnum)
  (bytecodes (make-hash-table) :type hash-table)
  (names (make-hash-table) :type hash-table)
  ;; Registry references: the table lua.get_functions_table returns, and the chunks' first arguments.
  (functions nil)
  (support nil)
  (host nil))

(defparameter *chunks*
  (loop for name in '("support" "string" "fio" "os" "lua" "searchers" "core")
        for file = (concatenate 'string name ".lua")
        collect (cons name
                      (uiop:read-file-string
                       (asdf:system-relative-pathname "lisptex-lualibs"
                                                      (concatenate 'string "src/lualibs/" file)))))
  "The Lua sources, read at load time so that saved images carry them.")

(defun modules-path ()
  (let ((path (uiop:getenv "LISPTEX_LUALIBS")))
    (if (and path (uiop:file-exists-p (uiop:parse-native-namestring path)))
        path
        (error 'modules-not-found :path path))))

(defun shell-escape-code (libraries)
  (ecase (libraries-shell-escape libraries)
    (:disabled 0)
    (:unrestricted 1)
    (:restricted 2)))

(defun unread-octets (state)
  "ungetc the string at index 2 onto the FILE * that starts the luaL_Stream at index 1."
  (let ((file (cffi:mem-ref (lua-to-lisp state 1) :pointer)))
    (loop for octet across (reverse (lua-to-bytes state 2))
          do (%ungetc octet file))
    0))

(defun table-list (table)
  "The elements of a converted Lua sequence."
  (loop for i from 1
        for (value found) = (multiple-value-list (gethash i table))
        while found
        collect value))

(defun host-functions (libraries)
  "Primitives for the Lua chunks. The chunks have already checked and converted the arguments."
  (flet ((flag (value) (if value t :false)))
    (list
     (cons "shell_escape" (lambda () (shell-escape-code libraries)))
     (cons "safer" (lambda () (flag (libraries-safer-p libraries))))
     (cons "debug_library" (lambda () (flag (libraries-debug-library-p libraries))))
     (cons "kpse_used" (lambda () (flag (libraries-kpse-used-p libraries))))
     (cons "call_level" (lambda () (libraries-call-level libraries)))
     (cons "allow_command"
           (lambda (command) (funcall (libraries-command-filter libraries) command)))
     (cons "find_module"
           (lambda (name kind)
             (let ((finder (libraries-module-finder libraries)))
               (let ((found (if finder (funcall finder name (lua-text kind)) :inactive)))
                 (if (eq found :inactive)
                     :false
                     (values t found))))))
     (cons "get_bytecode" (lambda (k) (values (gethash k (libraries-bytecodes libraries)))))
     (cons "set_bytecode"
           (lambda (k &optional code)
             (if code
                 (setf (gethash k (libraries-bytecodes libraries)) code)
                 (remhash k (libraries-bytecodes libraries)))
             (values)))
     (cons "get_name" (lambda (k) (values (gethash k (libraries-names libraries)))))
     (cons "set_name"
           (lambda (k &optional name)
             (if name
                 (setf (gethash k (libraries-names libraries)) name)
                 (remhash k (libraries-names libraries)))
             (values)))
     (cons "environ" (lambda () (coerce (environment-entries) 'vector)))
     (cons "putenv" (lambda (entry) (put-environment entry) (values)))
     (cons "unsetenv" (lambda (name) (with-c-string (pointer name) (%unsetenv pointer)) (values)))
     (cons "system" #'run-shell-command)
     (cons "exec"
           (lambda (file arguments)
             (let ((code (replace-process file (table-list arguments))))
               (values (error-text code) code))))
     (cons "spawn"
           (lambda (file arguments &optional environment)
             (let ((code (spawn-process file (table-list arguments)
                                        (if environment (table-list environment) :inherit))))
               (values code (spawn-failure-text code)))))
     (cons "mkdtemp" #'make-temporary-directory)
     (cons "nanosleep" (lambda (seconds) (sleep seconds) (values)))
     (cons "gettimeofday" #'wall-clock)
     (cons "times" #'process-times)
     (cons "uname" #'system-names))))

(defun push-host (state libraries)
  (lua-new-table state)
  (loop for (name . function) in (host-functions libraries)
        do (lua-push-lisp-function state function)
           (lua-set-field state -2 name))
  (lua-push-function state #'unread-octets)
  (lua-set-field state -2 "unread")
  (lua-push-string state "unix")
  (lua-set-field state -2 "platform_type")
  (lua-push-string state #+linux "linux" #+darwin "macosx" #+freebsd "freebsd"
                         #-(or linux darwin freebsd) "generic")
  (lua-set-field state -2 "platform_name"))

(defun run-chunk (state name &rest arguments)
  "Run one of *CHUNKS*. Each argument is a registry reference or a value for LUA-PUSH-LISP."
  (lua-load-string state (cdr (assoc name *chunks* :test #'string=))
                   :chunk-name (format nil "=[lualibs ~A]" name))
  (dolist (argument arguments)
    (lua-push-lisp state argument))
  (lua-pcall state (length arguments) 1))

(defparameter *open-modules*
  "local path, socket, harfbuzz = ...
local loadlib, loaded = package.loadlib, package.loaded
local function symbol(name)
  return assert(loadlib(path, name))
end
local function open(name)
  return symbol('luaopen_' .. name)
end
local function require_f(name, opener)
  local result = opener(name)
  loaded[name] = result
  _G[name] = result
end
local openers = {}
for _, name in ipairs { 'base', 'math', 'bit32', 'lpeg', 'unicode', 'zip', 'md5', 'sha2', 'lfs', 'ffi',
                        'socket_core', 'mime_core', 'zlib', 'gzip', 'package' } do
  openers[name] = open(name)
end
openers.base('_G')
for _, name in ipairs { 'math', 'bit32', 'lpeg', 'unicode', 'zip', 'md5', 'sha2', 'lfs', 'ffi' } do
  require_f(name, openers[name])
end
if harfbuzz then
  require_f('luaharfbuzz', open('luaharfbuzz'))
end
local preloads
if socket then
  loaded['socket.core'] = openers.socket_core()
  loaded.socket = nil
  preloads = { 'mbox', 'headers', 'socket', 'ltn12', 'mime', 'url', 'tp', 'smtp', 'http', 'ftp' }
else
  preloads = { 'ltn12', 'mime' }
end
loaded['mime.core'] = openers.mime_core()
loaded.mime = nil
for _, name in ipairs(preloads) do
  symbol('luatex_' .. name .. '_lua_open')()
end
openers.zlib()
openers.gzip()
symbol('lisptex_set_host')(nil)
open('mplib')()
open('ff')()
require_f('package', openers.package)")

(defvar *engine* "luatex"
  "The engine new Lua states belong to unless OPEN-LIBRARIES is told otherwise.")

(defvar *socket* :automatic
  "Whether new Lua states get the socket library: T, NIL, or :AUTOMATIC for unrestricted shell
escape without --safer.")

(defun set-tex-host (state &key warning batch-mode-p prompt record-input)
  "Tell the C libraries that TeX is there. WARNING is called with a tag and a message when mplib is
asked for what LuaTeX leaves out of it, BATCH-MODE-P when loadfile or dofile would read standard
input, PROMPT before dofile does, and RECORD-INPUT with the octets of the name of a loaded file."
  (with-lua-stack-guard (state 0)
    (lua-load-string state "local path, host = ... package.loadlib(path, 'lisptex_set_host')(host)"
                     :chunk-name "=[lualibs host]")
    (lua-push-string state (modules-path))
    (lua-new-table state)
    (loop for (name function) in `(("warning" ,warning)
                                   ("batch_mode" ,(and batch-mode-p
                                                       (lambda ()
                                                         (if (funcall batch-mode-p) t :false))))
                                   ("prompt" ,prompt)
                                   ("record_input" ,record-input))
          when function
            do (lua-push-lisp-function state function)
               (lua-set-field state -2 name))
    (lua-pcall state 2 0)))

(defun set-arguments (state arguments &key (script-index 0))
  "Set the global `arg': the element of ARGUMENTS at SCRIPT-INDEX becomes arg[0]."
  (let ((table (make-lua-table)))
    (loop for argument in arguments
          for i from (- script-index)
          do (setf (gethash i table) argument))
    (lua-push-lisp state table)
    (lua-set-global state "arg")))

(defun open-libraries (state &key (shell-escape :unrestricted) safer (debug-library t) kpse-used
                               (command-filter (constantly 0)) module-finder
                               (socket (if (eq *socket* :automatic)
                                           (and (eq shell-escape :unrestricted) (not safer))
                                           *socket*))
                               (engine *engine*) startup-file (self-directory "") (arguments '()) (script-index 0))
  "Open LuaTeX's non-TeX libraries in STATE and return the LIBRARIES object that controls them.
Call FINISH-LIBRARIES when the engine's own libraries are in place. SOCKET is whether the socket
library is there: --socket asks for it, --nosocket and --safer forbid it, and otherwise only
unrestricted shell escape turns it on. mime and ltn12 are always there. ENGINE is \"luatex\" or
\"luahbtex\", which alone has luaharfbuzz."
  (let ((libraries (%make-libraries :shell-escape shell-escape
                                    :safer-p (and safer t)
                                    :debug-library-p (and debug-library t)
                                    :kpse-used-p (and kpse-used t)
                                    :command-filter command-filter
                                    :module-finder module-finder)))
    (use-c-locale)
    (dolist (entry '("LC_CTYPE=C" "LC_COLLATE=C" "LC_NUMERIC=C"))
      (put-environment entry))
    (put-environment (concatenate 'string "engine=" engine))
    (with-lua-stack-guard (state 0)
      (lua-eval state *open-modules* :args (list (modules-path) (if socket t :false)
                                              (if (string= engine "luahbtex") t :false)))
      (run-chunk state "support")
      (let ((support (lua-ref state))
            (host (progn (push-host state libraries) (lua-ref state)))
            (functions (progn (lua-new-table state) (lua-ref state))))
        (setf (libraries-functions libraries) functions
              (libraries-support libraries) support
              (libraries-host libraries) host)
        (dolist (chunk `(("string" ,support)
                         ("fio" ,support ,host)
                         ("os" ,support ,host ,self-directory)
                         ("lua" ,support ,host ,startup-file ,functions)
                         ("searchers" ,support ,host)))
          (apply #'run-chunk state chunk)
          (lua-pop state 1))
        (lua-eval state "package.loadlib(..., 'lisptex_open_files')()" :args (list (modules-path))))
      (set-arguments state arguments :script-index script-index))
    libraries))

(defun finish-libraries (state libraries)
  "Apply what luatex-core.lua does. With KPSE-USED and restricted shell escape this needs the global
tables `kpse' and `texio'."
  (with-lua-stack-guard (state 0)
    (run-chunk state "core" (libraries-support libraries) (libraries-host libraries))
    (lua-pop state 1))
  libraries)

(defun make-luatex-state (&rest options)
  "Return a new state that looks like texlua's, and its LIBRARIES. OPTIONS go to OPEN-LIBRARIES."
  (let ((state (make-lua-state))
        (ready nil))
    (unwind-protect
         (let ((libraries (apply #'open-libraries state options)))
           (finish-libraries state libraries)
           (setf ready t)
           (values state libraries))
      (unless ready
        (close-lua-state state)))))

(defmacro with-luatex-state ((state &optional (libraries (gensym "LIBRARIES")) &rest options)
                             &body body)
  `(multiple-value-bind (,state ,libraries) (make-luatex-state ,@options)
     (declare (ignorable ,libraries))
     (unwind-protect (progn ,@body)
       (close-lua-state ,state))))
