(in-package #:lisptex.luakpse)

(defun source (system name)
  (uiop:read-file-string (asdf:system-relative-pathname system name)))

(defparameter *support-source* (source "lisptex-lualibs" "src/lualibs/support.lua"))

(defun push-primitives (state functions)
  "A table of the Lisp functions in FUNCTIONS, an alist of names and (STATE -> result count)."
  (lua-new-table state)
  (loop for (name . function) in functions
        do (lua-push-function state function)
           (lua-set-field state -2 name)))

(defun primitive (function)
  "FUNCTION receives the Lua arguments as Lisp values, strings as octets."
  (lua-wrap-lisp-function function))

(defun run-library-chunk (state source chunk-name metatable-name primitives)
  "Call SOURCE with lauxlib's checkers, PRIMITIVES and the named metatable."
  (lua-register-metatable state metatable-name)
  (with-lua-stack-guard (state 0)
    (lua-load-string state source :chunk-name chunk-name)
    (lua-load-string state *support-source* :chunk-name "=[luakpse support]")
    (lua-pcall state 0 1)
    (push-primitives state primitives)
    (lua-get-field state +lua-registryindex+ metatable-name)
    (lua-pcall state 3 0)))

(defun text (octets)
  "What C sees of a NUL-terminated Lua string."
  (declare (type octets octets))
  (let ((end (or (position 0 octets) (length octets))))
    (lua-text (subseq octets 0 end) :replacement (code-char #xFFFD))))

(defun boolean-value (generalized)
  (if generalized t :false))
