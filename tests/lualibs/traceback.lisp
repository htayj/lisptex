(in-package #:lisptex.lualibs.tests)

;;; Tracebacks of errors in functions that lisptex-lua pushes, as the engine shows them.

(defparameter *traced*
  "function traced(source)
  local ok, text = xpcall(assert(load(source, '=call', 't')), debug.traceback)
  return ok, ok or text:match(\"^(.-)\\n%s*%[C%]: in function 'xpcall'\") or text
end
"
  "Lua source for the traceback of an error down to the call that caught it.")

(defun open-font-and-pdfe (state)
  (let ((nodes (lisptex.nodelib:open-node-library state)))
    (lisptex.fontlib:open-font-library
     (make-instance 'lisptex.fontlib:font-table :node-library nodes) state)
    (lisptex.pdfe:open-pdfe-library state)
    (lua-load-file state (uiop:native-namestring
                          (asdf:system-relative-pathname "lisptex-lualibs"
                                                         "src/engine/traceback.lua")))
    (lua-pcall state 0 0)))

(defun library-names (table)
  "The functions of TABLE that lisptex and texlua both have."
  (sort (map 'list #'lua-text
             (table-values (lua-eval (bench-state *bench*)
                                     (format nil "local r = {}
for k, v in next, ~A do if type(v) == 'function' then r[#r + 1] = k end end
return r" table))))
        #'string<))

(defun table-values (table)
  (loop for i from 1 to (hash-table-count table) collect (gethash i table)))

(defun traced-source (call)
  (format nil "~Atry(function() return traced(~A) end)" *traced* (lua-string-literal call)))

(defun check-tracebacks (table arguments minimum)
  "Compare the tracebacks of all functions of TABLE with each of ARGUMENTS. Calls that crash
texlua, or on which one side raises no error, have none to compare."
  (let ((compared 0))
    (dolist (name (library-names table))
      (dolist (argument arguments)
        (let* ((call (format nil "local r = ~A.~A(~A)" table name argument))
               (source (traced-source call))
               (reference (reference-transcript source)))
          (when (search "stack traceback:" reference)
            (incf compared)
            (is string= reference (subject-transcript source) "~A" call)))))
    (format t "~&~A: ~D tracebacks~%" table compared)
    (true (>= compared minimum))))

(define-test font-and-pdfe-functions-keep-their-frame
  :parent lisptex-lualibs-suite
  (with-bench ()
    (clear-directory (bench-reference-directory *bench*))
    (clear-directory (bench-subject-directory *bench*))
    (open-font-and-pdfe (bench-state *bench*))
    (check-tracebacks "font" '("{}" "'zork'" "print" "") 10)
    (check-tracebacks "pdfe" '("{}" "'zork'" "print" "") 5)))
