(in-package :lisptex.nodelib.tests)

;;; Tracebacks of errors in library functions. The engine shows them with traceback.lua, which takes
;;; the frames of the binding for the C functions they stand for.

(defun install-engine-traceback (bench)
  (unless (bench-library bench) (start-subject bench))
  (let ((state (bench-state bench)))
    (lua:lua-load-file state (uiop:native-namestring
                              (asdf:system-relative-pathname "lisptex-nodelib"
                                                             "src/engine/traceback.lua")))
    (lua:lua-pcall state 0 0)))

(defun traced-source (expression) (format nil "traced([==[~a]==])~%" expression))

(defparameter *failing-calls*
  '("node.new('whatsit')" "node.new('whatsit', 'zork')" "node.new('zork')" "node.new()"
    "node.new({})" "node.new(-1)" "node.direct.new('whatsit')" "node.direct.new('zork')"
    "node.copy(1)" "node.copy({})" "node.copy_list('a')" "node.direct.copy({})"
    "node.new('kern').next.next" "node.new('glue') .. 'x'" "tostring(node.new('kern')) + {}"
    "node.new('kern').zork.zork" "node.hpack(3)" "node.set_attribute(5, 1, 2)"
    "node.free({})" "node.flush_list('x')" "node.id(print)" "node.type(node)"
    "node.insert_before(1, 2, 3)" "node.remove(1, 2)" "node.setglue(1)" "node.getfield(1, 'x')"
    "(function() local new = node.new new('whatsit') end)()"
    "(function() local kern = node.new('kern') kern.next = 'x' end)()"
    "(function() local kern = node.new('kern') kern.zork = 1 end)()"
    "node.direct.setfield(node.direct.new('kern'), 'zork', 1)"))

(define-test tracebacks-of-constructors-are-luatex-s
  :parent lisptex-nodelib-suite
  (with-bench
    (install-engine-traceback *bench*)
    (dolist (call *failing-calls*)
      (true (agrees (traced-source call)) "~a" call))))

(defun failing-calls ()
  "Calls of every function with a wrong argument, as far as they raise an error that does not end
the run of LuaTeX. Errors of the library's own stand where LuaTeX crashes."
  (loop for (prefix table) in '(("node" :node) ("node.direct" :direct))
        append (loop for name in (remove "direct" (library-function-names table) :test #'string=)
                     append (loop for argument in '("{}" "'zork'" "print" "")
                                  for call = (format nil "~a.~a(~a)" prefix name argument)
                                  for line = (first (subject-transcript (traced-source call)))
                                  when (and (search "stack traceback:" line)
                                                 (not (search "node library:" line)))
                                         collect call))))

(define-test every-function-is-named-in-its-tracebacks
  :parent lisptex-nodelib-suite
  (with-bench
    (install-engine-traceback *bench*)
    (let ((calls (failing-calls)))
      (format t "~&~d failing calls~%" (length calls))
      (true (> (length calls) 50))
      (dolist (call calls) (true (agrees (traced-source call)) "~a" call)))))

(defun in-tail-position (call)
  "CALL as the last thing a Lua function does, which leaves the frame of that function if CALL runs
a C function."
  (format nil "(function() local function caller() return ~a end local r = caller() end)()"
          call))

(define-test tail-calls-keep-the-frame-of-their-function
  :parent lisptex-nodelib-suite
  (with-bench
    (install-engine-traceback *bench*)
    (dolist (call (append (remove-if (lambda (call) (search "(function" call)) *failing-calls*)
                          (failing-calls)))
      (let ((call (in-tail-position call)))
        (true (agrees (traced-source call)) "~a" call)))))

(define-test results-pass-through-unchanged
  :parent lisptex-nodelib-suite
  (with-bench
    (true (agrees "for _, text in ipairs { 'node.free()', 'node.next(node.new(10))',
  'node.getglue(node.new(12))', 'node.types()', 'node.direct.getwhd(node.direct.new(0))' } do
  local results = table.pack(load('return ' .. text)())
  local kinds = {}
  for i = 1, results.n do kinds[i] = type(results[i]) end
  step_results(text, results.n, table.concat(kinds, ' '))
end
"))))
