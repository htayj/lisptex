(in-package #:lisptex.lua.tests)

(defstruct mock-node
  (id 0 :type fixnum)
  (kind :glyph :type keyword)
  (width 0 :type fixnum))

(defvar *unit-finalized* nil)

(define-lua-metatable mock-node-mt
    (:lua-name "lisptex.test.node")
  (:method "kind" (n) (string-downcase (symbol-name (mock-node-kind n))))
  (:method "width" (n) (mock-node-width n))
  (:method "set_width" (n w) (setf (mock-node-width n) w))
  (:metamethod "__tostring" (n)
    (format nil "node<~A:~D>" (mock-node-kind n) (mock-node-id n)))
  (:metamethod "__len" (n &optional unused)
    (declare (ignore unused))
    (mock-node-width n))
  (:metamethod "__eq" (a b)
    (and (mock-node-p a) (mock-node-p b) (= (mock-node-id a) (mock-node-id b))))
  (:metamethod "__add" (a b)
    (+ (mock-node-width a) (mock-node-width b)))
  (:finalizer (n)
    (push (mock-node-id n) *unit-finalized*)))

(defvar *mock-counts* (make-hash-table :test #'eql))
(defvar *mock-hsize* 655360)

(defun mock-sp-fn (n)
  (* n 65536))

(define-lua-library mock-tex-lib
    (:name "mocktex"
     :strings :utf-8
     :global t
     :package-loaded t)
  (:metatable mock-node-mt)
  (:constant "version" 115)
  (:constant "engine" "lisptex")
  (:function "sp" #'mock-sp-fn)
  (:function "add" (a b) (+ a b))
  (:state-function "state_open" (state x)
    (if (lua-state-open-p state) (+ x 1) 0))
  (:raw-function "make_node" (state)
    (let ((id (lua-to-integer state 1))
          (w (lua-to-integer state 2)))
      (lua-push-userdata state (make-mock-node :id id :width w) 'mock-node-mt)
      1))
  (:raw-function "sum_all" (state)
    (let ((n (lua-get-top state))
          (acc 0))
      (dotimes (i n)
        (incf acc (lua-to-integer state (1+ i))))
      (lua-push-integer state acc)
      1))
  (:metamethod "__index" (tbl key)
    (declare (ignore tbl))
    (if (equal key "hsize")
        *mock-hsize*
        nil))
  (:metamethod "__newindex" (tbl key val)
    (declare (ignore tbl))
    (if (equal key "hsize")
        (setf *mock-hsize* val)
        (lua-error "unknown tex parameter: ~A" key)))
  (:subtable "count"
    (:metamethod "__index" (tbl idx)
      (declare (ignore tbl))
      (gethash idx *mock-counts* 0))
    (:metamethod "__newindex" (tbl idx val)
      (declare (ignore tbl))
      (setf (gethash idx *mock-counts*) val))))

(define-test test-state-lifecycle
  :parent lisptex-lua-suite
  (let ((state (make-lua-state)))
    (true (lua-state-p state))
    (true (lua-state-open-p state))
    (is = 503.0d0 (lua-version state))
    (is = 0 (lua-get-top state))
    (close-lua-state state)
    (false (lua-state-open-p state))
    ;; Closing again is idempotent.
    (close-lua-state state)
    (fail (lua-get-top state) lua-state-closed-error))
  ;; State without standard libraries still supports callbacks, errors, tracebacks, and GC.
  (with-lua-state (state :open-libs nil)
    (is eq nil (lua-eval state "return print"))
    (is = 42 (lua-eval state "return 40 + 2"))
    (lua-register-function state "fail_me"
                           (lua-wrap-lisp-function (lambda () (lua-error "bare error"))))
    (handler-case
        (progn
          (lua-eval state "local function inner() local r = fail_me(); return r end
                           local x = inner(); return x")
          (false t "expected error"))
      (lua-runtime-error (c)
        (true (search "bare error" (lua-condition-message c)))
        (true (search "inner" (lua-condition-traceback c)))))
    (is = 0 (lua-get-top state))
    (lua-collect-garbage state)))

(define-test test-multiple-independent-states
  :parent lisptex-lua-suite
  (with-lua-state (s1)
    (with-lua-state (s2)
      (lua-eval s1 "x = 111")
      (lua-eval s2 "x = 222")
      (is = 111 (lua-eval s1 "return x"))
      (is = 222 (lua-eval s2 "return x")))))

(define-test test-stack-api-and-types
  :parent lisptex-lua-suite
  (with-lua-state (state)
    (lua-push-nil state)
    (lua-push-boolean state t)
    (lua-push-boolean state :false)
    (lua-push-integer state 42)
    (lua-push-number state 3.5d0)
    (lua-push-string state (format nil "hi~Cworld~C~A" #\Null #\Tab (code-char #x03B1)))
    (lua-new-table state)
    (is = 7 (lua-get-top state))
    (is eq :nil (lua-type state 1))
    (true (lua-nil-p state 1))
    (is eq :boolean (lua-type state 2))
    (true (lua-to-boolean state 2))
    (false (lua-to-boolean state 3))
    (true (lua-integer-p state 4))
    (is = 42 (lua-to-integer state 4))
    (false (lua-integer-p state 5))
    (true (lua-number-p state 5))
    (is = 3.5d0 (lua-to-number state 5))
    (true (lua-string-p state 6))
    (is string= (format nil "hi~Cworld~C~A" #\Null #\Tab (code-char #x03B1))
        (lua-to-string state 6))
    ;; lua-to-string with :coerce does not mutate the number slot in place.
    (is string= "42" (lua-to-string state 4 :coerce t))
    (is eq :number (lua-type state 4))
    (true (lua-table-p state 7))
    ;; Integer range guard (no silent 64-bit wrap).
    (fail (lua-push-integer state (expt 2 70)) lua-argument-error)
    ;; Stack manipulation: insert, remove, replace, copy.
    (lua-push-integer state 999)
    (lua-insert state 1)
    (is = 999 (lua-to-integer state 1))
    (lua-remove state 1)
    (true (lua-nil-p state 1))
    (lua-set-top state 0)
    (is = 0 (lua-get-top state))))

(define-test test-binary-strings-and-non-utf8
  :parent lisptex-lua-suite
  (with-lua-state (state)
    (let ((raw (make-array 6 :element-type '(unsigned-byte 8)
                             :initial-contents '(#xFF #x00 #xFE #x80 #x01 #xC0))))
      (lua-push-bytes state raw)
      (is = 6 (lua-raw-len state -1))
      (is equalp raw (lua-to-bytes state -1))
      ;; Text is only produced on request, and never by guessing.
      (is equalp raw (lua-to-lisp state -1))
      (fail (lua-to-string state -1) lua-argument-error)
      (fail (lua-to-lisp state -1 :strings :utf-8) lua-argument-error)
      (is string= (map 'string #'code-char raw) (lua-to-lisp state -1 :strings :latin-1))
      (lua-pop state 1))))

(define-test test-eval-errors-and-tracebacks
  :parent lisptex-lua-suite
  (with-lua-state (state)
    ;; Multiple return values including embedded nil and false.
    (multiple-value-bind (a b c d)
        (lua-eval state "return 1, nil, false, 'ok'" :strings :utf-8)
      (is = 1 a)
      (is eq nil b)
      (is eq :false c)
      (is string= "ok" d))
    ;; Syntax error preserves stack depth.
    (lua-push-integer state 77)
    (fail (lua-eval state "local x = (") lua-syntax-error)
    (is = 1 (lua-get-top state))
    (is = 77 (lua-to-integer state 1))
    ;; Runtime error captures multi-frame traceback.
    (handler-case
        (progn
          (lua-eval state "local function deep() error('kaboom') end
                           local function mid() local r = deep(); return r end
                           local x = mid(); return x"
                    :chunk-name "@test_chunk.lua")
          (false t "expected lua-runtime-error"))
      (lua-runtime-error (c)
        (true (search "kaboom" (lua-condition-message c)))
        (true (search "deep" (lua-condition-traceback c)))
        (true (search "mid" (lua-condition-traceback c)))
        (true (search "test_chunk.lua" (lua-condition-traceback c)))))
    (is = 1 (lua-get-top state))
    ;; Missing file signals lua-file-error and preserves stack depth.
    (fail (lua-do-file state "/nonexistent/lisptex_missing_file.lua") lua-file-error)
    (is = 1 (lua-get-top state))
    (lua-pop state 1)))

(defvar *dynamic-canary* :outer)

(define-test test-callbacks-coroutines-and-nonlocal-safety
  :parent lisptex-lua-suite
  (with-lua-state (state)
    ;; Lisp callback called from inside a Lua coroutine operates on the coroutine stack.
    (lua-register-function
     state "lisp_double"
     (lua-wrap-lisp-function (lambda (x) (values (* x 2) (+ x 1)))))
    (multiple-value-bind (a b)
        (lua-eval state "local co = coroutine.create(function(v)
                           local x, y = lisp_double(v)
                           coroutine.yield(x, y)
                           return lisp_double(x)
                         end)
                         local ok1, r1, r2 = coroutine.resume(co, 21)
                         assert(ok1 and r1 == 42 and r2 == 22)
                         local ok2, r3, r4 = coroutine.resume(co)
                         assert(ok2)
                         return r3, r4")
      (is = 84 a)
      (is = 43 b))
    ;; Reentrant error + raw Lisp throw never unwinds through C or corrupts SBCL special bindings.
    (lua-register-function
     state "evil_throw"
     (lua-wrap-lisp-function
      (lambda ()
        (let ((*dynamic-canary* :inner))
          (throw 'escape-across-c :should-not-escape)))))
    (let ((*dynamic-canary* :outer))
      (catch 'escape-across-c
        (multiple-value-bind (ok err)
            (lua-eval state "return pcall(evil_throw)" :strings :utf-8)
          (is eq :false ok)
          (true (search "Non-local Lisp exit" err))))
      (is eq :outer *dynamic-canary*))
    ;; Protected table/global ops catch metamethod errors cleanly without longjmping through Lisp.
    (lua-eval state "bad_tbl = setmetatable({}, {
                       __index = function() error('index boom') end,
                       __newindex = function() error('newindex boom') end,
                       __len = function() error('len boom') end
                     })")
    (lua-get-global state "bad_tbl")
    (fail (lua-get-field state -1 "x") lua-runtime-error)
    (lua-push-integer state 5)
    (fail (lua-set-field state -2 "x") lua-runtime-error)
    (fail (lua-len state -1) lua-runtime-error)
    (is = 1 (lua-get-top state))
    (lua-pop state 1)))

(define-test test-userdata-metatables-and-gc
  :parent lisptex-lua-suite
  (setf *unit-finalized* nil)
  (with-lua-state (state)
    (let ((n1 (make-mock-node :id 1 :kind :glyph :width 100))
          (n2 (make-mock-node :id 2 :kind :kern :width 50))
          (n1-dup (make-mock-node :id 1 :kind :glyph :width 100)))
      (lua-push-userdata state n1 'mock-node-mt)
      (lua-set-global state "n1")
      (lua-push-userdata state n2 'mock-node-mt)
      (lua-set-global state "n2")
      (lua-push-userdata state n1-dup 'mock-node-mt)
      (lua-set-global state "n1dup")
      (is string= "glyph" (lua-eval state "return n1:kind()" :strings :utf-8))
      (is = 100 (lua-eval state "return n1:width()"))
      (is string= "node<GLYPH:1>" (lua-eval state "return tostring(n1)" :strings :utf-8))
      (is = 150 (lua-eval state "return n1 + n2"))
      (is = 100 (lua-eval state "return #n1"))
      (is eq t (lua-eval state "return n1 == n1dup"))
      (is eq :false (lua-eval state "return n1 == n2"))
      (lua-eval state "n1:set_width(250)")
      (is = 250 (mock-node-width n1))
      ;; Manual __gc invalidates handle immediately; double-GC does not double-finalize.
      (lua-eval state "getmetatable(n2).__gc(n2)")
      (is equal '(2) *unit-finalized*)
      (lua-get-global state "n2")
      (false (lua-userdata-valid-p state -1 'mock-node-mt))
      (fail (lua-check-userdata state -1 'mock-node-mt) lua-argument-error)
      (lua-pop state 1)
      (lua-eval state "n1 = nil; n2 = nil; n1dup = nil")
      (lua-collect-garbage state)
      (lua-collect-garbage state)
      (is = 3 (length *unit-finalized*))
      (is = 1 (count 2 *unit-finalized*)))))

(define-test test-declarative-lua-library
  :parent lisptex-lua-suite
  (clrhash *mock-counts*)
  (setf *mock-hsize* 655360)
  (with-lua-state (state)
    (install-lua-library state 'mock-tex-lib)
    (is = 0 (lua-get-top state))
    ;; Global table and require('mocktex') return the same table.
    (is eq t (lua-eval state "return mocktex == require('mocktex')"))
    (is = 115 (lua-eval state "return mocktex.version"))
    (is string= "lisptex" (lua-eval state "return mocktex.engine" :strings :utf-8))
    (is = 655360 (lua-eval state "return mocktex.sp(10)"))
    (is = 17 (lua-eval state "return mocktex.add(8, 9)"))
    (is = 15 (lua-eval state "return mocktex.sum_all(1, 2, 3, 4, 5)"))
    ;; Library-level __index / __newindex metamethods.
    (is = 655360 (lua-eval state "return mocktex.hsize"))
    (lua-eval state "mocktex.hsize = 1000000")
    (is = 1000000 *mock-hsize*)
    (fail (lua-eval state "mocktex.bogus = 1") lua-runtime-error)
    ;; Subtable virtual array (like tex.count[0]).
    (is = 0 (lua-eval state "return mocktex.count[0]"))
    (lua-eval state "mocktex.count[0] = 42; mocktex.count[1] = mocktex.count[0] + 8")
    (is = 42 (gethash 0 *mock-counts*))
    (is = 50 (lua-eval state "return mocktex.count[1]"))
    ;; Associated metatable auto-installed by library and :state-function.
    (is = 42 (lua-eval state "return mocktex.state_open(41)"))
    (is = 321 (lua-eval state "local n = mocktex.make_node(9, 321); return n:width()"))))

(define-test test-registry-references-and-cycles
  :parent lisptex-lua-suite
  (with-lua-state (state)
    ;; Registry ref pins function across GC and can be invoked via lua-call-ref.
    (lua-eval state "local f = function(a, b) return a * b, a + b end; _tmp = f")
    (lua-get-global state "_tmp")
    (let ((ref (lua-ref state)))
      (lua-eval state "_tmp = nil")
      (lua-collect-garbage state)
      (true (lua-ref-valid-p ref))
      (multiple-value-bind (prod sum)
          (lua-call-ref state ref 6 7)
        (is = 42 prod)
        (is = 13 sum))
      (lua-unref state ref)
      (false (lua-ref-valid-p ref))
      ;; Idempotent unref; pushing released ref fails cleanly.
      (lua-unref state ref)
      (fail (lua-push-ref state ref) lua-argument-error))
    ;; Nil reference.
    (lua-push-nil state)
    (with-lua-ref (nil-ref state)
      (true (lua-ref-valid-p nil-ref))
      (is = +lua-refnil+ (lua-ref-id nil-ref))
      (lua-push-ref state nil-ref)
      (true (lua-nil-p state -1))
      (lua-pop state 1))
    ;; Cyclic Lua table converts cleanly without infinite recursion.
    (let ((ht (lua-eval state "local t = { a = 1 }; t.self = t; return t")))
      (true (hash-table-p ht))
      (is = 1 (gethash "a" ht))
      (is eq ht (gethash "self" ht)))
    ;; Cyclic Lisp hash-table pushes cleanly without infinite recursion.
    (let ((ht (make-hash-table :test #'equal)))
      (setf (gethash "name" ht) "cycle"
            (gethash "self" ht) ht)
      (lua-push-lisp state ht)
      (lua-set-global state "cyc")
      (is eq t (lua-eval state "return cyc.self == cyc and cyc.name == 'cycle'")))))

(define-test test-file-and-bytecode-loading
  :parent lisptex-lua-suite
  (with-lua-state (state)
    ;; Load and run compiled Lua bytecode via string.dump + lua-load-bytes.
    (let ((bytecode (lua-eval state "return string.dump(function(x, y) return x * 10 + y end)")))
      (true (typep bytecode '(simple-array (unsigned-byte 8) (*))))
      (lua-load-bytes state bytecode :chunk-name "=(bytecode)" :mode "b")
      (lua-push-integer state 4)
      (lua-push-integer state 2)
      (is = 1 (lua-pcall state 2 1))
      (is = 42 (lua-to-integer state -1))
      (lua-pop state 1))
    ;; Text-only mode rejects binary bytecode with syntax error and preserves stack depth.
    (let ((bytecode (lua-eval state "return string.dump(function() return 1 end)")))
      (fail (lua-load-bytes state bytecode :mode "t") lua-syntax-error)
      (is = 0 (lua-get-top state)))
    ;; Real file execution via lua-do-file.
    (uiop:with-temporary-file (:stream s :pathname path :type "lua")
      (write-string "local a, b = ...; return a + b, 'from-file'" s)
      (finish-output s)
      (multiple-value-bind (sum tag)
          (lua-do-file state path :args '(19 23) :strings :utf-8)
        (is = 42 sum)
        (is string= "from-file" tag)))))

(define-test test-cross-state-and-edge-cases
  :parent lisptex-lua-suite
  (with-lua-state (s1)
    (with-lua-state (s2)
      (lua-push-integer s1 123)
      (let ((ref1 (lua-ref s1)))
        (fail (lua-push-ref s2 ref1) lua-argument-error)
        (fail (lua-unref s2 ref1) lua-argument-error)
        (lua-unref s1 ref1)))
    ;; Non-numeric lua-to-integer / lua-to-number return (values 0 nil) / (values 0.0d0 nil).
    (lua-push-string s1 "not-a-number")
    (multiple-value-bind (iv ok) (lua-to-integer s1 -1)
      (is = 0 iv)
      (false ok))
    (multiple-value-bind (nv ok) (lua-to-number s1 -1)
      (is = 0.0d0 nv)
      (false ok))
    (lua-pop s1 1)
    ;; Raising a non-string error object via lua-raise preserves the object in Lua pcall.
    (lua-register-function
     s1 "raise_table"
     (lua-wrap-lisp-function
      (lambda ()
        (let ((ht (make-hash-table :test #'equal)))
          (setf (gethash "code" ht) 404)
          (lua-raise ht)))))
    (multiple-value-bind (ok code)
        (lua-eval s1 "local ok, err = pcall(raise_table); return ok, err.code")
      (is eq :false ok)
      (is = 404 code))
    ;; Refusing to override __gc directly on managed userdata.
    (fail (lua-register-metatable s1 "bad.mt"
                                  :metamethods (list (cons "__gc" (lambda (st) (declare (ignore st)) 0))))
          lua-argument-error)
    ;; Unregistered userdata metatable signals lua-argument-error.
    (fail (lua-push-userdata s1 (list 1) "does.not.exist") lua-argument-error)
    ;; with-lua-stack-guard catches stack imbalance and restores depth.
    (fail (with-lua-stack-guard (s1 0)
            (lua-push-integer s1 1))
          lua-runtime-error)
    (is = 0 (lua-get-top s1))
    ;; Programmatic lua-register-library with :global nil :package-loaded t.
    (lua-register-library s1 "privlib"
                          :global nil
                          :package-loaded t
                          :constants (list (cons "k" 99))
                          :functions (list (cons "inc" (lua-wrap-lisp-function #'1+))))
    (is eq nil (lua-eval s1 "return privlib"))
    (is = 100 (lua-eval s1 "local p = require('privlib'); return p.inc(p.k)"))))

(define-test test-float-exceptions
  :parent lisptex-lua-suite
  (with-lua-state (state)
    (multiple-value-bind (infinite undefined folded)
        (lua-eval state "local z = 0.0; return 1 / z == math.huge, z / z ~= z / z, 1e400 == math.huge")
      (is eq t infinite)
      (is eq t undefined)
      (is eq t folded))
    (lua-register-function
     state "divide" (lua-wrap-lisp-function (lambda (a b) (/ a b))))
    (is eq :false (lua-eval state "return (pcall(divide, 1.0, 0.0))"))
    (is eq t (lua-eval state "return pcall(divide, 1.0, 0.0) == false and 1 / 0 == math.huge"))
    (fail (/ 1d0 (lua-eval state "return 0.0")) division-by-zero)))

(define-test test-heavy-gc-stress
  :parent lisptex-lua-suite
  (let ((finalized 0)
        (live-at-close 0))
    (with-lua-state (state)
      (lua-register-metatable
       state "stress.item"
       :finalizer (lambda (item)
                    (declare (ignore item))
                    (incf finalized)))
      (let ((baseline (lua-handle-count state)))
        ;; Allocate 5,000 userdata in 5 waves of 1,000 (forcing table growth & free-list reuse).
        (dotimes (wave 5)
          (lua-eval state "batch = {}")
          (lua-get-global state "batch")
          (dotimes (i 1000)
            (lua-push-userdata state (cons wave i) "stress.item")
            (lua-raw-set-i state -2 (1+ i)))
          (lua-pop state 1)
          (is = (+ baseline 1000) (lua-handle-count state))
          ;; Also push 400 ephemeral Lisp closures per wave.
          (lua-eval state "fns = {}")
          (lua-get-global state "fns")
          (dotimes (j 400)
            (let ((k j))
              (lua-push-lisp-function state (lambda (x) (+ x k))))
            (lua-raw-set-i state -2 (1+ j)))
          (lua-pop state 1)
          (is = 400 (lua-eval state "return fns[400](1)"))
          (is = 1 (lua-eval state "return fns[1](1)"))
          (lua-eval state "batch = nil; fns = nil")
          (lua-collect-garbage state)
          (lua-collect-garbage state)
          (is = baseline (lua-handle-count state)))
        (is = 5000 finalized)
        ;; Leave 250 userdata live when closing state; lua_close must finalize all of them.
        (lua-eval state "remaining = {}")
        (lua-get-global state "remaining")
        (dotimes (i 250)
          (lua-push-userdata state i "stress.item")
          (lua-raw-set-i state -2 (1+ i)))
        (lua-pop state 1)
        (setf live-at-close (- (lua-handle-count state) baseline))))
    (is = 250 live-at-close)
    (is = 5250 finalized)))


(define-test library-functions-stay-in-tracebacks
  :parent lisptex-lua-suite
  (with-lua-state (state)
    (lua-register-function state "boom" (lambda (state) (declare (ignore state)) (lua-raise "no")))
    (lua-register-function state "three" (lambda (state)
                                           (dolist (value '(1 nil 3) 3) (lua-push-lisp state value))))
    (let ((traceback (lua-eval state "local _, text = xpcall(load('local r = boom()', '=chunk'),
                                                             debug.traceback)
return text" :strings :utf-8)))
      (is = 0 (search (format nil "chunk:1: no~%") traceback))
      (true (search "in function 'boom'" traceback)))
    (is = 3 (lua-eval state "return select('#', three())"))))

(define-test tail-calls-of-library-functions
  :parent lisptex-lua-suite
  (with-lua-state (state)
    (lua-register-function state "boom" (lambda (state) (declare (ignore state)) (lua-raise "no")))
    (lua-register-function state "raise_table"
                           (lambda (state) (declare (ignore state)) (lua-raise '(1 2))))
    (lua-eval state "function message(source)
  local _, e = pcall(load(source, '=chunk')) return e end")
    (is string= "chunk:2: no"
        (lua-eval state "return message('local function f()\\n return boom() end\\nlocal x = f()')"
                  :strings :utf-8))
    (is string= "chunk:1: no" (lua-eval state "return message('return boom()')" :strings :utf-8))
    (is string= "no" (lua-eval state "local _, e = pcall(boom) return e" :strings :utf-8)
        "a C function has no position")
    (is string= "table" (lua-eval state "local _, e = pcall(raise_table) return type(e)"
                                  :strings :utf-8))))
