(in-package #:lisptex.lua.tests)

(define-test lisptex-lua-suite)

(defun lua-value-equal-p (a b)
  (cond
    ((and (null a) (null b)) t)
    ((and (eq a t) (eq b t)) t)
    ((and (eq a :false) (eq b :false)) t)
    ((and (integerp a) (integerp b)) (= a b))
    ((and (typep a 'double-float) (typep b 'double-float)) (= a b))
    ((and (typep a 'lua-string-designator) (typep b 'lua-string-designator))
     (lua-key-equal a b))
    ((and (hash-table-p a) (hash-table-p b))
     (and (= (hash-table-count a) (hash-table-count b))
          (block check
            (maphash (lambda (k v)
                       (multiple-value-bind (bv found) (gethash k b)
                         (unless (and found (lua-value-equal-p v bv))
                           (return-from check nil))))
                     a)
            t)))
    (t nil)))

(defun run-error-action (state action)
  (ecase (first action)
    (:ok
     (lua-eval state (format nil "return ~D" (second action))))
    (:lua-error
     (lua-eval state "local m = ...; error(m)" :chunk-name "=(err)" :args (list (second action))))
    (:lua-error-obj
     (lua-eval state "local n = ...; error({code = n})" :chunk-name "=(errobj)" :args (list (second action))))
    (:lisp-error
     (lua-call-global state "trigger_lisp_error" (second action)))
    (:lisp-raise-error
     (lua-call-global state "trigger_lisp_raise" (second action)))
    (:lisp-throw
     (lua-call-global state "trigger_lisp_throw" (second action)))
    (:syntax-error
     (lua-eval state "function broken( ) return 1 +"))
    (:pcall-catch
     (let ((child (second action)))
       (lua-register-function
        state "_pcall_child"
        (lua-wrap-lisp-function
         (lambda ()
           (run-error-action state child))))
       (lua-eval state "local ok, res = pcall(_pcall_child); return ok, res")))
    (:nested-call
     (let ((child (second action)))
       (lua-register-function
        state "_nested_child"
        (lua-wrap-lisp-function
         (lambda ()
           (run-error-action state child))))
       (lua-eval state "return _nested_child()")))
    (:metamethod-error
     (let ((child (second action)))
       (lua-register-metatable
        state "test.err_mm"
        :metamethods (list (cons "__index"
                                 (lua-wrap-lisp-function
                                  (lambda (ud key)
                                    (declare (ignore ud key))
                                    (run-error-action state child))))))
       (lua-push-userdata state (list :err-probe) "test.err_mm")
       (lua-set-global state "_err_ud")
       (lua-eval state "return _err_ud.probe")))
    (:seq
     (run-error-action state (second action))
     (run-error-action state (third action)))))

(defstruct gc-box
  (id 0 :type fixnum)
  (payload 0 :type fixnum)
  (finalized-count 0 :type fixnum))

(define-test prop-lisp-value-roundtrip
  :parent lisptex-lua-suite
  (let ((check-it:*size* 1000)
        (check-it:*num-trials* 150)
        (check-it:*list-size* 6))
    (with-lua-state (state)
      (lua-eval state "function id(x) return x end")
      (lua-register-function
       state "lisp_echo"
       (lua-wrap-lisp-function (lambda (x) x)))
      (lua-eval state "function bounce(x) return lisp_echo(x) end")
      (true
       (check-it:check-it
        (gen-lisp-value 2)
        (lambda (val)
          (let ((top-before (lua-get-top state)))
            (lua-push-lisp state val)
            (let ((direct (lua-to-lisp state -1)))
              (lua-pop state 1)
              (and (= (lua-get-top state) top-before)
                   (lua-value-equal-p val direct)
                   (let ((via-lua (lua-call-global state "id" val)))
                     (and (= (lua-get-top state) top-before)
                          (lua-value-equal-p val via-lua)))
                   (let ((via-cb (lua-call-global state "bounce" val)))
                     (and (= (lua-get-top state) top-before)
                          (lua-value-equal-p val via-cb)))))))
        :shrink-failures t)))))

(defun every-string-route-exact-p (state bytes)
  "BYTES survives each path by which a string can cross the boundary in either direction."
  (flet ((same (value) (and (typep value 'octets) (equalp bytes value))))
    (let ((top (lua-get-top state)))
      (and (progn (lua-push-bytes state bytes)
                  (prog1 (and (= (lua-raw-len state -1) (length bytes))
                              (same (lua-to-bytes state -1))
                              (same (lua-to-lisp state -1))
                              (equalp bytes (map 'vector #'char-code
                                                 (lua-to-string state -1 :encoding :latin-1))))
                    (lua-pop state 1)))
           (progn (lua-push-string state (map 'string #'code-char bytes) :encoding :latin-1)
                  (prog1 (same (lua-to-bytes state -1)) (lua-pop state 1)))
           (same (lua-call-global state "bounce" bytes))
           (same (gethash bytes (lua-eval state "local s = ...; return { [s] = s }"
                                          :args (list bytes))))
           (progn (lua-push-bytes state bytes)
                  (lua-set-global state bytes)
                  (lua-get-global state bytes)
                  (prog1 (same (lua-to-lisp state -1))
                    (lua-pop state 1)
                    (lua-push-nil state)
                    (lua-set-global state bytes)))
           (multiple-value-bind (ok object) (lua-eval state "return pcall(raise, ...)" :args (list bytes))
             (and (eq ok :false) (same object)))
           (handler-case (progn (lua-eval state "error(..., 0)" :args (list bytes)) nil)
             (lua-runtime-error (condition) (same (lua-condition-error-object condition))))
           (multiple-value-bind (ok object)
               (lua-eval state "return pcall(rethrow, ...)" :args (list bytes))
             (and (eq ok :false) (same object)))
           (= top (lua-get-top state))))))

(define-test prop-bytes-roundtrip
  :parent lisptex-lua-suite
  (let ((check-it:*size* 1000)
        (check-it:*num-trials* 300)
        (check-it:*list-size* 32))
    (with-lua-state (state)
      (lua-register-function state "echo" (lua-wrap-lisp-function #'identity))
      (lua-register-function state "raise" (lua-wrap-lisp-function #'lua-raise))
      (lua-register-function
       state "rethrow"
       (lua-wrap-lisp-function (lambda (s) (lua-eval state "error(..., 0)" :args (list s)))))
      (lua-eval state "function bounce(x) return (echo(x)) end")
      (true
       (check-it:check-it
        (gen-byte-vector 32)
        (lambda (bytes) (every-string-route-exact-p state bytes))
        :shrink-failures t))
      (true (every-string-route-exact-p
             state (coerce (loop for i below 256 collect i) 'octets))))))

(define-test prop-utf8-decoding-is-strict
  :parent lisptex-lua-suite
  (let ((check-it:*size* 1000)
        (check-it:*num-trials* 300))
    (with-lua-state (state)
      (true
       (check-it:check-it
        (gen-byte-vector 6)
        (lambda (bytes)
          (lua-push-bytes state bytes)
          (let ((text (handler-case (lua-to-string state -1)
                        (lua-argument-error () nil))))
            (lua-pop state 1)
            (or (null text) (equalp bytes (lua-octets text)))))
        :shrink-failures t)))))

(define-test prop-error-injection-stack-depth
  :parent lisptex-lua-suite
  (let ((check-it:*size* 1000)
        (check-it:*num-trials* 150)
        (check-it:*list-size* 6))
    (with-lua-state (state)
      (lua-register-function
       state "trigger_lisp_error"
       (lua-wrap-lisp-function
        (lambda (msg)
          (error "Lisp boom: ~A" msg))))
      (lua-register-function
       state "trigger_lisp_raise"
       (lua-wrap-lisp-function
        (lambda (msg)
          (lua-error "Lua raise: ~A" msg))))
      (lua-register-function
       state "trigger_lisp_throw"
       (lua-wrap-lisp-function
        (lambda (tag)
          (throw (intern (format nil "TAG-~D" tag) :keyword) :escaped))))
      (true
       (check-it:check-it
        (check-it:generator
         (check-it:tuple (integer 0 5) (gen-error-action 3)))
        (lambda (pair)
          (destructuring-bind (sentinel-count action) pair
            (lua-set-top state 0)
            (dotimes (i sentinel-count)
              (lua-push-integer state (+ 1000 i)))
            (let ((err-ok t))
              (handler-case
                  (run-error-action state action)
                (lua-condition (c)
                  (setf err-ok (and (stringp (lua-condition-message c))
                                    (or (typep c 'lua-syntax-error)
                                        (stringp (lua-condition-traceback c)))))))
              (let ((depth-ok (= (lua-get-top state) sentinel-count))
                    (sentinels-ok
                      (loop for i below sentinel-count
                            always (eql (lua-to-integer state (1+ i))
                                        (+ 1000 i)))))
                (lua-set-top state 0)
                (and err-ok
                     depth-ok
                     sentinels-ok
                     (eql 3 (lua-eval state "return 1 + 2")))))))
        :shrink-failures t)))))

(define-test prop-gc-stress
  :parent lisptex-lua-suite
  (let ((check-it:*size* 1000)
        (check-it:*num-trials* 60)
        (check-it:*list-size* 35))
    (true
     (check-it:check-it
      (gen-gc-workload 35)
      (lambda (ops)
        (let ((allocated-boxes nil)
              (held-refs nil)
              (ok t))
          (with-lua-state (state)
            (lua-eval state "slots = {}")
            (lua-register-metatable
             state "test.gc_box"
             :finalizer (lambda (box)
                          (incf (gc-box-finalized-count box)))
             :methods (list (cons "payload"
                                  (lua-wrap-lisp-function
                                   (lambda (box) (gc-box-payload box))))))
            (let ((baseline-handles (lua-handle-count state))
                  (next-id 0))
              (dolist (op ops)
                (ecase (first op)
                  (:alloc-ud
                   (let* ((slot (second op))
                          (payload (third op))
                          (box (make-gc-box :id (incf next-id) :payload payload)))
                     (push box allocated-boxes)
                     (lua-get-global state "slots")
                     (lua-push-userdata state box "test.gc_box")
                     (lua-raw-set-i state -2 (1+ slot))
                     (lua-pop state 1)))
                  (:drop-ud
                   (let ((slot (second op)))
                     (lua-get-global state "slots")
                     (lua-push-nil state)
                     (lua-raw-set-i state -2 (1+ slot))
                     (lua-pop state 1)))
                  (:read-ud
                   (let ((slot (second op)))
                     (lua-get-global state "slots")
                     (lua-raw-get-i state -1 (1+ slot))
                     (when (lua-userdata-p state -1)
                       (multiple-value-bind (obj valid)
                           (lua-test-userdata state -1 "test.gc_box")
                         (when valid
                           (unless (gc-box-p obj)
                             (setf ok nil)))))
                     (lua-pop state 2)))
                  (:alloc-closure
                   (let ((slot (second op))
                         (k (third op)))
                     (lua-get-global state "slots")
                     (lua-push-lisp-function state (lambda (x) (+ x k)))
                     (lua-raw-set-i state -2 (+ 100 slot))
                     (lua-pop state 1)
                     (let ((res (lua-eval state
                                          (format nil "return slots[~D](10)" (+ 100 slot)))))
                       (unless (eql res (+ 10 k))
                         (setf ok nil)))))
                  (:alloc-ref
                   (lua-push-integer state (second op))
                   (push (lua-ref state) held-refs))
                  (:unref
                   (when held-refs
                     (lua-unref state (pop held-refs))))
                  (:manual-gc
                   (let ((slot (second op)))
                     (lua-eval state
                               (format nil
                                       "local v = slots[~D]; if type(v) == 'userdata' then local mt = getmetatable(v); if mt and mt.__gc then mt.__gc(v) end end"
                                       (1+ slot)))))
                  (:collect
                   (lua-collect-garbage state))))
              (dolist (ref held-refs)
                (lua-unref state ref))
              (setf held-refs nil)
              (lua-eval state "slots = nil")
              (lua-collect-garbage state)
              (lua-collect-garbage state)
              (unless (and (= (lua-get-top state) 0)
                           (= (lua-handle-count state) baseline-handles))
                (setf ok nil))))
          (and ok
               (every (lambda (box)
                        (= (gc-box-finalized-count box) 1))
                      allocated-boxes))))
      :shrink-failures t))))
