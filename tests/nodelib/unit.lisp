(in-package :lisptex.nodelib.tests)

(defun call-with-library (function options)
  (let* ((state (lua:make-lua-state)) (library (apply #'open-node-library state options)))
    (unwind-protect (funcall function library
                             (lambda (code) (lua:lua-eval state code :strings :latin-1)))
      (close-node-library library)
      (lua:close-lua-state state))))

(defmacro with-library ((library evaluate &rest options) &body body)
  `(call-with-library (lambda (,library ,evaluate)
                        (declare (ignorable ,library ,evaluate))
                        (flet ((,evaluate (code) (funcall ,evaluate code)))
                          ,@body))
                      (list ,@options)))

(defparameter *unwired-calls*
  '((:hpack "node.hpack(node.new(0))") (:vpack "node.direct.vpack(node.direct.new(0))")
    (:natural-sizes "node.dimensions(node.new(0))")
    (:natural-sizes "node.direct.rangedimensions(node.direct.new(0), 0)")
    (:ligaturing "node.ligaturing(node.new(29))") (:kerning "node.direct.kerning(node.direct.new(29))")
    (:hyphenating "node.hyphenating(node.new(29))")
    (:mlist-to-hlist "node.mlist_to_hlist(node.new('noad'), 'text', true)")
    (:family-font "node.family_font(1)") (:family-font "node.new('math_char').font")
    (:protrusion-skippable "node.protrusion_skippable(node.new(0))")
    (:interline-glue "node.prepend_prevdepth(node.new(0), 0)")
    (:make-extensible "node.make_extensible(1, 2, 3)") (:char-dimensions "node.new('glyph').width")
    (:get-box "node.direct.getbox(1)") (:set-box "node.direct.setbox(1, nil)")
    (:userdata-token "(function() node.new('mark').mark = { io.stdout } end)()")))

(define-test unwired-hooks-say-so
  :parent lisptex-nodelib-suite
  (with-library (library evaluate)
    (loop for (hook call) in *unwired-calls*
          for message = (evaluate (format nil "return select(2, pcall(function() return ~a end))"
                                          call))
          do (true (and (stringp message)
                        (search (format nil "hook ~(~a~) is not wired" hook) message))
                   "~a: ~a" call message))))

(define-test hooks-get-nodes-and-return-them
  :parent lisptex-nodelib-suite
  (let ((calls '()))
    (flet ((note (name) (lambda (&rest arguments)
                          (push (cons name (length arguments)) calls)
                          (second arguments))))
      (with-library (library evaluate
                     :hooks (list :ligaturing (note :ligaturing) :kerning (note :kerning)
                                  :hyphenating (note :hyphenating)
                                  :mlist-to-hlist (lambda (list penalties style)
                                                    (push (list penalties style) calls)
                                                    (nodes:node-next list))
                                  :protrusion-skippable #'nodes:kern-p))
        (is equal "true true true"
            (evaluate "local a, b, p = node.new('glyph'), node.new('glyph'), node.new('kern')
                       a.next, b.prev, p.next, a.prev = b, a, a, p
                       local h, t, ok = node.ligaturing(a, b)
                       return tostring(h == a and a.prev == p and p.next == a) .. ' ' ..
                              tostring(t == b) .. ' ' .. tostring(ok)"))
        (is equal "true nil true"
            (evaluate "local d = node.direct local a = d.new('glyph') local h, t, ok = d.kerning(a)
                       return tostring(h == a) .. ' ' .. tostring(t) .. ' ' .. tostring(ok)"))
        (is equal "true true"
            (evaluate "local a, b = node.new('glyph'), node.new('glyph') a.next = b
                       local h, t = node.hyphenating(a)
                       return tostring(h == a) .. ' ' .. tostring(t == b)"))
        (is equal "true"
            (evaluate "local a, b = node.new('noad'), node.new('noad') a.next, b.prev = b, a
                       local h = node.mlist_to_hlist(a, 'script', 1)
                       return tostring(h == b and b.prev == nil)"))
        (is equal "true false"
            (evaluate "return tostring(node.protrusion_skippable(node.new('kern'))) .. ' ' ..
                              tostring(node.direct.protrusion_skippable(node.direct.new(0)))"))
        (is equal '((t 4) (:hyphenating . 2) (:kerning . 2) (:ligaturing . 2)) calls)))))

(define-test numbers-stay-unique
  :parent lisptex-nodelib-suite
  (with-library (library evaluate)
    (let ((live '()) (random (sb-ext:seed-random-state 5)))
      (dotimes (round 50)
        (dotimes (i 400) (push (nodes:new-node nodes:+kern+) live))
        (let ((numbers (mapcar (lambda (node) (node-number library node)) live)))
          (true (= (length live) (length (remove-duplicates numbers))))
          (true (every (lambda (node number) (eq node (numbered-node library number))) live numbers))
          (true (< (reduce #'max numbers) 5000))
          (true (< (hash-table-count (lisptex.nodelib::numbers-by-node
                                      (lisptex.nodelib::library-numbers library)))
                   5000)))
        (setf live (remove-if (lambda (node)
                                (and (< (random 10 random) 6) (progn (nodes:flush-node node) t)))
                              live))))))

(define-test static-nodes-keep-their-number
  :parent lisptex-nodelib-suite
  (with-library (library evaluate)
    (let ((head (nodes:new-node nodes:+temp+)))
      (register-static-node library head 62)
      (is = 62 (node-number library head))
      (is eq head (numbered-node library 62))
      (is equal "temp" (evaluate "return node.type(node.direct.getid(62))")))))

(define-test lua-data-lives-as-long-as-its-node
  :parent lisptex-nodelib-suite
  (with-library (library evaluate :ini-version-p nil)
    (is equal "function function nil"
        (evaluate "local weak = setmetatable({}, { __mode = 'v' })
                   local n = node.new('whatsit', 'late_lua')
                   weak.f = function() return weak end
                   n.data = weak.f
                   local copy = node.copy(n)
                   collectgarbage() collectgarbage()
                   local out = type(weak.f)
                   node.flush_node(n)
                   collectgarbage() collectgarbage()
                   out = out .. ' ' .. type(weak.f)
                   node.flush_node(copy)
                   collectgarbage() collectgarbage()
                   return out .. ' ' .. type(weak.f)"))))

(define-test current-attributes-cannot-be-assigned
  :parent lisptex-nodelib-suite
  (let ((warnings '()))
    (with-library (library evaluate
                   :hooks (list :warning (lambda (&rest arguments) (push arguments warnings))))
      (evaluate "node.current_attr(node.new(0))"))
    (is equal '(("node lib" "assignment via node.current_attr(<list>) is not supported (yet)"))
        warnings)))

(define-test freeing-twice-names-the-node
  :parent lisptex-nodelib-suite
  (with-library (library evaluate :first-number 500)
    (is equal "nodes: attempt to double-free kern node 500, ignored"
        (evaluate "local a, b = node.new('kern'), node.new('kern') a.next, b.prev = b, a
                   node.flush_node(a)
                   return select(2, pcall(node.flush_node, a))"))))
