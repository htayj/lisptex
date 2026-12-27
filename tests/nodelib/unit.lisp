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
                                                    (nodes:node-next list))))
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

(define-test flush-list-double-free-inner-node-names-direct-number
  :parent lisptex-nodelib-suite
  (with-library (library evaluate :first-number 500)
    (is equal "nodes: attempt to double-free kern node 501, ignored"
        (evaluate "local a, b = node.new('kern'), node.new('kern') a.next, b.prev = b, a
                   node.flush_node(b)
                   return select(2, pcall(node.flush_list, a))"))))

(define-test freed-node-attributes-are-silent
  :parent lisptex-nodelib-suite
  (let ((warnings '()))
    (with-library (library evaluate
                   :hooks (list :warning (lambda (&rest arguments) (push arguments warnings))))
      (is equal "nil nil"
          (evaluate "local n = node.new('glyph')
                     local d = node.direct.todirect(n)
                     node.set_attribute(n, 1, 10)
                     node.flush_node(n)
                     node.set_attribute(n, 2, 20)
                     node.direct.set_attribute(d, 2, 20)
                     n[2] = 30
                     local r1 = node.unset_attribute(n, 1)
                     local r2 = node.direct.unset_attribute(d, 1)
                     return tostring(r1) .. ' ' .. tostring(r2)")))
    (is equal '() warnings)))

(define-test live-node-attribute-warnings-print-direct-number
  :parent lisptex-nodelib-suite
  (let ((warnings '()))
    (with-library (library evaluate :first-number 500
                   :hooks (list :warning (lambda (&rest arguments) (push arguments warnings))))
      (is equal "500 nil"
          (evaluate "local n = node.new('glyph')
                     local d = node.direct.todirect(n)
                     node.set_attribute(n, 1, 10)
                     local u = node.new('whatsit', 'user_defined')
                     u.type = string.byte('a')
                     u.value = n.attr
                     node.flush_node(u)
                     local r = node.unset_attribute(n, 1)
                     node.set_attribute(n, 2, 20)
                     return tostring(d) .. ' ' .. tostring(r)")))
    (is equal '(("nodes" "node 500 has an attribute list that is free already, case 2")
                ("nodes" "node 500 has an attribute list that is free already, case 1"))
        (nreverse warnings))))

(define-test copying-freed-node-warns-with-direct-number
  :parent lisptex-nodelib-suite
  (let ((warnings '()))
    (with-library (library evaluate :first-number 500
                   :hooks (list :warning (lambda (&rest arguments) (push arguments warnings))))
      (is equal "500 502"
          (evaluate "local g = node.new('glyph')
                     g.char = 97
                     local dg = node.direct.todirect(g)
                     node.flush_node(g)
                     local c1 = node.copy(g)
                     local k = node.new('kern')
                     local dk = node.direct.todirect(k)
                     node.flush_node(k)
                     local c2 = node.direct.copy(dk)
                     node.flush_node(c1)
                     node.direct.flush_node(c2)
                     return tostring(dg) .. ' ' .. tostring(dk)")))
    (is equal '(("nodes" "attempt to copy free glyph (a) node 500, ignored")
                ("nodes" "attempt to copy free kern node 502, ignored"))
        (nreverse warnings))))

(define-test usedlist-lists-live-numbered-nodes
  :parent lisptex-nodelib-suite
  (with-library (library evaluate)
    (is equal "nil 0"
        (evaluate "return tostring(node.usedlist()) .. ' ' .. tostring(node.direct.usedlist())"))
    (is equal "glyph=1,kern=2 | glyph=1,kern=2 | glyph=1,kern=1"
        (evaluate "local function tally(h, direct_mode)
                     local c, keys = {}, {}
                     if direct_mode then
                       local d = node.direct
                       for n in d.traverse(h) do
                         local name = node.type(d.getid(n))
                         c[name] = (c[name] or 0) + 1
                       end
                       d.flush_list(h)
                     else
                       for n in node.traverse(h) do
                         local name = node.type(n.id)
                         c[name] = (c[name] or 0) + 1
                       end
                       node.flush_list(h)
                     end
                     for k in pairs(c) do keys[#keys + 1] = k end
                     table.sort(keys)
                     local out = {}
                     for _, k in ipairs(keys) do out[#out + 1] = k .. '=' .. c[k] end
                     return table.concat(out, ',')
                   end
                   local k1, k2, g = node.new('kern'), node.new('kern'), node.new('glyph')
                   local a = tally(node.usedlist(), false)
                   local b = tally(node.direct.usedlist(), true)
                   node.flush_node(k1)
                   local c = tally(node.usedlist(), false)
                   node.flush_node(k2)
                   node.flush_node(g)
                   return a .. ' | ' .. b .. ' | ' .. c"))))

(define-test remove-and-insert-ignore-freed-prev
  :parent lisptex-nodelib-suite
  (with-library (library evaluate)
    (is equal "true true true true"
        (evaluate "local d = node.direct
                   local a, f, k, b = d.new('glyph'), d.new('adjust'), d.new('kern'), d.new('glyph')
                   d.setlink(a, f, k, b)
                   d.setnext(a, k)
                   d.flush_node(f)
                   local h, nxt = d.remove(a, k)
                   local ok1 = (h == a and nxt == b and d.getnext(a) == b and d.getprev(b) == a)
                   d.flush_node(k)
                   local f2, m = d.new('adjust'), d.new('kern')
                   d.setlink(a, f2, b)
                   d.setnext(a, b)
                   d.flush_node(f2)
                   h = d.insert_before(a, b, m)
                   local ok2 = (h == a and d.getnext(a) == m and d.getnext(m) == b and d.getprev(b) == m)
                   local f3, c = d.new('adjust'), d.new('kern')
                   d.setlink(f3, c, nil)
                   d.flush_node(f3)
                   local h3, n3 = d.remove(c, c)
                   local ok3 = (h3 == nil and n3 == nil and d.getnext(f3) == nil)
                   d.flush_node(c)
                   d.flush_list(h)
                   local a2, f4, k2, b2 = node.new('glyph'), node.new('adjust'), node.new('kern'), node.new('glyph')
                   a2.next, f4.prev, f4.next, k2.prev, k2.next, b2.prev = f4, a2, k2, f4, b2, k2
                   a2.next = k2
                   node.flush_node(f4)
                   local nh, nn = node.remove(a2, k2)
                   local ok4 = (nh == a2 and nn == b2 and a2.next == b2 and b2.prev == a2)
                   node.flush_node(k2)
                   node.flush_list(nh)
                   return tostring(ok1) .. ' ' .. tostring(ok2) .. ' ' .. tostring(ok3) .. ' ' .. tostring(ok4)"))))
