(in-package :lisptex.nodelib.tests)

;;; Expressions that are evaluated on both sides, each reported with its results or its error

(defun expressions-agree-p (expressions)
  (let ((differing 0))
    (dolist (expression expressions (zerop differing))
      (unless (agrees (format nil "expression(~a)" (lua-quoted expression)))
        (incf differing)))))

(defun lua-quoted (text) (format nil "[==[~a]==]" text))

(defun type-table-expressions ()
  (append
   '("node.types()" "node.whatsits()")
   (loop for id from -2 to 52
         append (loop for control in '("node.type(~d)" "node.fields(~d)" "node.subtypes(~d)"
                                       "node.id(~d)" "node.values(~d)")
                      collect (format nil control id)))
   (loop for subtype from -1 to 35
         append (loop for control in '("node.fields(8, ~d)" "node.subtype(~d)")
                      collect (format nil control subtype)))
   (loop for name in (append (mapcar #'cdr (nodes:node-types))
                             '("marginkern" "zork" "" "dir" "direction" "pagestate" "pagestates"
                               "glue" "style" "pdf_literal" "pdf_action" "pdf_window" "color_stack"
                               "pagecontents" "noad" "math"))
         append (loop for control in '("node.type('~a')" "node.fields('~a')" "node.subtypes('~a')"
                                       "node.id('~a')" "node.values('~a')" "node.subtype('~a')")
                      collect (format nil control name)))
   (loop for (nil . name) in (nodes:node-whatsits)
         append (loop for control in '("node.fields('whatsit', '~a')" "node.subtype('~a')")
                      collect (format nil control name)))))

(define-test type-tables-are-luatex-s
  :parent lisptex-nodelib-suite
  (with-bench (true (expressions-agree-p (type-table-expressions)))))

(defparameter *argument-expressions*
  '("node.has_attribute(node.new(0), 1, 'x')" "node.has_attribute(node.new(0), 1, {})"
    "node.direct.has_attribute(node.direct.new(0), 1, 1.5)"
    "node.direct:has_attribute(node.direct.new(0), 1, 'x')"
    "pcall(node.has_attribute, node.new(0), 1, 'x')"
    "pcall(node.direct.has_attribute, node.direct.new(0), 1, 'x')"
    "pcall(node.unset_attribute, node.new(0), print)"
    "node.unset_attribute(node.new(0), 1, 2, 3)" "node.unset_attribute(node.new(0), node.new(0))"
    "node.set_attribute(node.new(0), 1)" "node.direct.set_attribute(node.direct.new(0), 1, 2, 3)"
    "node.direct.unset_attribute(node.direct.new(0), 1.7, 2.9)"
    "node.remove(node.new(0))" "node.remove(node.new(0), node.new(0))"
    "node.direct.remove(node.direct.new(0), node.direct.new(0))"
    "node.direct.remove(0)" "node.insert_before(node.new(0), node.new(0))"
    "node.insert_before(node.new(0), node.new(0), node.new(0))"
    "node.insert_after(node.new(0), nil)" "node.new()" "node.new(0, 1, 2)" "node.new('whatsit')"
    "node.new('whatsit', 'zork')" "node.new(8, 12)" "node.new({})" "node.direct.new(-1)"
    "node.getglue(node.new('kern'))" "node.is_zero_glue(node.new('kern'))"
    "node.setglue(node.new('kern'), 1)" "node.first_glyph()" "node.direct.first_glyph()"
    "(function() local d = node.direct local a, b = d.new('kern'), d.new('glyph', 1) d.setlink(a, b)
      return d.first_glyph(a, a), d.first_glyph(a, b) == b, d.first_glyph(a) == b end)()"
    "node.direct.setdir(node.direct.new(0), 'zork')" "node.direct.setdir(node.direct.new(0), 1)"
    "node.direct.setdirection(node.direct.new(0), 'TLT')"
    "node.direct.setdirection(node.direct.new(0), 9)"
    "node.direct.setdir(node.direct.new('dir'), 'TLT')"
    "node.setfield(node.new('glyph'), 'next', node.new('glue_spec'))"
    "node.setfield(node.new('glyph'), 'prev', node.new('glue_spec'))"
    "node.setfield(node.new('temp'), 'width', 1)" "node.setfield(node.new('glyph'), {}, 1)"
    "node.setfield(node.new('glyph'), 5)" "node.setfield(node.new(8, 6), 'zork', 1)"
    "node.setfield(node.new(8, 5), 'zork', 1)" "node.setfield(node.new(8, 15), 'zork', 1)"
    "node.getfield(node.new(8, 15), 'zork')" "node.has_field(node.new(8, 15), 'attr')"
    "node.setfield(node.new(8, 'pdf_literal'), 'zork', 1)"
    "node.setfield(nil, 'width', 1)" "node.getfield(nil, 'width')" "node.getfield(5, 'width')"
    "node.next(5)" "node.next()" "node.prev('x')" "node.tostring(node.new('nested_list')) ~= nil"
    "node.dimensions()" "node.rangedimensions(node.new(0))" "node.direct.dimensions()"
    "node.direct.rangedimensions(node.direct.new(0))" "node.dimensions(1, 2, 3)"
    "node.direct.dimensions(0, 'TRT')" "node.direct.dimensions(0, 'zork')"
    "node.direct.dimensions(1, 0, 0, 0, 'TRT')"
    "node.direct.getfield(node.direct.hpack(0, 100, 'exactly', 'TRT'), 'width')"
    "node.direct.getfield(node.direct.hpack(0, 100.5, 'additional', 2), 'dir')"
    "node.direct.hpack(0, 100, 'zork')" "node.direct.hpack(0, 100, true)"
    "node.direct.hpack(0, 100, 'cal_expand_ratio', 'zork')"
    "node.direct.vpack(0, 100, 'cal_expand_ratio')" "node.direct.vpack(0, 100, 'exactly', 'zork')"
    "node.direct.getfield(node.direct.vpack(0, 100, 'exactly', 'LTL'), 'height')"
    "node.direct.getfield(node.direct.vpack(0, 100, 1, 'zork'), 'dir')"
    "node.hpack(node.new(0), 0, 7)" "node.hpack(node.new(0), 0, 'exactly', 'zork')"
    "node.family_font('x')" "node.family_font()" "node.family_font(3)" "node.family_font(3, 256)"
    "node.family_font(1.5)" "node.mlist_to_hlist(node.new('noad'), 'text')"
    "node.make_extensible(1, 2)"
    "node.direct.getbox({})" "node.direct.getbox(-1)" "node.direct.getbox(70000)"
    "node.direct.getbox('zork')" "node.direct.getbox(12)" "node.direct.setbox(-1, nil)"
    "node.direct.setbox({}, nil)" "node.direct.setbox(12, node.direct.new('kern'))"
    "node.direct.setbox(12, node.direct.new(8, 1))" "node.direct.setbox(12, false)"
    "node.direct.setbox(12, true)"
    "(function() local d = node.direct local b = d.hpack(0, 5) d.setbox(12, b)
      local same = d.getbox(12) == b d.setbox('global', 12, nil) return same, d.getbox(12) end)()"
    "node.prepend_prevdepth(node.new('kern'), 5)"
    "node.direct.prepend_prevdepth(node.direct.new('hlist'), 5)"
    "(function() local n = node.new('hlist') n.height = 7 n.depth = 3
      local g, d = node.prepend_prevdepth(n, 5) return g.width, g.subtype, g.next == n, d end)()"
    "(function() local n = node.new('vlist') n.height = -70 n.depth = 3
      local g, d = node.prepend_prevdepth(n, 5) return g.width, g.subtype, n.prev == g, d end)()"
    "(function() local n = node.new('hlist') n.depth = 3
      local g, d = node.prepend_prevdepth(n, -65536000) return g == n, d end)()"
    "getmetatable(node.new(0)) == getmetatable(node.new('glue'))"
    "(function() local t = {} for k in pairs(getmetatable(node.new(0))) do t[#t + 1] = k end
      table.sort(t) return t end)()"
    "getmetatable(node.new(0)).__name" "package.loaded.node == node"
    "node.new(0) == node.new(0)" "node.new(0) == 5" "#node.new(0)" "node.new(0) < node.new(0)"
    "node.is_node(5)" "node.is_node(io.stdout)" "node.direct.is_node(5)" "node.direct.is_direct('x')"
    "node.direct.is_direct(5, 6)" "node.direct.todirect('x')" "node.direct.todirect(5, 'x')"
    "node.direct.tonode(0)" "node.direct.tonode(nil)" "node.direct.tostring(0)"
    "node.current_attr()" "node.direct.current_attr()"
    "node.direct.getid(0)" "node.direct.getid(nil)" "node.direct.getnext('')"
    "node.direct.getfield(0, 'id')" "node.direct.getfield(0, 'width')"
    "node.direct.is_char(nil)" "node.direct.is_glyph(0)" "node.direct.get_attribute(0, 1)"
    "node.direct.length(0)" "node.direct.count(29, 0)" "node.direct.traverse(0)"
    "node.direct.traverse_id(29, 0)" "node.traverse(nil)" "node.traverse_id(29, nil)"
    "node.direct.tail(0)" "node.direct.slide(0)" "node.direct.getdisc(0)" "node.direct.setlink()"
    "node.direct.setlink(nil, false)" "node.direct.setsplit(1)" "node.direct.has_field(0, 'width')"))

(define-test argument-handling-is-luatex-s
  :parent lisptex-nodelib-suite
  (with-bench (true (expressions-agree-p *argument-expressions*))))

(defparameter *fatal-expressions*
  '("node.copy(3)" "node.tail('x')" "node.setglue({})" "node.traverse(5)" "node.length()"
    "node.flush_node({})" "node.insert_after(node.new(0), 5, node.new(0))"
    "node.setfield(node.new(0), 'head', 5)" "node.setfield(node.new(0), 'head', io.stdout)"
    "node.setfield(node.new('mark'), 'mark', {5})" "node.vpack(node.new('glyph'))"
    "node.hpack(node.new('margin_kern'), 0, 'subst_ex_font')"
    "(function() local n = node.new(0) node.flush_node(n) node.flush_node(n) end)()"
    "(function() local n = node.new('glyph') n.char = 65 node.flush_list(n) node.flush_list(n) end)()"
    "(function() local n = node.new('whatsit', 9) n.type = 5 node.copy(n) end)()"))

(define-test fatal-errors-are-luatex-s
  :parent lisptex-nodelib-suite
  (with-bench (true (expressions-agree-p *fatal-expressions*))))
