(in-package :lisptex.shape.tests)

;;; Both engines write the list after every pass in the same way. A node is
;;;   type:subtype[links](fields)<attributes>
;;; where the links tell whether its prev field is right and, for a list in a discretionary,
;;; where the tail field points. LuaTeX clears the prev field of the first node of such a list
;;; when Lua looks at it, and the passes notice. So we do the same, and some cases only show the
;;; final list.

(defparameter *dump-limit* 400)

(define-condition freed-node-in-list (error) ()
  (:documentation "The passes freed a node that is still in the list. What LuaTeX shows then
depends on its allocator."))

(defun dump-fields (node stream)
  (typecase node
    (glyph
     (format stream "~d,~d,~d,~d,~d,~d,~d,~d,~d,~d"
             (glyph-char node) (glyph-font node) (glyph-language node) (glyph-left-min node)
             (glyph-right-min node) (glyph-uc-hyph node) (glyph-x-offset node)
             (glyph-y-offset node) (glyph-expansion node) (glyph-data node))
     (when (glyph-components node)
       (dump-list (glyph-components node) nil nil stream)))
    (disc
     (format stream "~d" (disc-penalty node))
     (dolist (head (list (disc-pre-head node) (disc-post-head node) (disc-replace-head node)))
       (when (node-next head) (setf (node-prev (node-next head)) nil))
       (dump-list (node-next head) :any (nesting-tail head) stream)))
    (kern (format stream "~d,~d" (kern-width node) (kern-expansion node)))
    (penalty (format stream "~d" (penalty-amount node)))
    (boundary (format stream "~d" (boundary-value node)))))

(defun dump-list (head before tail stream)
  (write-string "{" stream)
  (loop with count = 0
        for previous = before then node
        for node = head then (node-next node)
        while node
        do (when (node-freed node) (error 'freed-node-in-list))
           (when (> (incf count) *dump-limit*)
             (write-string "..." stream)
             (return))
           (format stream "~a:~d" (node-type-name (node-id node)) (node-subtype node))
           (unless (or (eq previous :any) (eq (node-prev node) previous))
             (write-string (if (node-prev node) "!" "?") stream))
           (when (eq node tail) (write-string "$" stream))
           (write-string "(" stream)
           (dump-fields node stream)
           (write-string ")" stream)
           (format stream "~:[~;<~:*~{~d=~d~^,~}>~]"
                   (loop for (number . value) in (attribute-pairs (node-attr node))
                         append (list number value)))
           (write-string " " stream))
  (write-string "}" stream))

(defparameter *driver* "
local direct = node.direct
local todirect, getnext, getprev, getfield = direct.todirect, direct.getnext, direct.getprev, direct.getfield
local types = node.types()
local out = io.open('out.txt', 'wb')
local parts
local function put(...) for _, s in ipairs { ... } do parts[#parts + 1] = tostring(s) end end
local dump
local function dump_fields(n, kind)
  if kind == 'glyph' then
    put(getfield(n, 'char'), ',', getfield(n, 'font'), ',', getfield(n, 'lang'), ',',
        getfield(n, 'left'), ',', getfield(n, 'right'), ',', getfield(n, 'uchyph'), ',',
        getfield(n, 'xoffset'), ',', getfield(n, 'yoffset'), ',',
        getfield(n, 'expansion_factor'), ',', getfield(n, 'data'))
    local components = getfield(n, 'components')
    if components then dump(components, nil) end
  elseif kind == 'disc' then
    put(getfield(n, 'penalty'))
    local pre, post, replace, pretail, posttail, replacetail = direct.getdisc(n, true)
    dump(pre, 'any', pretail)
    dump(post, 'any', posttail)
    dump(replace, 'any', replacetail)
  elseif kind == 'kern' then
    put(getfield(n, 'kern'), ',', getfield(n, 'expansion_factor'))
  elseif kind == 'penalty' then
    put(getfield(n, 'penalty'))
  elseif kind == 'boundary' then
    put(getfield(n, 'value'))
  end
end
function dump(n, before, tail)
  put('{')
  local count = 0
  while n do
    count = count + 1
    if count > LIMIT then put('...') break end
    local kind = types[direct.getid(n)]
    put(kind, ':', direct.getsubtype(n))
    local prev = getprev(n)
    if before ~= 'any' and prev ~= before then put(prev and '!' or '?') end
    if n == tail then put('$') end
    put('(')
    dump_fields(n, kind)
    put(')')
    local a = getfield(n, 'attr')
    a = a and getnext(a)
    if a then
      put('<')
      local first = true
      while a do
        put(first and '' or ',', getfield(a, 'number'), '=', getfield(a, 'value'))
        first = false
        a = getnext(a)
      end
      put('>')
    end
    put(' ')
    before, n = n, getnext(n)
  end
  put('}')
end
local function link(nodes)
  for i = 2, #nodes do nodes[i - 1].next = nodes[i] nodes[i].prev = nodes[i - 1] end
  return nodes[1]
end
local function attribute(n, value)
  if value then n[0] = value end
  return n
end
function G(char, font, language, left, right, uc, subtype, value)
  local n = node.new('glyph', subtype)
  n.char, n.font, n.lang, n.left, n.right, n.uchyph = char, font, language, left, right, uc
  return attribute(n, value)
end
function D(subtype, penalty, pre, post, replace, value)
  local n = node.new('disc', subtype)
  n.penalty, n.pre, n.post, n.replace = penalty, link(pre), link(post), link(replace)
  return attribute(n, value)
end
function O(kind, subtype, value, ...)
  local n = node.new(kind, subtype)
  local contents = { ... }
  for i = 1, #contents, 2 do n[contents[i]] = contents[i + 1] end
  return attribute(n, value)
end
local languages = {}
function language(id, patterns, exceptions, codes)
  local l = lang.new(id)
  languages[id] = l
  if codes then for char, code in pairs(codes) do lang.sethjcode(l, char, code) end end
  if patterns then lang.patterns(l, patterns) end
  if exceptions then lang.hyphenation(l, exceptions) end
end
function L(id, pre, post, preex, postex, minimum)
  local l = languages[id]
  lang.prehyphenchar(l, pre) lang.posthyphenchar(l, post)
  lang.preexhyphenchar(l, preex) lang.postexhyphenchar(l, postex)
  lang.hyphenationmin(l, minimum)
end
local quiet
local function report(label, head, tail)
  if quiet and label ~= 'K' and label ~= 'E' then return end
  parts = { label }
  dump(head and todirect(head), nil, tail and todirect(tail))
  put('\\n')
  out:write(table.concat(parts))
  out:flush()
end
function run(items, with_head, tail_index, value, final_only)
  quiet = final_only
  tex.attribute[0] = -0x7FFFFFFF
  local nodes = items()
  local tail = tail_index and nodes[tail_index + 1]
  if with_head then table.insert(nodes, 1, node.new('temp')) end
  local head = link(nodes)
  tex.attribute[0] = value or -0x7FFFFFFF
  local h, t = lang.hyphenate(head, tail)
  report('H', h, t)
  if hyphenate_only then
    report('E', nil)
    return
  end
  if with_head then
    local first = head.next
    if first then
      h, t = node.ligaturing(first)
      report('L', h, t)
      if h then
        h, t = node.kerning(h, node.tail(h))
        report('K', h, t)
      end
    end
  else
    if tail then h, t = node.ligaturing(head, tail) else h, t = node.ligaturing(head) end
    report('L', h, t)
    if h and t then
      h, t = node.kerning(h, t)
      report('K', h, t)
    end
  end
  report('E', nil)
end
")
