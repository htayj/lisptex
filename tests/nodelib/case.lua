-- Interprets test cases in both engines. A case is a sequence of calls step(name, api, a, b, c, d),
-- whose numbers choose among the nodes and values at hand, so every case is valid Lua and stays
-- away from what crashes LuaTeX: freed nodes, cyclic lists and numbers that are not nodes.
-- Each call of a library function is written with its results; nodes are named in the order of their
-- creation. Lists that are not part of another list are in `roots`.

local N, D = node, node.direct
local write, roots, written, names, count, highest, registers
local set_register = set_attribute_register or tex.setattribute

local first, last = 1000, 60000   -- where node numbers are; no test value is in this range

local integers = { 0, 1, -1, 2, 7, 100, 255, 256, 257, 300, 65535, 65536 + 9, 655360, -655360,
  2^31 | 0, -2^31 | 0, 2^32 + 5 | 0, (1 << 40) | 7 }
local values = { 0, 1, -1, 2, 3, 7, 65, 256, 300, 65535, 655360, -655360, 2^31 | 0, 2^32 + 5 | 0,
  1.5, -2.5, 0.49999, -0.0, 65536.5, 1e300, 1/0, -1/0, 0/0, '', 'abc', '12', '0x10', ' 3 ', 'a b',
  'a\0b', '\xe9', 'é', true, false, 'TLT', 'TRT', '+TRT', '-LTL', 'RTT', 'display', 'script',
  'crampedtext', { { 1, 65 }, { 12, 66 } }, {}, { { 10, 32 }, { 1 }, { 11, 233, 0 } } }
local keys = { 'id', 'subtype', 'next', 'prev', 'attr', 'list', 'head', 'width', 'height', 'depth',
  'dir', 'direction', 'char', 'font', 'lang', 'left', 'right', 'uchyph', 'data', 'expansion_factor',
  'stretch', 'shrink', 'stretch_order', 'shrink_order', 'leader', 'kern', 'penalty', 'surround',
  'glue_set', 'glue_sign', 'glue_order', 'shift', 'value', 'number', 'level', 'class', 'mark',
  'options', 'fam', 'style', 'pre', 'post', 'replace', 'cost', 'stream', 'name', 'mode', 'zork', '',
  'next\0', 5, 1.5, true, 'spec', 'string', 'token', 'count', 'components', 'xoffset' }

-- LuaTeX mixes up attribute 0 with the end of a list that has only negative attributes.
local numbers = { 0, 1, 2, 3, 100, 5, 4, 65535 }

local link_fields = {
  hlist = { 'head' }, vlist = { 'head' }, unset = { 'head' }, ins = { 'head' }, adjust = { 'head' },
  disc = { 'pre', 'post', 'replace' }, local_par = { 'box_left', 'box_right' }, glue = { 'leader' },
  choice = { 'display', 'text', 'script', 'scriptscript' }, noad = { 'nucleus', 'sub', 'sup' },
  radical = { 'nucleus', 'sub', 'sup', 'left', 'degree' },
  accent = { 'nucleus', 'sub', 'sup', 'top_accent', 'bot_accent', 'overlay_accent' },
  fraction = { 'num', 'denom', 'left', 'right', 'middle' }, fence = { 'delim' },
  sub_box = { 'head' }, sub_mlist = { 'head' }, margin_kern = { 'glyph' }, glyph = { 'components' },
}
local link_setters = {
  hlist = { head = 'setlist' }, vlist = { head = 'setlist' }, ins = { head = 'setlist' },
  adjust = { head = 'setlist' }, sub_box = { head = 'setlist' }, sub_mlist = { head = 'setlist' },
  glue = { leader = 'setleader' }, glyph = { components = 'setcomponents' },
  noad = { nucleus = 'setnucleus', sub = 'setsub', sup = 'setsup' },
  radical = { nucleus = 'setnucleus', sub = 'setsub', sup = 'setsup' },
  accent = { nucleus = 'setnucleus', sub = 'setsub', sup = 'setsup' },
}
-- Names under which a field holds a node somewhere. They get nodes from the steps for links only.
local linked = { next = true, prev = true, attr = true, list = true, action = true, accent = true,
  last_ins_ptr = true, best_ins_ptr = true, broken_ptr = true, broken_ins = true }
for _, fields in pairs(link_fields) do
  for _, field in ipairs(fields) do linked[field] = true end
end
linked.left, linked.right, linked.display, linked.text, linked.script = nil, nil, nil, nil, nil
linked.scriptscript = nil
-- Fields that say what kind of data another field holds.
local kinds = { user_id = false, type = true, value = true, named_id = true, dest_id = true,
  action_id = true, thread_id = true, struct_id = true }

local plain_types = { 'whatsit', 'whatsit', 'whatsit', 'whatsit', 'whatsit',
  'hlist', 'vlist', 'rule', 'ins', 'mark', 'adjust', 'boundary', 'disc',
  'whatsit', 'local_par', 'dir', 'math', 'glue', 'kern', 'penalty', 'unset', 'style', 'choice',
  'noad', 'radical', 'fraction', 'accent', 'fence', 'math_char', 'sub_box', 'sub_mlist',
  'math_text_char', 'delim', 'margin_kern', 'glyph', 'glyph', 'glyph', 'glyph', 'disc', 'glue',
  'hlist', 'glue_spec' }
local type_name = {}
for id, name in pairs(N.types()) do type_name[id] = name end
local whatsits = {}
for id in pairs(N.whatsits()) do whatsits[#whatsits + 1] = id end
table.sort(whatsits)
local whatsit_name = N.whatsits()

local function pick(list, i) return list[i % #list + 1] end

local function kind(h) return type_name[D.getid(h)] end

-- Rendering

local function fresh(h)
  if h > highest and h < last then highest = h end
  count = count + 1
  names[h] = '#' .. count
end

local function canonical(n)
  if n < first or n >= last then return tostring(n) end
  return names[n] or '#?'
end

local function attributes(list)
  local out, n = {}, D.getfield(list, 'next')
  while n do
    out[#out + 1] = D.getfield(n, 'number') .. '=' .. D.getfield(n, 'value')
    n = D.getfield(n, 'next')
  end
  return '[' .. table.concat(out, ' ') .. ']'
end

-- Whether a field holds a node, whose number is not to be shown.
local function holds_node(h, field)
  if linked[field] then return true end
  for _, name in ipairs(link_fields[kind(h)] or {}) do
    if name == field then return true end
  end
  return false
end

-- Functions of node.direct whose integers are no nodes.
local measuring = { getwhd = true, getwidth = true, getheight = true, getdepth = true, getkern = true,
  getglue = true, effective_glue = true, dimensions = true, rangedimensions = true }

local function show(v, depth)
  local t = type(v)
  if t == 'number' then
    if math.type(v) == 'integer' then
      if v >= first and v < last and not names[v] and kind(v) == 'attribute_list' then
        return attributes(v)
      end
      return canonical(v)
    end
    return v ~= v and 'nan' or ('%.17gf'):format(v)
  elseif t == 'userdata' then
    return 'N' .. show(D.todirect(v))
  elseif t == 'string' then
    v = v:gsub('%s*%f[%w]%d+%f[%W]', function(s)
      local n = math.tointeger(tonumber(s))
      return n and n >= first and n < last and ' ' .. canonical(n) or nil
    end)
    return ('%q'):format(v)
  elseif t == 'table' then
    if (depth or 0) > 4 then return '...' end
    local all, out = {}, {}
    for k in next, v do all[#all + 1] = k end
    table.sort(all, function(a, b)
      if type(a) == type(b) then return a < b end
      return type(a) < type(b)
    end)
    for i, k in ipairs(all) do
      out[i] = (k == i and '' or show(k) .. '=') .. show(v[k], (depth or 0) + 1)
    end
    local meta = getmetatable(v)
    return '{' .. table.concat(out, ',') .. '}'
      .. (type(meta) == 'table' and meta.__index and '^' or '')
  elseif t == 'function' then
    return t
  end
  return tostring(v)
end

-- Calls. A node argument is a table { h = number }, given to both libraries in their own way.

local function H(h) return h and { h = h, handle = true } or nil end

local function convert(api, v)
  if type(v) == 'table' and v.handle then
    if api == 'node' then return D.tonode(v.h) end
    return v.h
  end
  return v
end

local function fatal(message) error({ fatal = message }, 0) end

local plain = false   -- true if the integers of the next report are no nodes, or the index of one

local function report(text, ok, ...)
  local out = {}
  for i = 1, select('#', ...) do
    local v = select(i, ...)
    local number = math.type(v) == 'integer' and (plain == true or plain == i)
    out[i] = number and tostring(v) or show(v)
  end
  plain = false
  local message = ...
  local reason = not ok and type(message) == 'string' and message:match('FATAL (.*)')
  if reason then fatal(show(reason):sub(2, -2)) end
  write(text .. (ok and ' -> ' or ' !! ') .. table.concat(out, ', '))
  if ok then
    local results = { ... }
    for i = 1, select('#', ...) do
      if type(results[i]) == 'userdata' then results[i] = D.todirect(results[i]) end
    end
    return table.unpack(results, 1, select('#', ...))
  end
end

local function call(api, name, ...)
  local arguments, shown, n = {}, {}, select('#', ...)
  for i = 1, n do
    local v = select(i, ...)
    arguments[i] = convert(api, v)
    shown[i] = show(arguments[i])
  end
  local text = api .. '.' .. name .. '(' .. table.concat(shown, ', ') .. ')'
  io.stdout:flush()
  local h, field = ...
  plain = measuring[name] or (name == 'hpack' or name == 'vpack') and 2
    or name == 'getfield' and type(h) == 'table' and h.handle and not holds_node(h.h, field)
  return report(text, pcall((api == 'node' and N or D)[name], table.unpack(arguments, 1, n)))
end

-- Lists

local function clean(head)
  D.setprev(head, nil)
  D.slide(head)
end

local function reach(head, out, parent)
  out = out or {}
  local n = head
  while n do
    out[#out + 1] = { h = n, top = not parent }
    for _, field in ipairs(link_fields[kind(n)] or {}) do
      local child = D.getfield(n, field)
      if child then reach(child, out, n) end
    end
    n = D.getnext(n)
  end
  return out
end

local function name_all(head)
  for _, n in ipairs(reach(head)) do fresh(n.h) end
end

-- To be called when nodes are freed, as the engines reuse their numbers in a different order. While
-- properties are disabled, freed nodes would leave theirs to later nodes.
local function forget(all, kept)
  for _, n in ipairs(all) do
    if not (kept and kept[n.h]) then
      names[n.h] = nil
      D.setproperty(n.h, nil)
    end
  end
end

local function add_root(head, new)
  if new then name_all(head) end
  roots[#roots + 1] = head
end

local function drop_root(head)
  for i, h in ipairs(roots) do
    if h == head then return table.remove(roots, i) end
  end
end

local function replace_root(old, new)
  for i, h in ipairs(roots) do
    if h == old then roots[i] = new end
  end
end

local function elements(head)
  local out = {}
  while head do
    out[#out + 1] = head
    head = D.getnext(head)
  end
  return out
end

local function tail_of(head)
  local all = elements(head)
  return all[#all]
end

-- A root and one of the nodes in it or below it.
local function choose(a, b)
  if #roots == 0 then
    local h = D.new('glyph', 1)
    add_root(h, true)
  end
  local root = pick(roots, a)
  return root, pick(reach(root), b).h
end

local function choose_other(root, c)
  local others = {}
  for _, h in ipairs(roots) do if h ~= root then others[#others + 1] = h end end
  if #others > 0 then return pick(others, c) end
end

local function choose_single(root, c)
  local others = {}
  for _, h in ipairs(roots) do
    if h ~= root and not D.getnext(h) then others[#others + 1] = h end
  end
  if #others > 0 then return pick(others, c) end
end

-- LuaTeX copies a pdf_action without counting its references to token lists.
local function copyable(head)
  for _, n in ipairs(reach(head)) do
    if kind(n.h) == 'whatsit' and whatsit_name[D.getsubtype(n.h)] == 'pdf_action' then return false end
  end
  return true
end

local function unbalanced(h)
  return kind(h) == 'whatsit' and whatsit_name[D.getsubtype(h)] == 'write'
end

local function own_fields(h)
  local id, out = D.getid(h), {}
  for _, name in pairs(N.fields(id, D.getsubtype(h))) do out[#out + 1] = name end
  table.sort(out)
  return out
end

local steps = {}

function steps.new(api, a, b, c)
  local name = pick(plain_types, a)
  local id = b % 3 == 0 and N.id(name) or name
  local h
  if name == 'whatsit' then
    local subtype = pick(whatsits, b)
    h = call(api, 'new', id, c % 2 == 0 and subtype or whatsit_name[subtype])
  elseif name == 'style' then   -- LuaTeX looks up names of other styles outside its table.
    h = call(api, 'new', id, c % 8)
  elseif c % 4 == 0 then
    h = call(api, 'new', id)
  elseif c % 4 == 1 then
    h = call(api, 'new', id, pick(integers, c // 4))
  else
    h = call(api, 'new', id, c // 4 % 6)
  end
  if h then
    add_root(h, true)
    write('is ' .. show(D.tostring(h)))
  end
end

function steps.new_named(api, a, b)
  local name = pick(plain_types, a)
  if name ~= 'whatsit' and name ~= 'style' then
    local all = {}
    for _, subtype in pairs(N.subtypes(name) or { 'zork' }) do all[#all + 1] = subtype end
    table.sort(all)
    all[#all + 1] = 'zork'
    local h = call(api, 'new', name, pick(all, b))
    if h then add_root(h, true) end
  end
end

function steps.new_strange(api, a, b)
  local id = a % 60 - 5
  -- LuaTeX does not clear all of these.
  if id == N.id('pseudo_line') or id == N.id('shape') then return end
  local h = call(api, 'new', id, b % 4)
  if h then
    fresh(h)
    write('is ' .. show(D.tostring(h)))
    call(api, 'getid', H(h))
    call(api, 'getfield', H(h), 'subtype')
    call(api, 'getfield', H(h), 'attr')
    call(api, 'has_field', H(h), 'prev')
  end
end

-- A list long enough for ranges and positions to matter.
function steps.build(api, a, b, c)
  local head, tail
  for i = 0, 3 + a % 6 do
    local name = pick({ 'glyph', 'glyph', 'kern', 'glyph', 'disc', 'glue', 'hlist', 'math' }, b + i * c)
    local h = D.new(name, pick({ 0, 1, 2, 256, 3, 1, 1 }, c + i * b))
    if name == 'glyph' then D.setfont(h, (a + i) % 3, 65 + i) end
    if name == 'glue' then
      D.setglue(h, 655360, 65536 * (i + 1), 70000 * (i + 1), (b + i) % 3, (c + i) % 3)
    end
    if name == 'disc' then
      local inner = D.new('glyph', b % 3)
      D.setfont(inner, c % 3, 97)
      D.setdisc(h, nil, i % 2 == 0 and inner or nil, i % 2 == 1 and inner or nil, 3)
    end
    if tail then D.setlink(tail, h) else head = h end
    tail = h
  end
  add_root(head, true)
  call(api, 'length', H(head))
end

local numeric = { 'width', 'height', 'depth', 'stretch', 'shrink', 'stretch_order', 'shrink_order',
  'cost', 'shift', 'glue_order', 'glue_sign', 'xoffset', 'yoffset', 'expansion_factor', 'surround',
  'kern', 'penalty', 'class', 'level', 'options', 'pen_inter', 'pen_broken', 'box_left_width',
  'box_right_width', 'small_fam', 'small_char', 'large_fam', 'large_char', 'char', 'data', 'lang',
  'value', 'objnum', 'mode', 'stream', 'xyz_zoom', 'dest_type', 'stack', 'command', 'index' }

-- Give all numeric fields of a node different values.
function steps.scramble(api, a, b, c)
  local _, h = choose(a, b)
  if kind(h) == 'whatsit' and D.getsubtype(h) == N.subtype('user_defined') then return end
  for i, field in ipairs(numeric) do
    if D.has_field(h, field) then
      pcall(api == 'node' and N.setfield or D.setfield, convert(api, H(h)), field,
            100 + (c + i) % 90 + (b % 2 == 0 and 0.5 or 0))
    end
  end
  for _, field in ipairs(own_fields(h)) do
    if not linked[field] then call(api, 'getfield', H(h), field) end
  end
  for _, getter in ipairs { 'getwidth', 'getheight', 'getdepth', 'getwhd' } do
    call('direct', getter, H(h))
  end
end

-- Set an attribute register of TeX. New nodes of node.new do not get these, written ones do.
function steps.register(api, a, b)
  registers[a % 4] = true
  set_register(a % 4, pick({ 1, 2, 0, -0x7FFFFFFF, 5 }, b))
  local list = api == 'node' and N.current_attr() or D.current_attr()
  if type(list) == 'userdata' then list = D.todirect(list) end
  write('current ' .. (list and attributes(list) or 'nil'))
end

function steps.setfield(api, a, b, c, d)
  local _, h = choose(a, b)
  local own = own_fields(h)
  local field = c % 5 == 0 and pick(keys, c // 5) or pick(own, c // 5)
  local value = pick(values, d)
  local t = kind(h)
  local is_link = linked[field] or type(field) == 'string' and link_fields[t]
    and (' ' .. table.concat(link_fields[t], ' ') .. ' '):find(' ' .. field .. ' ', 1, true)
  if is_link or t == 'whatsit' and (kinds[field] or field == 'subtype')
     or t == 'disc' and field == 'subtype' then
    return
  end
  -- The text of a \write is expanded, which needs balanced braces.
  if type(value) == 'table' and value[1] and value[1][1] == 1 and unbalanced(h) then return end
  -- As tokens this is a TeX error, which is not part of the transcript.
  if value == '\xe9' and not (t == 'whatsit' and D.getsubtype(h) == 0) then return end
  if t == 'glyph' and field == 'font' then value = d % 3 end
  if t == 'style' and type(value) == 'number' then value = d % 8 end
  if field == 'fam' or field == 'small_fam' then value = d % 16 end
  if t == 'glyph' and (field == 'char' or field == 'data') then value = pick(integers, d) end
  call(api, 'setfield', H(h), field, value)
  call(api, 'getfield', H(h), field)
end

function steps.getfield(api, a, b, c)
  local _, h = choose(a, b)
  local field = pick(keys, c)
  call(api, 'getfield', H(h), field)
  if type(field) ~= 'boolean' then call(api, 'has_field', H(h), field) end
end

function steps.index(_, a, b, c, d)
  local _, h = choose(a, b)
  local field, u = pick(keys, c), D.tonode(h)
  plain = not holds_node(h, field)
  report('index ' .. show(u) .. ' ' .. show(field), pcall(function() return u[field] end))
  local n = pick(numbers, d)
  report('newindex ' .. show(u) .. ' ' .. n, pcall(function() u[n] = 5 end))
  report('newindex ' .. show(u) .. ' zork', pcall(function() u.zork = 5 end))
end

function steps.setlink(api, a, b, c, d)
  local root, h = choose(a, b)
  local t = kind(h)
  local fields = link_fields[t]
  if not fields then return end
  local field = pick(fields, c // 2)
  local new = d % 4 > 0 and choose_other(root, d // 4) or nil
  local old = D.getfield(h, field)
  local setter = link_setters[t] and link_setters[t][field]
  if api == 'direct' and setter and c % 2 == 0 then
    call(api, setter, H(h), H(new))
  else
    call(api, 'setfield', H(h), field, H(new))
  end
  if old then
    clean(old)
    add_root(old)
  end
  if new then drop_root(new) end
  call(api, 'getfield', H(h), field)
end

function steps.setdisc(api, a, b, c, d)
  local h = D.new('disc')
  add_root(h, true)
  local lists = {}
  for i, n in ipairs { a, b, c } do
    lists[i] = n % 3 > 0 and choose_other(h, n // 3) or nil
    if lists[i] then drop_root(lists[i]) end
  end
  if d % 3 == 0 then
    call('direct', 'setdisc', H(h), H(lists[1]), H(lists[2]), H(lists[3]))
  elseif d % 3 == 1 then
    call('direct', 'setdisc', H(h), H(lists[1]), H(lists[2]), H(lists[3]), pick(integers, d // 3))
  else
    call('direct', 'setdisc', H(h), H(lists[1]), H(lists[2]), H(lists[3]), 3, pick(integers, d // 3))
  end
  call(api, 'getdisc', H(h))
  call(api, 'getdisc', H(h), true)
end

-- The value of an attribute node lies where other nodes have their previous node, so it is not used
-- in lists.
function steps.attribute_node(api, a, b, c)
  local h = call(api, 'new', 'attribute')
  fresh(h)
  for i, field in ipairs { 'number', 'value', 'prev' } do
    local value = pick(integers, a + b * i)
    if field == 'prev' then
      call('direct', 'getfield', H(h), 'prev')
      if c % 2 == 0 then value = nil end
      if value == nil then call(api, 'setfield', H(h), field, value) end
    else
      call(api, 'setfield', H(h), field, value)
    end
    call(api, 'getfield', H(h), field)
    write('now ' .. show(D.tostring(h)))
  end
  call(api, 'has_field', H(h), 'prev')
  call(api, 'getattributelist', H(h))
end

local getters = { 'getid', 'getsubtype', 'getfont', 'getchar', 'getnext', 'getprev', 'getboth',
  'getdisc', 'getwhd', 'getlist', 'getleader', 'tostring', 'is_char', 'is_glyph' }
local direct_getters = { 'getid', 'getsubtype', 'getfont', 'getchar', 'getnext', 'getprev',
  'getboth', 'getdisc', 'getwhd', 'getlist', 'getleader', 'getexpansion', 'getfam', 'getcomponents',
  'getnucleus', 'getsub', 'getsup', 'getlang', 'getattributelist', 'getpenalty', 'getkern',
  'getdir', 'getdirection', 'getoffsets', 'getdata', 'getwidth', 'getheight', 'getdepth',
  'getshift', 'get_synctex_fields', 'tostring', 'is_char', 'is_glyph', 'is_direct', 'is_node' }

function steps.get(api, a, b, c, d)
  local _, h = choose(a, b)
  local name = pick(api == 'node' and getters or direct_getters, c)
  if d % 4 == 0 then call(api, name, H(h), true)
  elseif d % 4 == 1 then call(api, name, H(h), 2)
  else call(api, name, H(h)) end
end

local direct_setters = { 'setexpansion', 'setchar', 'setfam', 'setlang', 'setpenalty', 'setkern',
  'setdir', 'setdirection', 'setoffsets', 'setwhd', 'setwidth', 'setheight', 'setdepth', 'setshift',
  'setdata', 'setsubtype', 'set_synctex_fields' }

function steps.set(_, a, b, c, d)
  local _, h = choose(a, b)
  local name, t = pick(direct_setters, c), kind(h)
  local value = pick(values, d)
  if t == 'whatsit' and (name == 'setsubtype'
                         or name == 'setdata' and D.getsubtype(h) == N.subtype('user_defined'))
     or t == 'disc' and name == 'setsubtype' then
    return
  end
  if name == 'setfam' then value = d % 16 end
  if t == 'style' and name == 'setsubtype' then value = d % 8 end
  if name == 'setdata' and (value == '\xe9' or type(value) == 'table' and unbalanced(h)) then return end
  if t == 'glyph' and (name == 'setchar' or name == 'setdata') then value = pick(integers, d) end
  if d % 3 == 0 then call('direct', name, H(h), value)
  elseif d % 3 == 1 then call('direct', name, H(h), value, pick(values, d // 3))
  else call('direct', name, H(h), value, pick(values, d // 3), pick(values, d // 5)) end
  write('now ' .. show(D.tostring(h)))
  local getter = name:gsub('set', 'get', 1)
  if D[getter] then call('direct', getter, H(h), true) end
end

function steps.setfont(_, a, b, c, d)
  local _, h = choose(a, b)
  if d % 2 == 0 then call('direct', 'setfont', H(h), c % 3)
  else call('direct', 'setfont', H(h), c % 3, pick(integers, d // 2)) end
  if kind(h) == 'glyph' then call('direct', 'getfont', H(h)) end
end

function steps.insert(api, a, b, c, d)
  local root = choose(a, 0)
  local new = choose_single(root, c)
  local name = d % 2 == 0 and 'insert_before' or 'insert_after'
  if not new then
    call(api, name, H(root), H(root), nil)
    return
  end
  if d % 7 == 0 then
    call(api, name, nil, nil, H(new))
    return
  end
  local all = elements(root)
  local current = all[b % (#all + 1) + 1]
  if d % 5 == 0 and current then D.setprev(current, nil) end
  local head = call(api, name, H(root), H(current), H(new))
  drop_root(new)
  if head then replace_root(root, head) end
end

function steps.remove(api, a, b, c)
  local root = choose(a, 0)
  local current = pick(elements(root), b)
  if c % 5 == 0 then D.setprev(current, nil) end
  if c % 11 == 0 then
    local other = choose_other(root, c // 11)
    if other then current = other end
  end
  local inside = current == pick(elements(root), b)
  local head = call(api, 'remove', H(root), H(current))
  if inside then
    if head then
      replace_root(root, head)
      if c % 5 == 0 then clean(head) end
    else
      drop_root(root)
    end
    D.setnext(current, nil)
    D.setprev(current, nil)
    add_root(current)
  end
end

function steps.join(_, a, b, c)
  local root = choose(a, 0)
  local other = choose_other(root, b)
  if not other then return end
  if c % 3 == 0 then
    call('direct', 'setlink', H(tail_of(root)), H(other))
  elseif c % 3 == 1 then
    call('node', 'setfield', H(tail_of(root)), 'next', H(other))
    call('node', 'slide', H(root))
  else
    call('direct', 'setboth', H(tail_of(root)), H(D.getprev(tail_of(root))), H(other))
    call('direct', 'setprev', H(other), H(tail_of(root)))
  end
  D.slide(root)
  drop_root(other)
end

function steps.split(_, a, b)
  local root = choose(a, 0)
  local all = elements(root)
  local i = b % #all + 1
  if all[i + 1] then
    call('direct', 'setsplit', H(all[i]), H(all[i + 1]))
    add_root(all[i + 1])
  end
end

function steps.copy(api, a, b, c)
  local root, h = choose(a, b)
  if not copyable(root) then return end
  local copy
  if c % 3 == 0 then copy = call(api, 'copy', H(h))
  elseif c % 3 == 1 then copy = call(api, 'copy_list', H(root))
  else copy = call(api, 'copy_list', H(root), H(pick(elements(root), b))) end
  if copy and copy ~= 0 then
    add_root(copy, true)
    write('is ' .. show(D.tostring(copy)))
    D.setprev(copy, nil)
  end
end

function steps.flush(api, a, _, c)
  local root = choose(a, 0)
  if c % 3 == 0 or not D.getnext(root) then
    local all = reach(root)
    call(api, c % 2 == 0 and 'flush_list' or 'flush_node', H(root))
    write('left ' .. show(D.get_properties_table()[root]))
    forget(all)
    drop_root(root)
  else
    local rest = D.getnext(root)
    D.setprev(rest, nil)
    local all = reach(root)
    call(api, c % 2 == 0 and 'free' or 'flush_node', H(root))
    drop_root(root)
    local kept = {}
    for _, n in ipairs(reach(rest)) do kept[n.h] = true end
    forget(all, kept)
    add_root(rest)
  end
end

local settings = { 0, 1, -1, 7, -2147483647, 100000, 2147483647, 1.0, '4' }

function steps.attribute(api, a, b, c, d)
  local root, h = choose(a, b)
  local n, v = pick(numbers, c), pick(settings, d)
  local how = (c // 8) % 7
  if how < 3 then call(api, 'set_attribute', H(h), n, v)
  elseif how == 3 then call(api, 'unset_attribute', H(h), n)
  elseif how == 4 then call(api, 'unset_attribute', H(h), n, v)
  elseif how == 5 then call(api, 'setfield', H(h), n, v)
  else call(api, 'has_attribute', H(h), n, v) end
  call(api, 'has_attribute', H(h), n)
  call(api, 'get_attribute', H(h), n)
  call(api, 'find_attribute', H(root), n)
  call(api, 'getfield', H(h), n)
end

function steps.share(api, a, b, c, d)
  local _, h = choose(a, b)
  local _, from = choose(c, d)
  if kind(h) == 'attribute' then return end
  if api == 'node' then
    local list = D.getattributelist(from)
    call(api, 'setfield', H(h), 'attr', list and H(list))
  elseif d % 4 == 0 then
    call(api, 'setattributelist', H(h), pick({ true, false, nil }, d // 4))
  else
    call(api, 'setattributelist', H(h), H(from))
  end
  call(api, 'getfield', H(h), 'attr')
end

local walkers = { 'traverse', 'traverse_char', 'traverse_glyph', 'traverse_list', 'traverse_id' }

function steps.traverse(api, a, b, c)
  local root = choose(a, 0)
  local name = pick(walkers, b)
  local library = api == 'node' and N or D
  local start, out = convert(api, H(root)), {}
  local arguments = name == 'traverse_id' and { c % 40, start } or { start }
  report(api .. '.' .. name .. ' ' .. show(arguments[1]), pcall(function()
    for x, y, z, w in library[name](table.unpack(arguments)) do
      out[#out + 1] = show(x) .. ' ' .. show(y) .. ' ' .. show(z) .. ' ' .. show(w)
    end
    return table.concat(out, '; ')
  end))
end

local walks = { 'length', 'count', 'tail', 'slide', 'first_glyph', 'first_glyph', 'first_glyph', 'has_glyph', 'end_of_math',
  'uses_font', 'check_discretionaries', 'check_discretionary', 'protect_glyphs', 'protect_glyph',
  'unprotect_glyphs', 'unprotect_glyph' }

function steps.walk(api, a, b, c, d)
  local root = choose(a, 0)
  local name, stop = pick(walks, b), pick(elements(root), c)
  if name == 'count' then
    if d % 2 == 0 then call(api, name, d % 40, H(root))
    else call(api, name, d % 40, H(root), H(stop)) end
  elseif name == 'uses_font' then call(api, name, H(stop), d % 3)
  elseif name == 'length' or name == 'first_glyph' or name:find('glyphs$') then
    if d % 2 == 0 then call(api, name, H(root)) else call(api, name, H(root), H(stop)) end
  else call(api, name, H(d % 2 == 0 and root or stop)) end
end

function steps.flatten(api, a)
  local root = choose(a, 0)
  D.slide(root)   -- without its prev link a discretionary would stay in the list after it is freed
  local before = reach(root)
  drop_root(root)
  local head = call(api, 'flatten_discretionaries', H(root))
  local kept = {}
  if head then
    clean(head)
    for _, n in ipairs(reach(head)) do kept[n.h] = true end
    add_root(head)
  end
  forget(before, kept)
end

function steps.glue(api, a, b, c, d)
  local _, h = choose(a, b)
  local arguments, n = {}, c % 6
  -- For a list LuaTeX returns three values from the stack, however few there are.
  if n < 2 and (kind(h) == 'hlist' or kind(h) == 'vlist') then n = 2 end
  for i = 1, n do arguments[i] = pick(values, d + i * c) end
  if (d % 3) > 0 then call(api, 'setglue', H(h), table.unpack(arguments, 1, n)) end
  call(api, 'getglue', H(h))
  call(api, 'is_zero_glue', H(h))
end

function steps.effective(api, a, b, c, d)
  local _, h = choose(a, b)
  local box = D.new(c % 2 == 0 and 'hlist' or 'vlist')
  add_root(box, true)
  if kind(h) ~= 'glue' then
    h = D.new('glue')
    add_root(h, true)
    D.setglue(h, 655360, 65536 * (a % 9 + 1), 70000 * (b % 9 + 1), a % 2, b % 2)
  end
  D.setglue(box, pick({ 0.5, 1.25, 0.1, 3 }, c), c // 4 % 2, d % 3)
  call(api, 'effective_glue', H(h))
  call(api, 'effective_glue', H(h), H(box))
  call(api, 'effective_glue', H(h), H(box), true)
end

local modes = { 'exactly', 'additional', 'cal_expand_ratio', 'subst_ex_font', 0, 1, 2, 3, 7 }
local sizes = { 0, 6553600, 65536, -655360, 20000000, 70000.5, 2^30 | 0, 655360 }

-- LuaTeX reads the size of leaders from the same words of any node. Those are references in some
-- types, and lie past the end of others. Each entry is the field that has to be empty, if any, for the
-- width alone, which is all that vertical lists use, or for all three dimensions.
local measured_leaders = {
  hlist = {}, vlist = {}, unset = {}, rule = {}, ins = {}, glue = {}, glue_spec = {}, math = {},
  dir = {}, kern = {}, noad = { 'sup' }, radical = { 'sup' }, accent = { 'sup' }, fence = {},
  fraction = { 'num' }, glyph = { 'components' }, local_par = { 'box_left', 'box_right' },
  pdf_annot = {}, pdf_start_link = {}, pdf_dest = {}, pdf_thread = {}, pdf_start_thread = {},
}
local wide_leaders = {
  disc = {}, penalty = {}, boundary = {}, margin_kern = {}, math_char = {}, math_text_char = {},
  delim = {}, style = {}, choice = { 'text' }, sub_box = { 'head' }, sub_mlist = { 'head' },
  adjust = { 'head' }, noad = {}, radical = {}, accent = {}, fraction = {}, glyph = {}, local_par = {},
  close = {}, save_pos = {}, user_defined = {}, pdf_refobj = {}, pdf_end_link = {},
  pdf_end_thread = {}, pdf_action = {}, pdf_colorstack = {}, pdf_save = {}, pdf_restore = {},
  pdf_link_state = {},
}

local function measurable_leader(leader, vertical)
  local name = kind(leader)
  if name == 'whatsit' then name = whatsit_name[D.getsubtype(leader)] end
  local empty = vertical and wide_leaders[name] or measured_leaders[name]
  if not empty then return false end
  for _, field in ipairs(empty) do
    if D.getfield(leader, field) then return false end
  end
  if name == 'kern' and not vertical then
    local _, line = D.get_synctex_fields(leader)
    return line == 0
  end
  return true
end

-- LuaTeX adds up glue in an array of five orders without looking at the order. Amounts of -2^31 are
-- a known gap of lisptex-pack.
local function measurable(head, vertical)
  for _, n in ipairs(reach(head)) do
    local leader = kind(n.h) == 'glue' and D.getsubtype(n.h) >= 100 and D.getleader(n.h)
    if leader and not measurable_leader(leader, vertical) then return false end
    local set = D.has_field(n.h, 'glue_set') and D.getfield(n.h, 'glue_set') or 0
    if set ~= set or set == 1/0 or set == -1/0 then return false end
    for _, field in ipairs { 'width', 'height', 'depth', 'kern', 'surround', 'shift', 'stretch',
      'shrink' } do
      if D.has_field(n.h, field) and D.getfield(n.h, field) == -2^31 then return false end
    end
    for _, field in ipairs { 'stretch_order', 'shrink_order' } do
      local order = D.has_field(n.h, field) and D.getfield(n.h, field) or 0
      if order < 0 or order > 4 then return false end
    end
  end
  return true
end

function steps.pack(api, a, b, c, d)
  local root = choose(a, 0)
  local vertical, mode = b % 2 == 0, pick(modes, d)
  -- Glyphs in a vertical list and the expansion of margin kerns without a glyph are fatal errors.
  for _, h in ipairs(elements(root)) do
    if kind(h) == 'glyph' then vertical = false end
    if kind(h) == 'margin_kern' then mode = d % 2 end
  end
  if not measurable(root, vertical) then return end
  local arguments, n = { H(root), pick(sizes, c), mode, (c // 8) % 4 }, b // 2 % 4 + 1
  if (c // 32) % 2 == 0 then arguments[4] = pick({ 'TLT', 'TRT', 'LTL', 'RTT' }, c // 8) end
  local box = call(api, vertical and 'vpack' or 'hpack', table.unpack(arguments, 1, n))
  if box then
    drop_root(root)
    fresh(box)
    add_root(box)
  end
end

function steps.measure(api, a, b, c, d)
  local root = choose(a, 0)
  if not measurable(root) then return end
  local stop = b % 3 > 0 and pick(elements(root), b // 3) or nil
  if c % 3 == 0 then
    if stop then call(api, 'dimensions', H(root), H(stop), d % 4)
    else call(api, 'dimensions', H(root)) end
  elseif c % 3 == 1 then
    local set, sign, order = pick({ 0.5, 1, 1.75, 3 }, d), c // 3 % 3, d // 4 % 5
    local direction = pick({ 'TLT', 'TRT', 'LTL', 'RTT' }, c // 9)
    if stop then call(api, 'dimensions', set, sign, order, H(root), H(stop), direction)
    else call(api, 'dimensions', set, sign, order, H(root), direction) end
  else
    for _, n in ipairs(reach(root)) do
      local t = kind(n.h)
      local list = (t == 'hlist' or t == 'vlist') and D.getlist(n.h)
      if list then
        if b % 3 > 0 then call(api, 'rangedimensions', H(n.h), H(list), H(pick(elements(list), d)))
        else call(api, 'rangedimensions', H(n.h), H(list)) end
      end
    end
  end
end

-- Glue with any other list as its leader, measured at once.
function steps.leader(api, a, b, c, d)
  local leader = choose_other(nil, b // 2)
  if not leader then return end
  drop_root(leader)
  local h = D.new('glue', pick({ 100, 101, 102, 103, 256, 257 }, a))
  fresh(h)
  D.setglue(h, 65536 * (a % 5), 65536, 32768)
  call(api, 'setfield', H(h), 'leader', H(leader))
  add_root(h)
  if d % 3 > 0 then steps.pack(api, #roots - 1, b, c, d // 3)
  else steps.measure(api, #roots - 1, b, c, d // 3) end
end

function steps.prevdepth(api, a, b, c, d)
  local h = D.new(b % 2 == 0 and 'hlist' or 'vlist')
  add_root(h, true)
  D.setwhd(h, 0, 65536 * (c % 14), 65536 * (d % 5))
  -- node.direct has the test for lists the wrong way round.
  if api == 'direct' then return call(api, 'prepend_prevdepth', H(h), 0) end
  local head = call(api, 'prepend_prevdepth', H(h), pick({ -65536000, -65536001, 0, 196608, 655360 }, d))
  if head ~= h then
    drop_root(h)
    fresh(head)
    add_root(head)
  end
end

local words = { 'office', 'difficult', 'abcd', 'banan', 'AVAT', 'a-b', 'fi', 'waffle', 'x--y', 'eaten',
  'abc-abcd', 'Tee', 'ff', 'stone' }

local function glyphs(text, font, subtype)
  local head, tail
  for char in text:gmatch('.') do
    local h = D.new('glyph', subtype)
    D.setfont(h, font, char:byte())
    D.setfield(h, 'lang', 1)
    D.setfield(h, 'left', 1)
    D.setfield(h, 'right', 2)
    D.setfield(h, 'uchyph', 1)
    if tail then D.setlink(tail, h) else head = h end
    tail = h
  end
  return head, tail
end

-- Hyphenation, ligatures and kerns on lists of words. What the passes free or create gets names after
-- each of them, as the engines reuse numbers in a different order.
function steps.shape(api, a, b, c, d)
  local head, tail = glyphs(pick(words, a), b % 3 > 0 and b % 3 or 1, 1)
  local function append(first, last)
    D.setlink(tail, first)
    tail = last or D.tail(first)
  end
  if c % 2 == 0 then
    local disc = D.new('disc', pick({ 0, 1, 2, 3 }, c // 2))
    D.setdisc(disc, (glyphs(pick({ '-', 'f-', '' }, c // 8), 1, 1)), (glyphs(pick({ '', 'f' }, c // 24), 1, 1)),
              (glyphs(pick({ 'f', '', 'A' }, c // 48), 1, 1)))
    append(disc)
  elseif c % 4 == 1 then
    append(D.new('glue'))
  elseif c % 4 == 3 then
    append(D.new('kern', c // 4 % 3))
  end
  append(glyphs(pick(words, c // 2 + b), b // 3 % 2 + 1, 1))
  if b // 6 % 2 == 0 then append(D.new('glue')) end
  local before
  if b // 12 % 2 == 0 then
    before = D.new('kern', 1)
    D.setlink(before, head)
  end
  name_all(before or head)
  for i, name in ipairs { 'hyphenating', 'ligaturing', 'kerning' } do
    if (d >> i) % 2 == 0 then
      local last
      if d % 3 == 1 then last = D.tail(head) elseif d % 3 == 2 then last = pick(elements(head), d // 16) end
      local old = reach(before or head)
      local text = api .. '.' .. name .. ' ' .. show(head) .. ' ' .. show(last)
      local pass = (api == 'node' and N or D)[name]
      -- An explicit nil for the last node is a fatal error in the functions of node.
      local results = last and table.pack(pcall(pass, convert(api, H(head)), convert(api, H(last))))
        or table.pack(pcall(pass, convert(api, H(head))))
      if not results[1] then return report(text, table.unpack(results, 1, results.n)) end
      head = type(results[2]) == 'userdata' and D.todirect(results[2]) or results[2]
      forget(old)
      name_all(before or head)
      report(text, table.unpack(results, 1, results.n))
    end
  end
  add_root(before or head)
end

function steps.skippable(api, a, b, _, d)
  local _, h = choose(a, b)
  if d % 3 == 0 and D.has_field(h, 'width') then D.setwhd(h, 0, 0, 0) end
  call(api, 'protrusion_skippable', H(h))
end

local shared = { { 1 }, { 2, name = 'x' } }

function steps.property(api, a, b, c, d)
  local _, h = choose(a, b)
  local how = c % 6
  if how == 0 then call(api, 'set_properties_mode', d % 3 > 0, d % 2 == 0)
  elseif how == 1 then call(api, 'setproperty', H(h), pick({ { d }, d, 'p', nil, shared[1] }, d))
  elseif how == 2 then
    local t, key = N.get_properties_table(), D.tonode(h)
    report('indirect', pcall(function() t[key] = { d } return t[key] end))
  elseif how == 3 and d % 4 == 0 then
    local t = call(api, 'flush_properties_table')
  elseif how == 5 and kind(h) ~= 'attribute' and copyable(h) then
    call(api, 'set_properties_mode', true, d % 2 == 0)
    call(api, 'setproperty', H(h), { d })
    local copy = D.copy(h)
    add_root(copy, true)
    call(api, 'getproperty', H(copy))
  elseif how == 4 then
    write('table ' .. show(D.get_properties_table()[h]))
  end
  call(api, 'getproperty', H(h))
end

function steps.write_list(api, a, b)
  local root = choose(a, b)
  drop_root(root)
  for _, h in ipairs(elements(root)) do written[#written + 1] = h end
  call(api, 'write', H(root))
end

function steps.last_node(api)
  local h = call(api, 'last_node')
  if #written > 0 then
    table.remove(written)
    if h and h ~= 0 then add_root(h) end
  end
end

function steps.test(api, a, b)
  local _, h = choose(a, b)
  call(api, 'is_node', H(h))
  call('node', 'type', H(h))
  call('direct', 'todirect', api == 'node' and D.tonode(h) or h)
  call('direct', 'tonode', H(h))
  report('equal', pcall(function() return D.tonode(h) == D.tonode(h), D.tonode(h) == D.tonode(roots[1]) end))
end

local user_values = {
  { 100, 5 }, { 100, 1.5 }, { 100, 'x' }, { 115, 'abc' }, { 115, 'a\0b' }, { 115, 12 }, { 115, nil },
  { 116, 'x y' }, { 116, { { 1, 2 } } }, { 116, 5 }, { 108, 'text' }, { 108, { 1, 2 } }, { 108, true },
  { 0, 7 },
}

function steps.user(api, a, _, c, d)
  local h = D.new('whatsit', 'user_defined')
  add_root(h, true)
  local value = pick(user_values, a)
  call(api, 'setfield', H(h), 'type', value[1])
  if api == 'direct' and c % 2 == 0 then call(api, 'setdata', H(h), value[2])
  else call(api, 'setfield', H(h), 'value', value[2]) end
  call(api, 'getfield', H(h), 'value')
  call('direct', 'getdata', H(h))
end

function steps.target(api, a, b, c, d)
  local case = pick({ { 'pdf_dest', 'dest_id' }, { 'pdf_action', 'action_id' },
    { 'pdf_thread', 'thread_id' }, { 'pdf_start_thread', 'thread_id' },
    { 'pdf_action', 'struct_id' } }, a)
  local h = D.new('whatsit', case[1])
  add_root(h, true)
  local named = b % (case[1] == 'pdf_action' and 4 or 2)
  call(api, 'setfield', H(h), 'named_id', named)
  call(api, 'setfield', H(h), case[2], pick({ 'abc', 12, nil, { { 11, 65 } } }, c))
  call(api, 'getfield', H(h), case[2])
end

function steps.action(api, a)
  local h, action = D.new('whatsit', 'pdf_start_link'), D.new('whatsit', 'pdf_action')
  add_root(h, true)
  call(api, 'setfield', H(h), 'action', H(action))
  call(api, 'getfield', H(h), 'action')
end

local function dump(h)
  local t = kind(h)
  write(show(N.tostring(D.tonode(h))) .. ' ' .. show(D.getfield(h, 'subtype')))
  if t == 'whatsit' or D.getid(h) < 50 then
    local fields = own_fields(h)
    local out = {}
    for _, field in ipairs(fields) do
      local a, x = pcall(N.getfield, D.tonode(h), field)
      local b, y = pcall(D.getfield, h, field)
      if holds_node(h, field) or math.type(x) ~= 'integer' then x, y = show(x), show(y) end
      out[#out + 1] = field .. '=' .. x .. '/' .. y
    end
    write('  ' .. table.concat(out, ' '))
  end
end

-- Calls with arguments of any type, but no numbers as nodes.

local junk = { nil, true, false, 'abc', '', {}, 1.5, print, 'TLT', 'glyph', 'exactly', 1e300, 2^53 }
local skipped = { getproperty = true, setproperty = true, usedlist = true, current_attr = true,
  getfont = true, setfield = true, last_node = true, flush_properties_table = true,
  get_properties_table = true, mlist_to_hlist = true, ligaturing = true, kerning = true,
  hyphenating = true, make_extensible = true, prepend_prevdepth = true, getbox = true,
  setbox = true, tonode = true, protrusion_skippable = true, todirect = true, write = true,
  rangedimensions = true, effective_glue = true, family_font = true }
local function function_names(t)
  local out = {}
  for name, f in pairs(t) do
    if type(f) == 'function' and not skipped[name] then out[#out + 1] = name end
  end
  table.sort(out)
  return out
end
local functions = { node = function_names(N), direct = function_names(D) }

local function sane(api, name, arguments)
  if api == 'node' then return true end
  -- A number may only be a node where the functions of node.direct expect one.
  for i = 1, 3 do
    if type(arguments[i]) == 'number' or arguments[i] == '' then return false end
  end
  return true
end

function steps.junk(api, a, b, c, d)
  local name = pick(functions[api], a)
  local arguments, n = {}, d % 4
  for i, k in ipairs { b, c, b // 13 } do arguments[i] = junk[k % 13 + 1] end
  local h
  if d // 4 % 2 == 0 and n > 0 then
    h = D.new('kern')
    fresh(h)
    arguments[name == 'count' and n > 1 and 2 or 1] = H(h)
  end
  -- LuaTeX returns what lies below the arguments on the stack.
  if api == 'direct' and name:find('^insert') and n < 3 then return end
  if sane(api, name, arguments) then
    call(api, name, table.unpack(arguments, 1, n))
    if h and (name == 'free' or name:find('^flush')) then names[h] = nil end
  end
end

-- Fatal errors end LuaTeX, so they end the case.
local function guarded(run)
  local ok, message = pcall(run)
  if ok then return end
  if type(message) == 'table' and message.fatal then
    write('fatal ' .. message.fatal)
  else
    write('BROKEN ' .. tostring(message))
  end
end

function case(list)
  guarded(function()
    for _, s in ipairs(list) do steps[s[1]](s[2], s[3], s[4], s[5], s[6]) end
    for _, head in ipairs(roots) do
      write('list')
      for _, n in ipairs(reach(head)) do dump(n.h) end
    end
  end)
end

-- The value of an expression, which is not evaluated as a tail call: the functions of a Lua state in
-- Lisp have a Lua function around them, so that a tail call loses the position for error messages.
function expression(text)
  local run = assert(load('local function values(...) return ... end return values(' .. text .. ')',
                          '=text', 't'))
  guarded(function() report(text, pcall(run)) end)
end

function step_results(text, count, kinds) write(text .. ' = ' .. count .. ' ' .. kinds) end

-- The traceback of an error in a chunk that does not tail-call, down to the line of the chunk.
function traced(text)
  local run = assert(load('local r = ' .. text .. ' return r', '=text', 't'))
  local ok, message = xpcall(run, debug.traceback)
  message = tostring(message)
  local fatal = message:match('FATAL ([^\n]*)')
  if fatal then return write('fatal ' .. fatal) end
  if ok then return write(text .. ' => true') end
  local _, stop = message:find('\n\ttext:1: in [^\n]*')
  write(text .. ' => ' .. (message:sub(1, stop):gsub('\n%s*', ' | ')))
end

return function(writer)
  write, roots, written, names, count, highest = writer, {}, {}, {}, 0, 0
  registers = {}
  N.set_properties_mode(false, false)
  N.flush_properties_table()
  return function()
    for n in pairs(registers) do set_register(n, -0x7FFFFFFF) end
    while true do
      local h = D.last_node()
      if not h or h == 0 then break end
    end
    return highest
  end
end
