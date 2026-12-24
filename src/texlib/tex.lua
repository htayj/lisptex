-- ltexlib.c

local support, prim, C = ...

local type, select, tostring, tonumber, rawget, rawset, next, error, setmetatable =
  type, select, tostring, tonumber, rawget, rawset, next, error, setmetatable
local pack, unpack, floor = table.pack, table.unpack, math.floor
local tointeger, mininteger = math.tointeger, math.mininteger
local int, round, cstring = C.int, C.round, C.cstring
local integer, checkstring, checknumber = C.integer, C.string, C.number

tex = {}
package.loaded.tex = tex

local DEFAULT, DETOKENIZED = -1, -2
local locals = prim.local_functions()

-- Printing to TeX.

local function store(v, partial, cattable)
  local t = type(v)
  if t == "number" then
    return prim.store(tostring(v), partial, cattable)
  elseif t == "string" or t == "userdata" then
    return prim.store(v, partial, cattable)
  end
  return false
end

local function tablenumber(n)
  n = int(n)
  if n ~= -1 and n ~= -2 and not prim.valid_catcode_table(n) then
    return DEFAULT
  end
  return n
end

local function luacprint(partial, cattable, ...)
  local n = select("#", ...)
  local start = 1
  if cattable ~= DETOKENIZED and n > 1 and type((...)) == "number" then
    cattable = tablenumber((...))
    start = 2
  end
  local first = select(start, ...)
  if type(first) == "table" then
    local i = 1
    while store(rawget(first, i), partial, cattable) do
      i = i + 1
    end
  else
    for i = start, n do
      store((select(i, ...)), partial, cattable)
    end
  end
end

function tex.write(...)
  luacprint(false, DETOKENIZED, ...)
end

function tex.print(...)
  luacprint(false, DEFAULT, ...)
end

function tex.sprint(...)
  luacprint(true, DEFAULT, ...)
end

function tex.cprint(...)
  local cattable = int((...))
  if cattable < 0 or cattable > 15 then
    cattable = 12
  end
  cattable = -cattable - 0xFF
  local second = select(2, ...)
  if type(second) == "table" then
    local i = 1
    while store(rawget(second, i), true, cattable) do
      i = i + 1
    end
  else
    for i = 2, select("#", ...) do
      store((select(i, ...)), true, cattable)
    end
  end
end

function tex.tprint(...)
  for i = 1, select("#", ...) do
    local t = select(i, ...)
    if type(t) ~= "table" then
      error("no string to print", 2)
    end
    local cattable, j = DEFAULT, 1
    if type(t[1]) == "number" then
      cattable = tablenumber(t[1])
      j = 2
    end
    while store(t[j], true, cattable) do
      j = j + 1
    end
  end
end

-- Dimensions written as strings.

local function dimen(depth, s)
  local value, message = prim.dimen(s)
  if message then
    error(message, 2 + depth)
  end
  return value
end

function tex.sp(...)
  local v = ...
  local t = type(v)
  if t == "number" then
    return round(v)
  elseif t == "string" then
    local value = dimen(1, v)
    return value
  end
  error("argument must be a string or a number", 2)
end

function tex.error(...)
  local message = checkstring(1, 1, (...), select("#", ...) > 0)
  local help = {}
  local n = select("#", ...)
  local t = select(n, ...)
  if n == 2 and type(t) == "table" then
    local i = 1
    while type(rawget(t, i)) == "string" do
      help[i] = rawget(t, i)
      i = i + 1
    end
  end
  prim.error(message, unpack(help))
end

-- Registers.

local function isglobal(top, ...)
  return top == 3 and (...) == "global"
end

local function fail(depth, status, message)
  if status == "error" then
    error(message, 2 + depth)
  end
end

-- set_item_index_plus: WHERE is the argument that names the register
local function setitem(depth, kind, what, where, index, global, ...)
  local t = type(where)
  if t == "string" then
    fail(depth + 1, prim.set_register(kind, what, where, global, ...))
  elseif t == "number" then
    fail(depth + 1, prim.set_register(kind, what, integer(depth + 1, index, where), global, ...))
  else
    error("argument of 'set" .. what .. "' must be a string or a number", 2 + depth)
  end
end

local gettex

-- get_item_index_plus: returns the register's values, or nothing when gettex has to answer
local function getitem(depth, kind, what, where, index)
  local t = type(where)
  local r
  if t == "string" then
    r = pack(prim.get_register(kind, what, where))
  elseif t == "number" then
    r = pack(prim.get_register(kind, what, integer(depth + 1, index, where)))
  else
    error("argument of 'get" .. what .. "' must be a string or a number", 2 + depth)
  end
  fail(depth + 1, r[1], r[2])
  return r
end

local function itemindex(depth, kind, where, index)
  local t = type(where)
  if t == "string" then
    return prim.register_index(kind, where)
  elseif t == "number" then
    local k = integer(depth + 1, index, where)
    return k
  end
  error("argument must be a string or a number", 2 + depth)
end

local function isregister(kind)
  return function(...)
    local n = select("#", ...)
    local k = itemindex(1, kind, n > 0 and (select(n, ...)) or nil, n)
    return k >= 0 and k <= 65535 and k
  end
end

tex.isdimen = isregister("dimen")
tex.isskip = isregister("skip")
tex.isglue = tex.isskip
tex.ismuskip = isregister("muskip")
tex.ismuglue = tex.ismuskip
tex.iscount = isregister("count")
tex.isattribute = isregister("attribute")
tex.istoks = isregister("toks")

local function top(...)
  local n = select("#", ...)
  if n == 0 then
    return 0
  end
  return n, (select(n, ...)), (select(n > 1 and n - 1 or 1, ...))
end

function tex.setdimen(...)
  local n, v, where = top(...)
  local t = type(v)
  local value
  if t == "number" then
    value = round(v)
  elseif t == "string" then
    value = dimen(1, v)
  else
    error("unsupported dimen value type", 2)
  end
  setitem(1, "dimen", "dimen", n > 1 and where or nil, n - 1, isglobal(n, ...), value)
end

local function intsetter(kind)
  return function(...)
    local n, v, where = top(...)
    if type(v) ~= "number" then
      error("unsupported " .. kind .. " value type", 2)
    end
    setitem(1, kind, kind, n > 1 and where or nil, n - 1, isglobal(n, ...), int(v))
  end
end

tex.setcount = intsetter("count")
tex.setattribute = intsetter("attribute")

local function simplegetter(kind, what)
  return function(...)
    local n, where = top(...)
    local r = getitem(1, kind, what, where, n)
    if r[1] == "tex" then
      return gettex(...)
    end
    return unpack(r, 2, r.n)
  end
end

tex.getdimen = simplegetter("dimen", "dimen")
tex.getcount = simplegetter("count", "count")
tex.getattribute = simplegetter("attribute", "attribute")

local function gluesetter(kind, what)
  return function(...)
    local n = select("#", ...)
    local global = isglobal(n, ...)
    local index = 1
    if global then
      index = 2
      n = n - 1
    end
    local arguments = pack(...)
    local function at(k)
      return arguments[index + k]
    end
    local width, stretch, shrink, stretchorder, shrinkorder = 0, 0, 0, 0, 0
    if n > 1 then width = round(at(1)) end
    if n > 2 then stretch = round(at(2)) end
    if n > 3 then shrink = round(at(3)) end
    if n > 4 then stretchorder = int(at(4)) end
    if n > 5 then shrinkorder = int(at(5)) end
    setitem(1, kind, what, at(0), index, global, width, stretch, shrink, stretchorder, shrinkorder)
  end
end

tex.setglue = gluesetter("skip", "skip")
tex.setmuglue = gluesetter("muskip", "muskip")

local function gluegetter(kind, what)
  return function(...)
    local n = select("#", ...)
    local all = true
    if n > 1 and type((select(n, ...))) == "boolean" then
      all = select(n, ...)
      n = n - 1
    end
    local r = getitem(1, kind, what, (select(n > 0 and n or 1, ...)), n)
    if r[1] == "tex" then
      return gettex(...)
    elseif all then
      return unpack(r, 2, 6)
    end
    return r[2]
  end
end

tex.getglue = gluegetter("skip", "glue")
tex.getmuglue = gluegetter("muskip", "muskip")

local function nodesetter(kind, what)
  return function(...)
    local n, v, where = top(...)
    local spec = prim.glue_spec(v)
    if not spec then
      C.argerror(1, n, "node expected")
    end
    setitem(1, kind, what, n > 1 and where or nil, n - 1, isglobal(n, ...), unpack(spec))
  end
end

local function nodegetter(kind, what)
  return function(...)
    local n, where = top(...)
    local r = getitem(1, kind, what, where, n)
    if r[1] == "tex" then
      return gettex(...)
    end
    return prim.glue_node(unpack(r, 2, 6))
  end
end

tex.setskip = nodesetter("skip", "skip")
tex.getskip = nodegetter("skip", "skip")
tex.setmuskip = nodesetter("muskip", "muskip")
tex.getmuskip = nodegetter("muskip", "muskip")

local function toksindex(name, where, index)
  local k = itemindex(2, "toks", where, index)
  if k < 0 or k > 65535 then
    error("incorrect index specification for tex." .. name .. "()", 3)
  end
  return k
end

function tex.settoks(...)
  local n, v, where = top(...)
  local global = isglobal(n, ...)
  if type(v) ~= "string" then
    prim.globaldefs(global)
    error("unsupported value type", 2)
  end
  prim.globaldefs(global)
  local k = toksindex("settoks", n > 1 and where or nil, n - 1)
  prim.set_toks(k, v, global)
end

function tex.scantoks(...)
  local n, v = top(...)
  local global = n == 4 and (...) == "global"
  prim.globaldefs(global)
  if type(v) ~= "string" then
    error("unsupported value type", 2)
  end
  local where = n > 2 and (select(n - 2, ...)) or nil
  local k = itemindex(1, "toks", where, n - 2)
  local c = integer(1, n - 1, n > 1 and (select(n - 1, ...)) or nil, n > 1)
  if k < 0 or k > 65535 then
    error("incorrect index specification for tex.settoks()", 2)
  end
  prim.scan_toks(k, c, v, global)
end

function tex.gettoks(...)
  local n, where = top(...)
  return prim.get_toks(toksindex("gettoks", where, n))
end

function tex.getmark(...)
  local n = select("#", ...)
  if n == 0 then
    return prim.biggest_used_mark()
  end
  local class = ...
  if type(class) == "string" then
    local num = C.optinteger(1, 2, (select(2, ...)), 0)
    return prim.get_mark(class, num)
  end
  return nil
end

-- Boxes and node lists belong to the node library; without it there is nothing to hand out.

local function boxid(depth, v, report)
  local t = type(v)
  if t == "string" then
    return prim.box_id(v)
  elseif t == "number" then
    return int(v)
  elseif report then
    error("argument must be a string or a number", 2 + depth)
  end
  return -1
end

local function checkbox(depth, name, v)
  local k = boxid(depth + 1, v, true)
  if k < 0 or k > 65535 then
    error("incorrect index specification for tex." .. name .. "()", 2 + depth)
  end
  return k
end

function tex.getbox(...)
  local n, v = top(...)
  return prim.get_box(checkbox(1, "getbox", v))
end

function tex.isbox(...)
  local n, v = top(...)
  local k = boxid(1, v, false)
  return k >= 0 and k <= 65535
end

function tex.setbox(...)
  local n, v, where = top(...)
  local global = isglobal(n, ...)
  local k = checkbox(1, "setbox", n > 1 and where or nil)
  if v == true then
    return
  end
  local message = prim.set_box(k, v, global)
  if message then
    error(message, 2)
  end
end

function tex.splitbox(...)
  local k = checkbox(1, "splitbox", (...))
  local size, mode = select(2, ...)
  if type(size) ~= "number" and not (type(size) == "string" and tonumber(size)) then
    return nil
  end
  local m = 1
  if type(mode) == "string" then
    if mode == "exactly" then
      m = 0
    end
  elseif type(mode) == "number" then
    m = int(mode)
  end
  if m < 0 or m > 1 then
    error("wrong mode in splitbox", 2)
  end
  return prim.split_box(k, round(size), m)
end

-- Character codes.

local function checkrange(depth, v, name, limit)
  if v < 0 or v >= limit then
    error("incorrect character value " .. v .. " for tex." .. name .. "()", 2 + depth)
  end
end

local ALL = 65536 * 17

local function codesetter(name, one, two, limit)
  return function(...)
    local n = select("#", ...)
    local f = 1
    if n > 1 and type((...)) == "table" then
      f = f + 1
    end
    local global = false
    if n > 2 and select(f, ...) == "global" then
      global = true
      f = f + 1
    end
    local ch = integer(1, f, (select(f, ...)), n >= f)
    checkrange(1, ch, name, ALL)
    local val = integer(1, f + 1, (select(f + 1, ...)), n >= f + 1)
    checkrange(1, val, name, limit)
    prim.set_code(one, ch, val, global)
    if two and n - f == 2 then
      local other = integer(1, f + 2, (select(f + 2, ...)), true)
      checkrange(1, other, name, limit)
      prim.set_code(two, ch, other, global)
    end
  end
end

local function codegetter(name, which)
  return function(...)
    local n, v = top(...)
    local ch = integer(1, -1, v, n > 0)
    checkrange(1, ch, name, ALL)
    return prim.get_code(which, ch)
  end
end

tex.setlccode = codesetter("setlccode", "lc", "uc", ALL)
tex.getlccode = codegetter("getlccode", "lc")
tex.setuccode = codesetter("setuccode", "uc", "lc", ALL)
tex.getuccode = codegetter("getuccode", "uc")
tex.setsfcode = codesetter("setsfcode", "sf", nil, 32768)
tex.getsfcode = codegetter("getsfcode", "sf")

function tex.setcatcode(...)
  local n = select("#", ...)
  local f = 1
  if n > 1 and type((...)) == "table" then
    f = f + 1
  end
  local global = false
  if n > 2 and select(f, ...) == "global" then
    global = true
    f = f + 1
  end
  local cattable
  if n - f == 2 then
    cattable = integer(1, -3, (select(n - 2, ...)), true)
  end
  local ch = integer(1, -2, n > 1 and (select(n - 1, ...)) or nil, n > 1)
  checkrange(1, ch, "setcatcode", ALL)
  local val = integer(1, -1, n > 0 and (select(n, ...)) or nil, n > 0)
  checkrange(1, val, "setcatcode", 16)
  prim.set_catcode(cattable, ch, val, global)
end

function tex.getcatcode(...)
  local n, v, before = top(...)
  local ch = integer(1, -1, v, n > 0)
  local cattable
  if n >= 2 and type(before) == "number" then
    cattable = integer(1, -2, before, true)
  end
  checkrange(1, ch, "getcatcode", ALL)
  return prim.get_catcode(cattable, ch)
end

local function codevalues(depth, name, count, f, ...)
  local v = select(f, ...)
  local values = {}
  if type(v) == "number" then
    for i = 1, count do
      values[i] = integer(depth + 1, f + i - 1, (select(f + i - 1, ...)), select("#", ...) >= f + i - 1)
    end
  elseif type(v) == "table" then
    for i = 1, count do
      values[i] = integer(depth + 1, -1, rawget(v, i), true)
    end
  else
    error("Bad arguments for tex." .. name .. "()", 2 + depth)
  end
  return values
end

local function mathsetter(name, count, limits, set)
  return function(...)
    local f = 1
    local global = false
    if (...) == "global" then
      global = true
      f = 2
    end
    local ch = integer(1, f, (select(f, ...)), select("#", ...) >= f)
    checkrange(1, ch, name, ALL)
    local values = codevalues(1, name, count, f + 1, ...)
    for i = 1, count do
      checkrange(1, values[i], name, limits[i])
    end
    set(ch, global, unpack(values, 1, count))
  end
end

tex.setmathcode = mathsetter("setmathcode", 3, { 8, 256, ALL }, function(ch, global, ...)
  prim.set_mathcode(ch, global, ...)
end)
tex.setdelcode = mathsetter("setdelcode", 4, { 256, ALL, 256, ALL }, function(ch, global, ...)
  prim.set_delcode(ch, global, ...)
end)

local function mathgetter(name, get, astable)
  return function(...)
    local n, v = top(...)
    local ch = integer(1, -1, v, n > 0)
    checkrange(1, ch, name, ALL)
    if astable then
      return { get(ch) }
    end
    return get(ch)
  end
end

tex.getmathcode = mathgetter("getmathcode", prim.get_mathcode, true)
tex.getmathcodes = mathgetter("getmathcodes", prim.get_mathcode, false)
tex.getdelcode = mathgetter("getdelcode", prim.get_delcode, true)
tex.getdelcodes = mathgetter("getdelcodes", prim.get_delcode, false)

-- Internal parameters by name.

gettex = function(...)
  local n = select("#", ...)
  local t = n
  local b
  if t > 1 and type((select(t, ...))) == "boolean" then
    b = select(t, ...)
    t = t - 1
  end
  local st
  if t > 0 then
    st = select(t, ...)
  end
  if type(st) == "string" then
    local first = ...
    local r = pack(prim.get(st, b, type(first) == "number" and int(first) or 0))
    if r[1] then
      return unpack(r, 2, r.n)
    end
  end
  if t == 2 and type((select(2, ...))) == "string" then
    local a, k = ...
    if type(a) == "table" then
      return rawget(a, k)
    end
    return nil
  end
  if n > 0 then
    return (select(n, ...))
  end
end

local function settex(...)
  local i = select("#", ...)
  local st
  if i > 1 then
    st = select(i - 1, ...)
  end
  local v
  if i > 0 then
    v = select(i, ...)
  end
  local holder
  if i > 2 then
    holder = select(i - 2, ...)
  end
  if type(st) == "string" then
    local kind = prim.set_kind(st)
    local tv = type(v)
    if kind == "prevdepth" then
      if tv == "number" then
        prim.set_aux(kind, round(v))
      elseif tv == "string" then
        prim.set_aux(kind, dimen(1, v))
      else
        error("unsupported value type", 2)
      end
      return
    elseif kind == "prevgraf" or kind == "spacefactor" then
      if tv ~= "number" then
        error("unsupported value type", 2)
      end
      prim.set_aux(kind, kind == "prevgraf" and int(v) or round(v))
      return
    end
    local global = i == 3 and (...) == "global"
    if kind == "int" then
      if tv ~= "number" then
        error("unsupported value type", 2)
      end
      prim.set(st, global, int(v))
      return
    elseif kind == "dimen" then
      local j
      if tv == "number" then
        j = round(v)
      elseif tv == "string" then
        j = dimen(1, v)
      else
        error("unsupported value type", 2)
      end
      prim.set(st, global, j)
      return
    elseif kind == "glue" then
      if tv == "number" then
        prim.set(st, global, round(v), 0, 0, 0, 0)
      else
        local spec = prim.glue_spec(v)
        if not spec then
          C.argerror(1, i, "node expected")
        end
        prim.set(st, global, unpack(spec))
      end
      return
    elseif kind == "toks" then
      if tv ~= "string" then
        error("unsupported value type", 2)
      end
      prim.set(st, global, v)
      return
    end
  end
  if type(holder) == "table" then
    rawset(holder, st, v)
  end
end

tex.get = gettex
tex.set = settex

-- Conversions.

local function converter(name)
  return function(...)
    return prim.convert(name, int((...)))
  end
end

tex.fontname = converter("fontname")
tex.fontidentifier = converter("fontidentifier")
tex.uniformdeviate = converter("uniformdeviate")
tex.number = converter("number")
tex.romannumeral = converter("romannumeral")

-- LuaTeX tests abs() of the number as a C int, which never exceeds infinity, so the result is
-- always the floor as a Lua integer, and what the processor gives when it does not fit.
local function rounded(m)
  return tointeger(floor(m)) or mininteger
end

function tex.round(...)
  local m = tonumber((...)) or 0
  return rounded(m + 0.5)
end

function tex.scale(...)
  local first, second = ...
  local delta = checknumber(1, 2, second, select("#", ...) > 1)
  if type(first) == "table" then
    local result = {}
    for k, v in next, first do
      if type(k) == "number" then
        result[k] = rounded((tonumber(v) or 0) * delta + 0.5)
      else
        result[k] = v
      end
    end
    return result
  elseif type(first) == "number" then
    return rounded(first * delta + 0.5)
  end
  return nil
end

function tex.badness(...)
  local t, s = ...
  return prim.badness(int(t), int(s))
end

function tex.init_rand(...)
  if type((...)) ~= "number" then
    error("argument must be a number", 2)
  end
  prim.init_rand(round((...)))
end

function tex.uniform_rand(...)
  if type((...)) ~= "number" then
    error("argument must be a number", 2)
  end
  return prim.uniform_rand(round((...)))
end

function tex.normal_rand()
  return prim.normal_rand()
end

function tex.lua_math_randomseed(...)
  prim.init_rand(int(checknumber(1, 1, (...), select("#", ...) > 0)))
end

function tex.lua_math_random(...)
  local n = select("#", ...)
  local r = prim.uniform_rand(0x7fffffff)
  r = (r >= 0 and r or -r) / 0x7fffffff
  if n == 0 then
    return r
  elseif n == 1 then
    local u = checknumber(1, 1, (...), true)
    if not (1.0 <= u) then
      C.argerror(1, 1, "interval is empty")
    end
    return floor(r * u) + 1.0
  elseif n == 2 then
    local l = checknumber(1, 1, (...), true)
    local u = checknumber(1, 2, (select(2, ...)), true)
    if not (l <= u) then
      C.argerror(1, 2, "interval is empty")
    end
    return floor(r * (u - l + 1)) + (l + 0.0)
  end
  error("wrong number of arguments", 2)
end

-- Primitives and the hash.

function tex.primitives()
  return prim.primitives()
end

function tex.extraprimitives(...)
  local sets = {}
  for i = 1, select("#", ...) do
    local s = select(i, ...)
    if type(s) == "string" then
      sets[#sets + 1] = s
    end
  end
  return prim.extraprimitives(select("#", ...), unpack(sets))
end

function tex.enableprimitives(...)
  if select("#", ...) ~= 2 then
    error("wrong number of arguments", 2)
  end
  local prefix, names = ...
  prefix = cstring(checkstring(1, 1, prefix, true))
  if type(names) ~= "table" then
    error("Expected an array of names as second argument", 2)
  end
  local list, i = {}, 1
  while type(rawget(names, i)) == "string" do
    list[i] = cstring(rawget(names, i))
    i = i + 1
  end
  prim.enableprimitives(prefix, list)
end

function tex.hashtokens()
  return prim.hashtokens()
end

function tex.definefont(...)
  local i, global = 1, false
  if select("#", ...) == 3 and type((...)) == "boolean" then
    global = ...
    i = 2
  end
  local csname = checkstring(1, i, (select(i, ...)), select("#", ...) >= i)
  local f = integer(1, i + 1, (select(i + 1, ...)), select("#", ...) > i)
  prim.definefont(csname, f, global)
end

-- Running TeX from Lua.

function tex.run()
  prim.run()
end

function tex.finish()
  prim.finish()
end

function tex.show_context()
  prim.show_context()
end

function tex.runtoks(...)
  local first, force, grouped = ...
  if type(first) == "function" then
    local index = #locals + 1
    locals[index] = first
    local failure = prim.runtoks_function(index)
    locals[index] = nil
    if failure then
      error(failure, 0)
    end
    return
  end
  local k = itemindex(1, "toks", first, 1)
  if k < 0 or k > 65535 then
    error("incorrect index specification for tex.gettoks()", 2)
  end
  prim.runtoks(k, force and true or false, grouped and true or false)
end

function tex.quittoks()
  prim.quittoks()
end

function tex.forcehmode(...)
  local indent = ...
  prim.forcehmode(type(indent) ~= "boolean" or indent)
end

function tex.getlocallevel()
  return prim.getlocallevel()
end

function tex.getpagestate()
  return prim.getpagestate()
end

function tex.getmodevalues()
  return { [0] = "unset", [1] = "vertical", [127] = "horizontal", [253] = "math" }
end

function tex.triggerbuildpage()
  prim.triggerbuildpage()
end

function tex.resetparagraph()
  prim.resetparagraph()
end

function tex.shipout(...)
  local message = prim.shipout(checkbox(1, "shipout", (...)))
  if message then
    error(message, 2)
  end
end

function tex.linebreak(...)
  local message = prim.linebreak(...)
  if message then
    error(message, 2)
  end
end

local function needsnodes(name)
  return function()
    error("tex." .. name .. " needs the node library", 2)
  end
end

tex.saveboxresource = needsnodes("saveboxresource")
tex.useboxresource = needsnodes("useboxresource")
tex.getboxresourcedimensions = needsnodes("getboxresourcedimensions")
tex.getboxresourcebox = needsnodes("getboxresourcebox")

-- Math parameters.

function tex.setmath(...)
  local n = select("#", ...)
  if n == 3 or n == 4 then
    local global = n == 4 and (...) == "global"
    local name = checkstring(1, n - 2, (select(n - 2, ...)), true)
    local style = checkstring(1, n - 1, (select(n - 1, ...)), true)
    local v = select(n, ...)
    local status, message = prim.setmath(name, style, global, type(v) == "number" and round(v) or v)
    if status == "option" then
      C.argerror(1, message == name and n - 2 or n - 1, "invalid option '" .. message .. "'")
    elseif status == "error" then
      error(message, 2)
    end
  end
end

function tex.getmath(...)
  if select("#", ...) ~= 2 then
    return nil
  end
  local name = checkstring(1, 1, (...), true)
  local style = checkstring(1, 2, (select(2, ...)), true)
  local status, value = prim.getmath(name, style)
  if status == "option" then
    C.argerror(1, value == name and 1 or 2, "invalid option '" .. value .. "'")
  end
  return value
end

-- SyncTeX: recorded, never written.

local synctex = { mode = 0, tag = 0, line = 0, nofiles = 0 }

function tex.set_synctex_mode(...) synctex.mode = int((...)) end
function tex.get_synctex_mode() return synctex.mode end
function tex.set_synctex_tag(...) synctex.tag = int((...)) end
function tex.get_synctex_tag() return synctex.tag end
function tex.force_synctex_tag(...) synctex.tag = int((...)) end
function tex.set_synctex_line(...) synctex.line = int((...)) end
function tex.get_synctex_line() return synctex.line end
function tex.force_synctex_line(...) synctex.line = int((...)) end
function tex.set_synctex_no_files(...) synctex.nofiles = int((...)) end

-- The semantic nest and the special lists.

function tex.getnest(...)
  local n, v = top(...)
  local p = -1
  if n == 0 then
    p = prim.nest_ptr()
  elseif type(v) == "number" then
    local ptr = int(v)
    if ptr >= 0 and ptr <= prim.nest_ptr() then
      p = ptr
    end
  elseif type(v) == "string" then
    if v == "top" then
      p = prim.nest_ptr()
    elseif v == "ptr" then
      return prim.nest_ptr()
    end
  end
  if p > -1 then
    return prim.nest(p)
  end
  return nil
end

function tex.setnest()
  error("You can't modify the semantic nest array directly", 2)
end

function tex.getlist(...)
  local n, v = top(...)
  if type(v) == "string" then
    return prim.get_list(v)
  end
  return nil
end

function tex.setlist(...)
  local at = type((...)) == "table" and 2 or 1
  local name = select(at, ...)
  if type(name) == "string" then
    local message = prim.set_list(name, (select(at + 1, ...)))
    if message then
      error(message, 2)
    end
  end
end

-- The tables that read and write through the functions above.

local function maketable(name, getter, setter)
  tex[name] = setmetatable({}, {
    __name = "tex." .. name, __index = tex[getter], __newindex = tex[setter],
  })
end

maketable("attribute", "getattribute", "setattribute")
maketable("skip", "getskip", "setskip")
maketable("glue", "getglue", "setglue")
maketable("muskip", "getmuskip", "setmuskip")
maketable("muglue", "getmuglue", "setmuglue")
maketable("dimen", "getdimen", "setdimen")
maketable("count", "getcount", "setcount")
maketable("toks", "gettoks", "settoks")
maketable("box", "getbox", "setbox")
maketable("sfcode", "getsfcode", "setsfcode")
maketable("lccode", "getlccode", "setlccode")
maketable("uccode", "getuccode", "setuccode")
maketable("catcode", "getcatcode", "setcatcode")
maketable("mathcode", "getmathcode", "setmathcode")
maketable("delcode", "getdelcode", "setdelcode")
maketable("lists", "getlist", "setlist")
maketable("nest", "getnest", "setnest")

setmetatable(tex, { __name = "tex.meta", __index = gettex, __newindex = settex })
