-- Argument checking with the messages, names and positions of lauxlib's luaL_check* functions.
-- Every checker must be called directly (not as a tail call) by the public function it serves:
-- `fail` finds that function and its caller at fixed stack levels.

local getinfo      = debug.getinfo
local getmetatable = debug.getmetatable
local tointeger    = math.tointeger
local iotype       = io.type
local loaded       = package.loaded

local function globalname(f)
  for lib, t in pairs(loaded) do
    if type(lib) == "string" and type(t) == "table" then
      for name, v in next, t do
        if rawequal(v, f) and type(name) == "string" then
          return lib == "_G" and name or lib .. "." .. name
        end
      end
    end
  end
end

local function fail(arg, message)
  local info = getinfo(3, "nf")
  if info.namewhat == "method" then
    arg = arg - 1
    if arg == 0 then
      error(("calling '%s' on bad self (%s)"):format(info.name, message), 4)
    end
  end
  local name = info.name or globalname(info.func) or "?"
  error(("bad argument #%d to '%s' (%s)"):format(arg, name, message), 4)
end

local function mismatch(expected, arg, ...)
  local actual
  if select("#", ...) < arg then
    actual = "no value"
  else
    local v = select(arg, ...)
    local mt = getmetatable(v)
    local name = type(mt) == "table" and rawget(mt, "__name")
    actual = type(name) == "string" and name or type(v)
  end
  return expected .. " expected, got " .. actual
end

local support = {}

function support.string(arg, ...)
  local v = select(arg, ...)
  if type(v) == "string" then
    return v
  elseif type(v) == "number" then
    return tostring(v)
  end
  fail(arg, mismatch("string", arg, ...))
end

function support.optstring(arg, default, ...)
  local v = select(arg, ...)
  if v == nil then
    return default
  elseif type(v) == "string" then
    return v
  elseif type(v) == "number" then
    return tostring(v)
  end
  fail(arg, mismatch("string", arg, ...))
end

function support.integer(arg, ...)
  local v = select(arg, ...)
  local n = v ~= nil and tointeger(v)
  if n then
    return n
  elseif type(v) == "number" or type(v) == "string" and tonumber(v) then
    fail(arg, "number has no integer representation")
  end
  fail(arg, mismatch("number", arg, ...))
end

-- For C code that addresses its argument from the top of the stack: `label` is that negative index.
function support.integerat(label, arg, ...)
  local v = select(arg, ...)
  local n = v ~= nil and tointeger(v)
  if n then
    return n
  elseif type(v) == "number" or type(v) == "string" and tonumber(v) then
    fail(label, "number has no integer representation")
  end
  fail(label, mismatch("number", arg, ...))
end

function support.number(arg, ...)
  local v = select(arg, ...)
  local n = (type(v) == "number" or type(v) == "string") and tonumber(v)
  if n then
    return n
  end
  fail(arg, mismatch("number", arg, ...))
end

function support.file(...)
  local f = ...
  local kind = iotype(f)
  if kind == "file" then
    return f
  elseif kind then
    error("attempt to use a closed file", 3)
  end
  fail(1, mismatch("FILE*", 1, ...))
end

function support.check(condition, arg, message)
  if not condition then
    fail(arg, message)
  end
end

-- lua_tointeger followed by a conversion to C int
function support.int(v)
  local n = v ~= nil and tointeger(v) or 0
  return ((n + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

-- what C code sees of a string it treats as NUL-terminated
function support.cstring(s)
  local nul = s:find("\0", 1, true)
  return nul and s:sub(1, nul - 1) or s
end

return support
