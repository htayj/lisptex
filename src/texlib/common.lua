-- What ltexlib.c and its neighbours share: lauxlib's argument checks with their messages, and
-- the conversions of lua_tointeger and lua_roundnumber to a C int. DEPTH is the number of frames
-- from the checker up to the library function the message names; 1 when that function calls it.

local getinfo, getmetatable = debug and debug.getinfo, debug and debug.getmetatable or getmetatable
local type, select, tostring, tonumber, rawget, rawequal, next, error =
  type, select, tostring, tonumber, rawget, rawequal, next, error
local floor, tointeger = math.floor, math.tointeger
local loaded = package.loaded

local C = {}

local function globalname(f)
  for lib, t in next, loaded do
    if type(lib) == "string" and type(t) == "table" then
      for name, v in next, t do
        if rawequal(v, f) and type(name) == "string" then
          return lib == "_G" and name or lib .. "." .. name
        end
      end
    end
  end
end

local function fail(depth, arg, message)
  local info = getinfo and getinfo(2 + depth, "nf") or {}
  if info.namewhat == "method" then
    arg = arg - 1
    if arg == 0 then
      error(("calling '%s' on bad self (%s)"):format(info.name, message), 3 + depth)
    end
  end
  local name = info.name or (info.func and globalname(info.func)) or "?"
  error(("bad argument #%d to '%s' (%s)"):format(arg, name, message), 3 + depth)
end

local function typename(v)
  local mt = getmetatable(v)
  local name = type(mt) == "table" and rawget(mt, "__name")
  return type(name) == "string" and name or type(v)
end

local function mismatch(expected, present, v)
  return expected .. " expected, got " .. (present and typename(v) or "no value")
end

function C.argerror(depth, arg, message)
  fail(depth, arg, message)
end

-- luaL_checkinteger of V, the argument numbered ARG; PRESENT is false past the last argument.
function C.integer(depth, arg, v, present)
  local n = type(v) == "string" and tonumber(v) or v
  n = type(n) == "number" and tointeger(n)
  if n then
    return n
  elseif type(v) == "number" or type(v) == "string" and tonumber(v) then
    fail(depth, arg, "number has no integer representation")
  end
  fail(depth, arg, mismatch("number", present ~= false, v))
end

function C.optinteger(depth, arg, v, default)
  if v == nil then
    return default
  end
  return C.integer(depth + 1, arg, v, true)
end

function C.number(depth, arg, v, present)
  local n = (type(v) == "number" or type(v) == "string") and tonumber(v)
  if n then
    return n
  end
  fail(depth, arg, mismatch("number", present ~= false, v))
end

function C.string(depth, arg, v, present)
  if type(v) == "string" then
    return v
  elseif type(v) == "number" then
    return tostring(v)
  end
  fail(depth, arg, mismatch("string", present ~= false, v))
end

function C.optstring(depth, arg, v, default)
  if v == nil then
    return default
  end
  return C.string(depth + 1, arg, v, true)
end

function C.userdata(depth, arg, v, name, present)
  local mt = getmetatable(v)
  if type(v) == "userdata" and type(mt) == "table" and rawget(mt, "__name") == name then
    return v
  end
  fail(depth, arg, mismatch(name, present ~= false, v))
end

-- luaL_error from a library function DEPTH frames up
function C.error(depth, message)
  error(message, 1 + depth)
end

-- lua_tointeger, then the conversion to a C int
function C.int(v)
  local n = type(v) == "string" and tonumber(v) or v
  n = n ~= nil and type(n) == "number" and tointeger(n) or 0
  return ((n + 0x80000000) & 0xFFFFFFFF) - 0x80000000
end

-- lua_roundnumber: (int) floor(lua_tonumber + 0.5)
function C.round(v)
  local n = (type(v) == "number" or type(v) == "string") and tonumber(v)
  if not n then
    return 0
  end
  n = floor(n + 0.5)
  if tointeger(n) == nil or n > 0x7FFFFFFF or n < -0x80000000 then
    return -0x80000000
  end
  return tointeger(n)
end

-- what C sees of a string it treats as NUL-terminated
function C.cstring(s)
  local nul = s:find("\0", 1, true)
  return nul and s:sub(1, nul - 1) or s
end

C.typename = typename

return C
