-- llualib.c

local support, host, startupfile, functions = ...

local checkinteger, integerat = support.integer, support.integerat
local int, cstring = support.int, support.cstring
local dump, load, type, select = string.dump, load, type, select

lua = {}
package.loaded.lua = lua

-- Functions already loaded from (or since) a register, so that repeated access returns one closure.
local shadow = {}

function lua.getbytecode(...)
  local k = int((integerat(-1, math.max(select("#", ...), 1), ...)))
  if k < 0 then
    return nil
  end
  local f = shadow[k]
  if f == nil then
    local code = host.get_bytecode(k)
    if code then
      f = load(code, "bytecode")
      if not f then
        error("bad bytecode register", 2)
      end
      shadow[k] = f
    end
  end
  return f
end

function lua.setbytecode(...)
  local n, strip = select("#", ...), false
  if type((select(n > 0 and n or 1, ...))) == "boolean" then
    strip = select(n, ...)
    n = n - 1
  end
  local k = int((integerat(-2, math.max(n - 1, 1), ...)))
  local f = select(n, ...)
  if (k + 1) & 0xFFFFFFFF > 0x10000000 then
    error("value too large", 2)
  elseif k < 0 then
    error("negative values not allowed", 2)
  elseif f ~= nil and type(f) ~= "function" then
    error("unsupported type", 2)
  end
  shadow[k] = nil
  if f then
    local ok, code = pcall(dump, f, strip)
    host.set_bytecode(k, ok and code or "")
  else
    host.set_bytecode(k, nil)
  end
end

function lua.getluaname(...)
  local k = int((checkinteger(1, ...)))
  if k < 0 or k > 65535 then
    return nil
  end
  return host.get_name(k)
end

function lua.setluaname(...)
  if select("#", ...) == 2 then
    local k = int((checkinteger(1, ...)))
    local _, name = ...
    if k >= 0 and k <= 65535 then
      host.set_name(k, type(name) == "string" and cstring(name) or nil)
    end
  end
end

function lua.newtable(...)
  checkinteger(1, ...)
  checkinteger(2, ...)
  return {}
end

function lua.get_functions_table()
  return functions
end

function lua.getstacktop(...)
  return (select("#", ...))
end

function lua.getcalllevel()
  return host.call_level()
end

function lua.getcodepage()
  return false, false
end

lua.bytecode = setmetatable({}, {
  __name = "tex.bytecode", __index = lua.getbytecode, __newindex = lua.setbytecode,
})
lua.name = setmetatable({}, {
  __name = "tex.name", __index = lua.getluaname, __newindex = lua.setluaname,
})
lua.version = _VERSION
lua.startupfile = startupfile
