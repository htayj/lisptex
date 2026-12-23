-- luaL_traceback and LuaTeX's lua_traceback, for a state whose library functions are partly
-- written in Lua. Frames of those chunks are shown as the C functions they stand for.

local last

local function handler(msg)
  if last ~= nil and rawequal(msg, last) then
    return msg
  end
  local d = debug
  if type(d) ~= "table" then
    return msg
  end
  local f = d.traceback
  if type(f) ~= "function" then
    return msg
  end
  local traced = f(msg, 2)
  last = traced
  return traced
end

if type(debug) ~= "table" then
  return handler
end

local getinfo, original = debug.getinfo, debug.traceback
local loaded = package.loaded
local type, next, rawequal, tostring = type, next, rawequal, tostring
local find, sub, concat, tointeger = string.find, string.sub, table.concat, math.tointeger

local function hidden(source)
  return source == "=(lisptex-helpers)"
    or find(source, "^=%[lualibs ") or find(source, "^=%[luakpse ") or find(source, "^=%[texlib ")
end

local function findfield(t, f, level)
  if level == 0 or type(t) ~= "table" then
    return nil
  end
  for k, v in next, t do
    if type(k) == "string" then
      if rawequal(v, f) then
        return k
      end
      local inner = findfield(v, f, level - 1)
      if inner then
        return k .. "." .. inner
      end
    end
  end
end

local function funcname(info, c)
  local name = findfield(loaded, info.func, 2)
  if name then
    if sub(name, 1, 3) == "_G." then
      name = sub(name, 4)
    end
    return "function '" .. name .. "'"
  elseif info.namewhat ~= "" then
    return info.namewhat .. " '" .. info.name .. "'"
  elseif c then
    return "?"
  elseif info.what == "main" then
    return "main chunk"
  end
  return "function <" .. info.short_src .. ":" .. info.linedefined .. ">"
end

local tail = "\n\t(...tail calls...)"

local function traceback(...)
  local msg, level = ...
  if type(msg) == "thread" then
    return original(...)
  elseif msg ~= nil and type(msg) ~= "string" and type(msg) ~= "number" then
    return msg
  end
  level = (level == nil and 1 or tointeger(level) or 1) + 1
  local frames, n = {}, 0
  while true do
    local info = getinfo(level, "Slntf")
    if not info then
      break
    end
    n = n + 1
    frames[n] = info
    level = level + 1
  end
  local lines, m, inrun = {}, 0, false
  for i = n, 1, -1 do
    local info = frames[i]
    if info.what == "C" or hidden(info.source) then
      if not inrun then
        m = m + 1
        lines[m] = "\n\t[C]: in " .. funcname(info, true) .. (info.istailcall and tail or "")
      end
      inrun = info.what ~= "C" or inrun
    else
      inrun = false
      local line = "\n\t" .. info.short_src .. ":"
      if info.currentline > 0 then
        line = line .. info.currentline .. ":"
      end
      m = m + 1
      lines[m] = line .. " in " .. funcname(info) .. (info.istailcall and tail or "")
    end
  end
  local out, k = { msg ~= nil and tostring(msg) .. "\n" or "", "stack traceback:" }, 2
  if m > 22 then
    for i = m, m - 9, -1 do
      k = k + 1
      out[k] = lines[i]
    end
    k = k + 1
    out[k] = "\n\t..."
    for i = 11, 1, -1 do
      k = k + 1
      out[k] = lines[i]
    end
  else
    for i = m, 1, -1 do
      k = k + 1
      out[k] = lines[i]
    end
  end
  return concat(out)
end

debug.traceback = traceback

return handler
