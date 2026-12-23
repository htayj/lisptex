-- Loaded by both sides. A case is Lua source that calls `try` once per step; the transcript of the
-- results is what gets compared.

local pack, concat, sort, format = table.pack, table.concat, table.sort, string.format
local gsub, tostring, type, pcall, load, next = string.gsub, tostring, type, pcall, load, next
local mathtype, debugmeta = math.type, debug.getmetatable
local open, lfs = io.open, lfs

local directory

local function quote(s)
  s = gsub(s, directory, "<DIR>")
  -- Errors raised inside luatex-core.lua and its replacement carry different chunk names and lines.
  s = gsub(s, '%[string "%-%- luatex%-core[^\n]-"%]:%d+:', "<CORE>:")
  s = gsub(s, "%[lualibs core%]:%d+:", "<CORE>:")
  s = gsub(s, "0x%x%x%x%x%x%x%x+", "<ADDRESS>")
  return '"' .. gsub(s, '[%c"\\\127-\255]', function(c) return format("\\%03d", c:byte()) end) .. '"'
end

local function show(v, depth)
  local kind = type(v)
  if kind == "string" then
    return quote(v)
  elseif kind == "number" then
    if v ~= v then
      return "nan"
    end
    return mathtype(v) == "integer" and tostring(v) or format("%a", v)
  elseif kind == "table" then
    if depth > 6 then
      return "{...}"
    end
    local parts = {}
    for k, x in next, v do
      parts[#parts + 1] = "[" .. show(k, depth + 1) .. "]=" .. show(x, depth + 1)
    end
    sort(parts)
    return "{" .. concat(parts, ",") .. "}"
  elseif kind == "userdata" then
    local mt = debugmeta(v)
    return "<" .. tostring(mt and mt.__name or kind) .. ">"
  elseif kind == "nil" or kind == "boolean" then
    return tostring(v)
  end
  return "<" .. kind .. ">"
end

local function showall(r, from)
  local parts = {}
  for i = from, r.n do
    parts[#parts + 1] = show(r[i], 0)
  end
  return concat(parts, " ")
end

local helpers = {}

function helpers.drain(iterator, state, control)
  if type(iterator) ~= "function" then
    return iterator, state, control
  end
  local out = {}
  for i = 1, 400 do
    local r = pack(iterator(state, control))
    if r[1] == nil then
      out[#out + 1] = "end:" .. r.n
      break
    end
    out[#out + 1] = showall(r, 1)
    control = r[1]
  end
  return concat(out, "; ")
end

function helpers.contents(name)
  local f = open(name, "rb")
  if f then
    local s = f:read("a")
    f:close()
    return s
  end
end

function helpers.write(name, s)
  local f = open(name, "wb")
  f:write(s)
  f:close()
end

return function(source, cwd)
  directory = gsub(cwd, "%p", "%%%0")
  assert(lfs.chdir(cwd))
  local out = {}
  local env = setmetatable({}, { __index = _G })
  for k, v in next, helpers do
    env[k] = v
  end
  env.try = function(f)
    local r = pack(pcall(f))
    out[#out + 1] = (r[1] and "ok " or "error ") .. showall(r, 2)
  end
  env.pack = pack
  local chunk, message = load(source, "=case", "t", env)
  if not chunk then
    return "cannot load: " .. message
  end
  local ok, message = pcall(chunk)
  if not ok then
    out[#out + 1] = "stopped " .. show(message, 0)
  end
  return concat(out, "\n")
end
