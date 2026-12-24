-- One line per name that is reachable from the globals, package.loaded, package.preload, the
-- metatables of luaL_newmetatable and package.searchers. `census.lua FILE` writes to FILE.

local getinfo, getmeta = debug.getinfo, debug.getmetatable
local type, tostring, next, rawget = type, tostring, next, rawget

local out = {}
local function add(name, v)
  local kind = type(v)
  if kind == "number" then
    kind = math.type(v)
  end
  out[#out + 1] = name .. " " .. kind
end

local seen = {}

local walk
local function visit(name, v)
  add(name, v)
  if type(v) == "table" and not seen[v] then
    seen[v] = name
    walk(name, v)
  end
  if type(v) == "table" or type(v) == "userdata" then
    local mt = getmeta(v)
    if mt and not seen[mt] then
      visit(name .. "<meta>", mt)
    end
  end
end

function walk(prefix, t)
  local keys = {}
  for k in next, t do
    if type(k) == "string" then
      keys[#keys + 1] = k
    elseif math.type(k) == "integer" and k > 0 and k < 10 then
      keys[#keys + 1] = k
    end
  end
  table.sort(keys, function(a, b) return tostring(a) < tostring(b) end)
  for _, k in ipairs(keys) do
    visit(prefix .. "." .. tostring(k), rawget(t, k))
  end
end

local environment, arguments = os.env, arg
seen[environment], seen[arguments] = "os.env", "arg"
seen[package.loaded], seen[package.preload] = "package.loaded", "package.preload"
seen[_G] = "_G"
walk("_G", _G)
walk("package.loaded", package.loaded)
walk("package.preload", package.preload)
visit("string<meta>", getmeta(""))
local registry, kinds = debug.getregistry(), {}
for k, v in next, registry do
  if type(k) == "string" and k:sub(1, 1) ~= "_" and type(v) == "table" and not k:find("^lisptex%.") then
    kinds[#kinds + 1] = k
  end
end
table.sort(kinds)
for _, k in ipairs(kinds) do
  visit("registry[" .. k .. "]", registry[k])
end

table.sort(out)
local f = assert(io.open(arg[1], "w"))
f:write(table.concat(out, "\n"), "\n")
f:close()
