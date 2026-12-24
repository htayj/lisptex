-- fonts.lua OUTPUT FONT...: read each font with luaotfload's reader, as luaotfload-tool loads it,
-- and write one canonical dump per font to OUTPUT/<index>.<stage>.

local output, files = arg[1], table.move(arg, 2, #arg, 1, {})

config = { lualibs = { verbose = false, prefer_merged = true, load_extended = true }, luaotfload = {} }
luaotfload = { fontloader = _G, log = { report = function() end } }
kpse.set_program_name("luatex")
require "lualibs"

local function dummy() end
local write, write_nl, saved = texio.write, texio.write_nl, utilities
texio.write, texio.write_nl = dummy, dummy
require "fontloader-basics-gen.lua"
texio.write, texio.write_nl = write, write_nl
utilities = saved
pdf = pdf or {}

for name in ("data-con font-ini font-con fonts-enc font-cid font-map font-oti font-otr font-ott "
          .. "font-cff font-ttf font-dsp font-oup font-onr font-def"):gmatch("%S+") do
  require("fontloader-" .. name)
end

local type, tostring, next, format = type, tostring, next, string.format
local mathtype, sort, concat = math.type, table.sort, table.concat

local rank = { number = 1, string = 2, boolean = 3 }

local function before(a, b)
  local x, y = rank[type(a)] or 4, rank[type(b)] or 4
  if x ~= y then
    return x < y
  elseif x < 3 then
    return a < b
  end
  return tostring(a) < tostring(b)
end

local function scalar(v)
  local kind = type(v)
  if kind == "number" then
    return mathtype(v) == "integer" and format("%d", v) or format("%.17g", v) .. "f"
  elseif kind == "string" then
    return format("%q", v)
  elseif kind == "boolean" or kind == "nil" then
    return tostring(v)
  end
  return "<" .. kind .. ">"
end

-- A table met again is written as the number of its first occurrence, so sharing is compared too.
local function dump(name, value)
  local f = assert(io.open(name, "wb"))
  local seen, count, buffer, n = {}, 0, {}, 0
  local function put(s)
    n = n + 1
    buffer[n] = s
    if n > 4000 then
      f:write(concat(buffer, "", 1, n))
      n = 0
    end
  end
  local function walk(v, indent)
    if type(v) ~= "table" then
      return put(scalar(v) .. "\n")
    elseif seen[v] then
      return put("@" .. seen[v] .. "\n")
    end
    count = count + 1
    seen[v] = count
    put("{\n")
    local keys = {}
    for k in next, v do
      keys[#keys + 1] = k
    end
    sort(keys, before)
    for i = 1, #keys do
      local k = keys[i]
      put(indent .. "[" .. scalar(k) .. "]=")
      walk(v[k], indent .. " ")
    end
  end
  walk(value, "")
  f:write(concat(buffer, "", 1, n))
  f:close()
end

local readers = fonts.handlers.otf.readers

for i, file in ipairs(files) do
  local function stage(name, value)
    dump(format("%s/%02d.%s", output, i, name), value)
  end
  local name, instance = file:match("^(.-)::(.*)$")
  name = name or file
  stage("info", readers.getinfo(name, { platformnames = true, rawfamilynames = true }))
  local data = readers.loadfont(name, 1, instance)
  stage("font", data)
  readers.compact(data)
  readers.rehash(data, "unicodes")
  readers.addunicodetable(data)
  stage("compact", data)
  readers.pack(data)
  readers.unpack(data)
  readers.expand(data)
  readers.addunicodetable(data)
  stage("expanded", data)
  stage("shapes", readers.loadshapes(name, 1, instance))
  stage("streams", readers.loadshapes(name, 1, instance, true))
end
