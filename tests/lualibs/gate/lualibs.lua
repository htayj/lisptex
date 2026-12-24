-- lualibs.lua OUTPUT MODE: load the lualibs files (MODE merged or separate) and list the names they
-- define or replace.

local output, mode = arg[1], arg[2]
local original, seen, out = {}, {}, {}

local function record(t, depth)
  if original[t] then
    return
  end
  local copy = {}
  original[t] = copy
  for k, v in next, t do
    copy[k] = v
    if type(v) == "table" and depth < 4 then
      record(v, depth + 1)
    end
  end
end
record(_G, 0)

config = { lualibs = { verbose = false, prefer_merged = mode == "merged", load_extended = true } }
kpse.set_program_name("luatex")
require "lualibs"

local function walk(prefix, t, depth)
  if seen[t] then
    return
  end
  seen[t] = true
  local before, keys = original[t] or {}, {}
  for k in next, t do
    if type(k) ~= "table" then
      keys[#keys + 1] = k
    end
  end
  table.sort(keys, function(a, b) return tostring(a) < tostring(b) end)
  for _, k in ipairs(keys) do
    local v = t[k]
    local kind = type(v)
    local name = prefix .. tostring(k)
    if before[k] == nil or not rawequal(before[k], v) then
      local value = ""
      if name == "math.initialseed" then
        value = " <RANDOM>"
      elseif kind == "number" or kind == "boolean" or kind == "string" then
        value = " " .. ("%q"):format(v):gsub("0x%x%x%x%x%x%x%x+", "<ADDRESS>")
      end
      out[#out + 1] = (before[k] == nil and "new " or "replaced ") .. name .. " " .. kind .. value
    end
    if kind == "table" and depth < 6 and name ~= "os.env" and name ~= "arg" then
      walk(name .. ".", v, depth + 1)
    end
  end
end
walk("", _G, 0)
table.sort(out)
local f = assert(io.open(output, "w"))
f:write(table.concat(out, "\n"), "\n")
f:close()
