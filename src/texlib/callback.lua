-- lcallbacklib.c

local support, prim, C = ...

local type, select, ipairs = type, select, ipairs

callback = {}
package.loaded.callback = callback

local functions = prim.table()
local names = prim.names()
local ids = { [""] = 0 }
for id, name in ipairs(names) do
  ids[name] = id
end
local set = {}

function callback.register(...)
  local name, f = ...
  if type(name) ~= "string" then
    return nil, "Invalid arguments to callback.register, first argument must be string."
  end
  local kind = type(f)
  if select("#", ...) < 2 then
    return nil, "Invalid arguments to callback.register."
  end
  local id = ids[name]
  if not id then
    return nil, "No such callback exists."
  end
  if kind == "function" then
    set[name] = id
  elseif kind == "boolean" then
    set[name] = -1
  else
    set[name] = 0
  end
  prim.set(name, set[name])
  functions[name] = f
  return id
end

function callback.find(...)
  local name = ...
  if type(name) ~= "string" then
    return nil, "Invalid arguments to callback.find."
  end
  if not ids[name] then
    return nil, "No such callback exists."
  end
  return functions[name]
end

function callback.list()
  local list = {}
  for _, name in ipairs(names) do
    list[name] = (set[name] or 0) ~= 0
  end
  return list
end
