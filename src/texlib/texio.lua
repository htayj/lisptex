-- ltexiolib.c

local support, prim, C = ...

local type, select, error = type, select, error
local pack, unpack = table.pack, table.unpack

texio = {}
package.loaded.texio = texio

local function isstring(v)
  local t = type(v)
  return t == "string" or t == "number"
end

-- get_selector_value
local function target(v)
  local t = type(v)
  if t == "string" then
    if v == "log" or v == "term" then
      return v
    end
    return "term and log"
  elseif t == "number" then
    return C.int(v)
  end
  error("first argument is not 'term and log', 'term', 'log' or a number", 4)
end

local function write(newline, ...)
  local n = select("#", ...)
  local first = 1
  local where
  if prim.early() then
    where = "term and log"
    if n > 1 then
      where = target((...))
      first = 2
    end
    local strings = {}
    for i = first, n do
      local s = select(i, ...)
      if isstring(s) then
        strings[#strings + 1] = tostring(s)
      end
    end
    prim.write(newline, true, where, unpack(strings))
    return
  end
  if n == 0 or not isstring((select(n, ...))) then
    error("no string to print", 3)
  end
  if n > 1 then
    where = target((...))
    first = 2
  end
  local state = prim.begin(where)
  for i = first, n do
    local s = select(i, ...)
    if isstring(s) then
      prim.write(newline, false, nil, tostring(s))
    else
      error("argument is not a string", 3)
    end
  end
  prim.finish(state)
end

function texio.write(...)
  write(false, ...)
end

function texio.write_nl(...)
  write(true, ...)
end

function texio.setescape(...)
  local v = ...
  if type(v) == "boolean" then
    prim.setescape(v)
  else
    prim.setescape(C.int(v) ~= 0)
  end
end

function texio.closeinput()
  prim.closeinput()
end
