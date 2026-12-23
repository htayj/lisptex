-- lstrlibext.c

local support = ...

local string, byte, sub, find, char = string, string.byte, string.sub, string.find, string.char
local utf8char, unpack = utf8.char, table.unpack
local checkstring, optstring, tointeger = support.string, support.optstring, math.tointeger

local replacement = "\xEF\xBF\xBD"

function string.bytes(...)
  local s, i = checkstring(1, ...), 0
  return function()
    if i < #s then
      i = i + 1
      return (byte(s, i))
    end
  end
end

function string.bytepairs(...)
  local s, i = checkstring(1, ...), 0
  return function()
    if i < #s then
      local a, b = byte(s, i + 1, i + 2)
      i = i + 2
      return a, b
    end
  end
end

function string.characters(...)
  local s, i = checkstring(1, ...), 0
  return function()
    if i < #s then
      i = i + 1
      return sub(s, i, i)
    end
  end
end

function string.characterpairs(...)
  local s, i = checkstring(1, ...), 0
  return function()
    if i < #s then
      i = i + 2
      return sub(s, i - 1, i - 1), sub(s, i, i)
    end
  end
end

function string.utfcharacters(...)
  local s, i = checkstring(1, ...), 0
  return function()
    local size = #s
    if i >= size then
      return
    end
    local c = byte(s, i + 1)
    local follow
    if c < 0x80 then
      i = i + 1
      return char(c)
    elseif c & 0xE0 == 0xC0 then
      follow = 1
    elseif c & 0xF0 == 0xE0 then
      follow = 2
    elseif c & 0xF8 == 0xF0 then
      follow = 3
    else
      i = i + 1
      return replacement
    end
    if i + 1 + follow > size then
      i = size
      return replacement
    end
    for k = 1, follow do
      if byte(s, i + 1 + k) & 0xC0 ~= 0x80 then
        i = i + k
        return replacement
      end
    end
    i = i + 1 + follow
    return sub(s, i - follow, i)
  end
end

-- Follow bytes are only tested for >= 0x80, so lead bytes are accepted in follow position.
local function decode(s, i, size)
  local a = byte(s, i + 1)
  if a < 0x80 then
    return a, 1
  elseif a >= 0xF0 then
    if i + 3 < size then
      local b, c, d = byte(s, i + 2, i + 4)
      if b >= 0x80 and c >= 0x80 and d >= 0x80 then
        return (((a - 0xF0) * 64 + b - 128) * 64 + c - 128) * 64 + d - 128, 4
      end
    end
    return nil, 4
  elseif a >= 0xE0 then
    if i + 2 < size then
      local b, c = byte(s, i + 2, i + 3)
      if b >= 0x80 and c >= 0x80 then
        return ((a - 0xE0) * 64 + b - 128) * 64 + c - 128, 3
      end
    end
    return nil, 3
  elseif a >= 0xC0 then
    if i + 1 < size then
      local b = byte(s, i + 2)
      if b >= 0x80 then
        return (a - 0xC0) * 64 + b - 128, 2
      end
    end
    return nil, 2
  end
  return nil, 1
end

function string.utfvalues(...)
  local s, i = checkstring(1, ...), 0
  return function()
    if i < #s then
      local value, size = decode(s, i, #s)
      i = i + (value and size or 1)
      return value or 0xFFFD
    end
  end
end

local function lenient(s)
  return type(s) == "string" and s or type(s) == "number" and tostring(s) or ""
end

function string.utfvalue(s)
  s = lenient(s)
  local i, n, values = 0, 0, {}
  while i < #s do
    local value, size = decode(s, i, #s)
    if value then
      n = n + 1
      values[n] = value
    end
    i = i + size
  end
  return unpack(values, 1, n)
end

function string.utflength(s)
  s = lenient(s)
  local i, n = 0, 0
  while i < #s do
    local a = byte(s, i + 1)
    i = i + (a >= 0xF0 and 4 or a >= 0xE0 and 3 or a >= 0xC0 and 2 or 1)
    n = n + 1
  end
  return n
end

function string.utfcharacter(...)
  local parts = { ... }
  for i = 1, select("#", ...) do
    local v = parts[i]
    local c = (v ~= nil and tointeger(v) or 0) & 0xFFFFFFFF
    parts[i] = c <= 0x10FFFF and utf8char(c) or ""
  end
  return table.concat(parts)
end

function string.bytetable(...)
  local s, t = checkstring(1, ...), {}
  for i = 1, #s do
    t[i] = byte(s, i)
  end
  return t
end

function string.explode(...)
  local s = checkstring(1, ...)
  local joiner = select("#", ...) > 1 and optstring(2, " +", ...) or " +"
  local size = #s
  if size == 0 then
    return { s }
  end
  local t, n = {}, 0
  if joiner == "" or byte(joiner) == 0 then
    for i = 1, size do
      t[i] = sub(s, i, i)
    end
    return t
  end
  local separator, multiple = sub(joiner, 1, 1), sub(joiner, 2, 2) == "+"
  local start = 1
  if multiple then
    while sub(s, start, start) == separator do
      start = start + 1
    end
  end
  while true do
    local at = find(s, separator, start, true)
    if not at then
      break
    end
    n = n + 1
    t[n] = sub(s, start, at - 1)
    start = at + 1
    if multiple then
      while sub(s, start, start) == separator do
        start = start + 1
      end
    end
  end
  if not (multiple and start > size) then
    t[n + 1] = sub(s, start)
  end
  return t
end
