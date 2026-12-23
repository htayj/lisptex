-- liolibext.c

local support, host = ...

local byte, sub, find, strunpack = string.byte, string.sub, string.find, string.unpack
local checkstring, checkinteger, checkfile, int = support.string, support.integer, support.file, support.int
local methods = debug.getmetatable(io.stdout).__index
local fread, fseek = methods.read, methods.seek

fio, sio = {}, {}
package.loaded.fio, package.loaded.sio = fio, sio

local function cardinal(format)
  return function(s, at)
    return (strunpack(format, s, at))
  end
end

local function first(s, at)
  return byte(s, at)
end

local function fixed2(s, at)
  return strunpack(">I2", s, at) / 256.0
end

local function fixed4(s, at)
  return strunpack(">i4", s, at) / 65536.0
end

local function f2dot14(s, at)
  return strunpack(">i2", s, at) / 16384.0
end

local decoders = {
  { "readcardinal1",   1, first },
  { "readcardinal2",   2, cardinal(">I2") },
  { "readcardinal3",   3, cardinal(">I3") },
  { "readcardinal4",   4, cardinal(">i4") },
  { "readcardinal1le", 1, first },
  { "readcardinal2le", 2, cardinal("<I2") },
  { "readcardinal3le", 3, cardinal("<I3") },
  { "readcardinal4le", 4, cardinal("<i4") },
  { "readinteger1",    1, cardinal("i1") },
  { "readinteger2",    2, cardinal(">i2") },
  { "readinteger3",    3, cardinal(">i3") },
  { "readinteger4",    4, cardinal(">i4") },
  { "readinteger1le",  1, cardinal("i1") },
  { "readinteger2le",  2, cardinal("<i2") },
  { "readinteger3le",  3, cardinal("<i3") },
  { "readinteger4le",  4, cardinal("<i4") },
  { "readfixed2",      2, fixed2 },
  { "readfixed4",      4, fixed4 },
  { "read2dot14",      2, f2dot14 },
}

local byname = {}

for _, entry in ipairs(decoders) do
  local name, size, decode = entry[1], entry[2], entry[3]
  -- sio.readfixed2 wants four bytes to be left although it reads two.
  local needed = name == "readfixed2" and 4 or size
  byname[name] = decode
  fio[name] = function(...)
    local s = fread(checkfile(...), size)
    if s and #s == size then
      return decode(s, 1)
    end
    return nil
  end
  sio[name] = function(...)
    local s = checkstring(1, ...)
    local at = checkinteger(2, ...)
    if at >= 1 and at - 1 + needed <= #s then
      return decode(s, at)
    end
    return nil
  end
end

for _, kind in ipairs { "readcardinal", "readinteger" } do
  fio[kind .. "table"] = function(...)
    local f = checkfile(...)
    local _, n, size = ...
    n, size = int(n), int(size)
    local t, decode = {}, byname[kind .. size]
    if decode then
      for i = 1, n do
        local s = fread(f, size)
        if not s or #s < size then
          break
        end
        t[i] = decode(s, 1)
      end
    end
    return t
  end
  sio[kind .. "table"] = function(...)
    local s = checkstring(1, ...)
    local at = checkinteger(2, ...)
    local _, _, n, size = ...
    n, size = int(n), int(size)
    local t, decode = {}, byname[kind .. size]
    if decode and at >= 1 then
      for i = 1, n do
        if at - 1 + size > #s then
          break
        end
        t[i] = decode(s, at)
        at = at + size
      end
    end
    return t
  end
end

function fio.getposition(...)
  return (fseek(checkfile(...), "cur", 0))
end

local function moveto(f, position)
  if fseek(f, "set", position) then
    return 0
  end
  return nil
end

function fio.setposition(...)
  local f = checkfile(...)
  local _, position = ...
  return moveto(f, position ~= nil and math.tointeger(position) or 0)
end

function fio.skipposition(...)
  local f = checkfile(...)
  local _, distance = ...
  return moveto(f, (fseek(f, "cur", 0) or -1) + (distance ~= nil and math.tointeger(distance) or 0))
end

function fio.readbytes(...)
  local f = checkfile(...)
  local _, n = ...
  n = int(n)
  local s = n > 0 and fread(f, n)
  if s then
    return byte(s, 1, -1)
  end
end

function fio.readbytetable(...)
  local f = checkfile(...)
  local _, n = ...
  n = int(n)
  local s, t = n > 0 and fread(f, n) or "", {}
  for i = 1, #s do
    t[i] = byte(s, i)
  end
  return t
end

local function slice(s, at, n)
  local last = at - 1 + n
  if last >= #s or last < 0 then
    last = #s
  end
  return last
end

function sio.readbytes(...)
  local s = checkstring(1, ...)
  local at = checkinteger(2, ...)
  local _, _, n = ...
  if at >= 1 and at <= #s then
    return byte(s, at, slice(s, at, int(n)))
  end
end

function sio.readbytetable(...)
  local s = checkstring(1, ...)
  local at = checkinteger(2, ...)
  local _, _, n = ...
  if at < 1 or at > #s then
    return nil
  end
  local t = {}
  for i = at, slice(s, at, int(n)) do
    t[i - at + 1] = byte(s, i)
  end
  return t
end

function fio.readline(...)
  local f = checkfile(...)
  local line = fread(f, "L")
  if not line then
    return nil
  end
  local at = find(line, "\r", 1, true)
  if at then
    local rest = sub(line, byte(line, at + 1) == 10 and at + 2 or at + 1)
    if rest ~= "" and not fseek(f, "cur", -#rest) then
      host.unread(f, rest)
    end
    return sub(line, 1, at - 1)
  elseif byte(line, -1) == 10 then
    return sub(line, 1, -2)
  end
  return line
end
