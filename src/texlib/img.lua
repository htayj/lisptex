-- limglib.c

local support, prim, C = ...

local type, select, error, tostring, rawlen, rawget, getmetatable =
  type, select, error, tostring, rawlen, rawget, getmetatable
local next = next

img = {}
package.loaded.img = img

local fields = { "attribute_list", "bbox", "colordepth", "colorspace", "depth", "filename",
                 "filepath", "height", "imagetype", "index", "keepopen", "objnum", "pagebox",
                 "page", "pages", "ref_count", "rotation", "stream", "transform",
                 "visiblefilename", "width", "xres", "xsize", "yres", "ysize" }
local types = { [0] = "none", "pdf", "png", "jpg", "jp2", "jbig2", "stream", "memstream" }
local boxes = { "none", "media", "crop", "bleed", "trim", "art" }

local function copy(t, first)
  local c = {}
  for i = first, rawlen(t) do
    c[i] = t[i]
  end
  return c
end

function img.fields() return copy(fields, 1) end
function img.keys() return copy(fields, 1) end
function img.types() return copy(types, 0) end
function img.boxes() return copy(boxes, 1) end

local meta = getmetatable(prim.prototype())

-- LuaTeX holds a registry reference for every image object until it is collected.
local held = setmetatable({}, { __mode = "k" })

local function hold(a)
  local reference = prim.hold()
  held[a] = setmetatable({}, { __gc = function() prim.release(reference) end })
  return a
end

local function isimage(v)
  return type(v) == "userdata" and getmetatable(v) == meta
end

-- dimen_to_number
local function dimension(s, level)
  local value, message = prim.dimen(s)
  if message then
    error(message, level + 1)
  end
  return value
end

local readonly = { filename = true, visiblefilename = true, userpassword = true,
                   ownerpassword = true, attr = true, page = true, colorspace = true,
                   pagebox = true, keepopen = true, bbox = true }

-- lua_to_image: LEVEL is where an error is reported.
local function set(a, key, v, level)
  local t = type(v)
  if type(key) == "number" then
    key = tostring(key)
  end
  if type(key) ~= "string" then
    return
  end
  if key == "width" or key == "height" or key == "depth" then
    if t == "nil" then
      prim.set(a, key, nil)
    elseif t == "number" then
      prim.set(a, key, C.round(v))
    elseif t == "string" then
      prim.set(a, key, dimension(v, level))
    else
      error("img." .. key .. " needs integer or nil value or dimension string", level)
    end
  elseif key == "transform" then
    if t == "number" then
      prim.set(a, key, C.int(v))
    else
      error("img.transform needs integer value", level)
    end
  elseif key == "nolength" or key == "notype" or key == "nobbox" then
    prim.set(a, key, v ~= nil and v ~= false)
  elseif key == "stream" then
    if prim.get(a, "rawfilename") ~= nil then
      error("img.stream can't be used with image.filename", level)
    elseif prim.readonly(a) then
      error("img.stream is now read-only", level)
    else
      prim.set(a, key, t == "string" and v or t == "number" and tostring(v) or "")
    end
  elseif readonly[key] then
    if prim.readonly(a) then
      error("img." .. key .. " is now read-only", level)
    end
    local stream = prim.get(a, "imagetype") == "stream"
    if key == "filename" then
      if stream then
      elseif t == "string" then
        prim.set(a, key, C.cstring(v))
      else
        error("img.filename needs string value", level)
      end
    elseif key == "visiblefilename" or key == "userpassword" or key == "ownerpassword" then
      if stream then
        prim.set(a, key, nil)
      elseif t == "string" then
        prim.set(a, key, C.cstring(v))
      else
        error("img." .. key .. " needs string value", level)
      end
    elseif key == "attr" then
      if t == "string" then
        prim.set(a, key, C.cstring(v))
      elseif t == "nil" then
        prim.set(a, key, nil)
      else
        error("img.attr needs string or nil value", level)
      end
    elseif key == "page" then
      if t == "string" then
        prim.set(a, "pagename", C.cstring(v))
      elseif t == "number" then
        prim.set(a, "page", C.int(v))
      else
        error("img.page needs integer or string value", level)
      end
    elseif key == "colorspace" then
      if t == "nil" then
        prim.set(a, key, 0)
      elseif t == "number" then
        prim.set(a, key, C.int(v))
      else
        error("img.colorspace needs integer or nil value", level)
      end
    elseif key == "pagebox" then
      if t == "nil" then
        prim.set(a, key, 1)
      elseif t == "number" then
        local i = C.int(v)
        prim.set(a, key, (i < 0 or i >= 6) and 1 or i)
      elseif t == "string" then
        local box = 1
        for i = 1, 6 do
          if boxes[i] == v then
            box = i - 1
            break
          end
        end
        prim.set(a, key, box)
      else
        error("img.pagebox needs string, number or nil value", level)
      end
    elseif key == "keepopen" then
      if t ~= "boolean" then
        error("img.bbox needs boolean value", level)
      end
      prim.set(a, key, v)
    elseif key == "bbox" then
      if t ~= "table" then
        error("img.bbox needs table value", level)
      elseif rawlen(v) ~= 4 then
        error("img.bbox table must have exactly 4 elements", level)
      end
      local box = {}
      for i = 1, 4 do
        local e = v[i]
        if type(e) == "number" then
          box[i] = C.round(e)
        elseif type(e) == "string" then
          box[i] = dimension(e, level)
        else
          error("img.bbox table needs integer value or dimension string elements", level)
        end
      end
      prim.setbbox(a, box[1], box[2], box[3], box[4])
    end
  end
end

local function checkimage(depth, arg, v, present)
  if not isimage(v) then
    C.userdata(depth + 1, arg, v, "image.meta", present)
  end
  return v
end

function meta.__index(a, key)
  checkimage(1, 1, a, true)
  if type(key) == "number" then
    key = tostring(key)
  end
  if type(key) ~= "string" then
    return nil
  end
  local v = prim.get(a, key)
  if key == "imagetype" then
    return v
  end
  return v
end

function meta.__newindex(a, key, v)
  checkimage(1, 1, a, true)
  set(a, key, v, 3)
end

function meta.__mul(a, b)
  local image, scale = a, b
  if type(a) == "number" then
    checkimage(1, 2, b, true)
    image, scale = b, a
  elseif type(b) ~= "number" then
    checkimage(1, 1, a, true)
  end
  if not isimage(image) then
    checkimage(1, 1, image, true)
  end
  local result, message = prim.copy(image, tonumber(scale) or 0)
  if message then
    error(message, 2)
  end
  return hold(result)
end

function meta.__tostring(a)
  checkimage(1, 1, a, true)
  return prim.tostring(a)
end

-- l_new_image; LEVEL is where an error is reported.
local function new(n, t, level)
  if n > 0 and type(t) ~= "table" then
    error("img.new needs table as optional argument", level)
  end
  local a = hold(prim.new())
  if n > 0 then
    for key, v in next, t do
      set(a, key, v, level + 1)
    end
  end
  return a
end

function img.new(...)
  local n = select("#", ...)
  local a
  if n == 0 then
    a = new(0, nil, 3)
  else
    a = new(n, (select(n, ...)), 3)
  end
  return a
end

function img.copy(...)
  if select("#", ...) ~= 1 then
    error("img.copy needs an image as argument", 2)
  end
  local a = ...
  if type(a) == "table" then
    local b = new(1, a, 3)
    return b
  end
  checkimage(1, 1, a, true)
  local result, message = prim.copy(a, 1.0)
  if message then
    error(message, 2)
  end
  return hold(result)
end

-- The image an argument stands for: itself, or a new one made from a table. DEPTH counts the
-- functions from the caller up to the function of the library.
local function argument(n, v, depth)
  if type(v) == "table" then
    local a = new(1, v, depth + 3)
    return a
  end
  if not isimage(v) then
    C.userdata(depth + 1, 1, v, "image.meta", n >= 1)
  end
  return v
end

function img.scan(...)
  if select("#", ...) ~= 1 then
    error("img.scan needs exactly 1 argument", 2)
  end
  local a = argument(1, (...), 1)
  prim.scan(a)
  return a
end

local function writeornode(what, kind, n, v)
  if n ~= 1 then
    error(what .. " expects an argument", 3)
  end
  local a = argument(n, v, 2)
  local result, message = prim.write(a, kind, what)
  if message then
    error(message, 3)
  end
  return result or a
end

function img.write(...)
  local a = writeornode("img.write()", "write", select("#", ...), (...))
  return a
end

function img.node(...)
  local number = writeornode("img.node()", "node", select("#", ...), (...))
  return node.direct.tonode(number)
end

function img.immediatewrite(...)
  prim.checkmode("img.immediatewrite")
  if prim.shipping() then
    error("img.immediatewrite can not be used with \\latelua", 2)
  end
  local a = writeornode("img.immediatewrite()", "immediate", select("#", ...), (...))
  return a
end

function img.immediatewriteobject(...)
  prim.checkmode("img.immediatewriteobject")
  if prim.shipping() then
    error("img.immediatewriteobject can not be used with \\latelua", 2)
  end
  if select("#", ...) ~= 2 then
    error("img.immediatewrite() expects two argument", 2)
  end
  local a, num = ...
  checkimage(1, 1, a, true)
  local k = prim.writeobject(a, C.int(num))
  return k
end
