-- lpdflib.c

local support, prim, C = ...

local type, select, error, tostring, rawget, rawlen = type, select, error, tostring, rawget, rawlen
local pack = table.pack

pdf = {}
package.loaded.pdf = pdf

local function isstring(v)
  local t = type(v)
  return t == "string" or t == "number"
end

local modes = { direct = true, page = true, text = true, raw = true, origin = true }

function pdf.print(...)
  local n = select("#", ...)
  local last = n > 0 and select(n, ...) or nil
  if n == 0 or not isstring(last) then
    error("no string to print", 2)
  end
  local mode = "origin"
  if n == 2 then
    local first = ...
    if type(first) ~= "string" or not modes[first] then
      error("invalid first argument for print literal mode", 2)
    end
    mode = first
  elseif n ~= 1 then
    error("invalid number of arguments", 2)
  end
  prim.print(mode, tostring(last))
end

-- The object number an argument list starts with, or a new object.
local function objectnumber(what, n, first, level)
  if n > 0 and type(first) == "number" then
    local k = C.int(first)
    if prim.objectinuse(k) then
      error(what .. " object in use", level)
    end
    return k, 2
  end
  return prim.newobject(), 1
end

-- ABANDON begins the object, which LuaTeX has done by the time it looks for the file.
local function readfile(what, name, level, abandon)
  local data, problem = prim.readfile(name)
  if not data then
    abandon()
    error(what .. " cannot " .. problem .. " input file", level)
  end
  return data
end

function pdf.immediateobj(...)
  local what = "pdf.immediateobj()"
  local n = select("#", ...)
  local a = pack(...)
  prim.checkmode("immediateobj()")
  if prim.shipping() then
    error("pdf.immediateobj() can not be used with \\latelua", 2)
  end
  local k, first = objectnumber(what, n, a[1], 3)
  prim.setlast("obj", k)
  local count = n - first + 1
  if count == 0 then
    error("pdf.immediateobj() needs at least one argument", 2)
  elseif count == 1 then
    if not isstring(a[first]) then
      error("pdf.immediateobj() 1st argument must be string", 2)
    end
    prim.writeraw(k, tostring(a[first]), true)
  elseif count <= 3 then
    if type(a[first]) ~= "string" then
      error("pdf.immediateobj() 1st argument must be string", 2)
    end
    if not isstring(a[first + 1]) then
      error("pdf.immediateobj() 2nd argument must be string", 2)
    end
    local kind, data = a[first], tostring(a[first + 1])
    if kind == "file" then
      if count == 3 then
        error("pdf.immediateobj() 3rd argument forbidden in file mode", 2)
      end
      prim.writeraw(k, readfile(what, data, 3, function() prim.writeraw(k, nil, true) end), true)
    else
      local attr
      if count == 3 then
        if not isstring(a[first + 2]) then
          error("pdf.immediateobj() 3rd argument must be string", 2)
        end
        attr = tostring(a[first + 2])
        if attr:sub(-1) ~= "\n" then
          attr = attr .. "\n"
        end
      end
      if kind == "streamfile" then
        data = readfile(what, data, 3, function() prim.writestream(k, attr, nil) end)
      elseif kind ~= "stream" then
        prim.writestream(k, attr, nil)
        error("pdf.immediateobj() invalid argument", 2)
      end
      prim.writestream(k, attr, data)
    end
  else
    error("pdf.immediateobj() allows max. 3 arguments", 2)
  end
  return k
end

local function tableobj(t)
  local kind = rawget(t, "type")
  if kind == nil then
    error("pdf.obj(): object \"type\" missing", 3)
  end
  if type(kind) ~= "string" then
    error("pdf.obj(): object \"type\" must be string", 3)
  end
  if kind ~= "raw" and kind ~= "stream" then
    error(("pdf.obj(): \"%s\" is not a valid object type"):format(kind), 3)
  end
  local immediate = rawget(t, "immediate")
  if immediate ~= nil and type(immediate) ~= "boolean" then
    error("pdf.obj(): \"immediate\" must be boolean", 3)
  end
  immediate = immediate and true or false
  local nolength = rawget(t, "nolength") == true
  local k = rawget(t, "objnum")
  if k ~= nil then
    if type(k) ~= "number" then
      error("pdf.obj(): \"objnum\" must be integer", 3)
    end
    k = C.int(k)
    if prim.objectinuse(k) then
      error("pdf.obj() object in use", 3)
    end
  else
    k = prim.newobject()
  end
  prim.setlast("obj", k)
  if not immediate then
    prim.initobject(k)
  end
  local attr = rawget(t, "attr")
  if attr ~= nil then
    if kind ~= "stream" then
      error("pdf.obj(): \"attr\" key not allowed for non-stream object", 3)
    end
    if not isstring(attr) then
      error("pdf.obj(): object \"attr\" must be string", 3)
    end
    attr = tostring(attr)
  end
  local level = rawget(t, "compresslevel")
  if level ~= nil then
    if kind == "raw" then
      error("pdf.obj(): \"compresslevel\" key not allowed for raw object", 3)
    end
    if type(level) ~= "number" then
      error("pdf.obj(): \"compresslevel\" must be integer", 3)
    end
    level = C.int(level)
    if level > 9 then
      error("pdf.obj(): \"compresslevel\" must be <= 9", 3)
    elseif level < 0 then
      error("pdf.obj(): \"compresslevel\" must be >= 0", 3)
    end
  end
  local compression = rawget(t, "objcompression")
  if compression ~= nil then
    if kind == "stream" then
      error("pdf.obj(): \"objcompression\" key not allowed for stream object", 3)
    end
    if type(compression) ~= "boolean" then
      error("pdf.obj(): \"objcompression\" must be boolean", 3)
    end
  end
  local string, file = rawget(t, "string"), rawget(t, "file")
  if string ~= nil and file ~= nil then
    error("pdf.obj(): \"string\" and \"file\" must not be given together", 3)
  end
  if string == nil and file == nil then
    error("pdf.obj(): no \"string\" or \"file\" given", 3)
  end
  local function abandon()
    if not immediate then
    elseif kind == "raw" then
      prim.writeraw(k, nil, compression ~= false)
    else
      prim.writestream(k, attr, nil, level, nolength and attr ~= nil, true)
    end
  end
  if string ~= nil then
    if not isstring(string) then
      abandon()
      error(("pdf.obj(): \"string\" must be string for %s object"):format(kind), 3)
    end
    string = tostring(string)
  elseif type(file) ~= "string" then
    abandon()
    error(("pdf.obj(): \"file\" name must be string for %s object"):format(kind), 3)
  end
  if immediate then
    local data = string or readfile("pdf.immediateobj()", file, 4, abandon)
    if kind == "raw" then
      prim.writeraw(k, data, compression ~= false)
    else
      prim.writestream(k, attr, data, level, nolength and attr ~= nil, true)
    end
  else
    prim.defineobject(k, string or file, kind == "stream", file ~= nil, attr, level,
                      compression)
  end
  return k
end

local function origobj(...)
  local n = select("#", ...)
  local a = pack(...)
  local k, first = objectnumber("pdf.obj()", n, a[1], 4)
  prim.setlast("obj", k)
  prim.initobject(k)
  local count = n - first + 1
  local stream, file, attr = false, false, nil
  if count == 0 then
    error("pdf.obj() needs at least one argument", 3)
  elseif count == 1 then
    if not isstring(a[first]) then
      error("pdf.obj() 1st argument must be string", 3)
    end
  elseif count <= 3 then
    if type(a[first]) ~= "string" then
      error("pdf.obj() 1st argument must be string", 3)
    end
    if not isstring(a[first + 1]) then
      error("pdf.obj() 2nd argument must be string", 3)
    end
    local kind = a[first]
    if kind == "file" then
      if count == 3 then
        error("pdf.obj() 3rd argument forbidden in file mode", 3)
      end
      file = true
    else
      if count == 3 then
        if not isstring(a[n]) then
          error("pdf.obj() 3rd argument must be string", 3)
        end
        attr = tostring(a[n])
        n = n - 1
      end
      if kind == "stream" then
        stream = true
      elseif kind == "streamfile" then
        stream, file = true, true
      else
        error("pdf.obj() invalid argument", 3)
      end
    end
  else
    error("pdf.obj() allows max. 3 arguments", 3)
  end
  local data = a[n]
  if isstring(data) then
    prim.defineobject(k, tostring(data), stream, file, attr)
  end
  return k
end

function pdf.obj(...)
  prim.header()
  local k
  if select("#", ...) == 1 and type((...)) == "table" then
    k = tableobj((...))
  else
    k = origobj(...)
  end
  return k
end

function pdf.refobj(...)
  if select("#", ...) ~= 1 then
    error("pdf.refobj() needs exactly 1 argument", 2)
  end
  prim.refobj(C.integer(1, 1, (...), true))
end

function pdf.reserveobj(...)
  local n = select("#", ...)
  if n == 0 then
    prim.setlast("obj", prim.newobject())
  elseif n == 1 then
    local kind = ...
    if type(kind) ~= "string" then
      error("pdf.reserveobj() optional argument must be string", 2)
    end
    if kind == "annot" then
      prim.setlast("annot", prim.newannot())
    else
      error("pdf.reserveobj() optional string must be \"annot\"", 2)
    end
  else
    error("pdf.reserveobj() allows max. 1 argument", 2)
  end
  return prim.maxobjnum()
end

function pdf.registerannot(...)
  if select("#", ...) ~= 1 then
    error("pdf.registerannot() needs exactly 1 argument", 2)
  end
  if not prim.shipping() then
    error("pdf.registerannot() can only be used in late lua", 2)
  end
  local i = C.integer(1, 1, (...), true)
  if i <= 0 then
    error("pdf.registerannot() can only register positive object numbers", 2)
  end
  prim.registerannot(i)
end

-- The strings of pdf.data.
local data = {}

for _, key in ipairs { "pageresources", "pageattributes", "pagesattributes", "catalog", "info",
                       "names", "trailer", "xformresources", "xformattributes", "trailerid" } do
  pdf["get" .. key] = function()
    return data[key]
  end
  pdf["set" .. key] = function(...)
    local v = select(select("#", ...), ...)
    if select("#", ...) > 0 and type(v) == "string" then
      data[key] = v
      prim.setdata(key, v)
    end
  end
end

local function number1(...)
  local v = ...
  if type(v) == "number" then
    return C.int(v)
  end
end

function pdf.getobjtype(...)
  local n = number1(...)
  return n and prim.objtype(n) or nil
end

function pdf.getmaxobjnum()
  return prim.maxobjnum()
end

function pdf.mapfile(...)
  local s = ...
  if type(s) == "string" then
    prim.mapitem(C.cstring(s), true)
  end
end

function pdf.mapline(...)
  local s = ...
  if type(s) == "string" then
    prim.mapitem(C.cstring(s), false)
  end
end

function pdf.getpos()
  return prim.getpos()
end

function pdf.gethpos()
  return (prim.getpos())
end

function pdf.getvpos()
  local _, v = prim.getpos()
  return v
end

function pdf.getmatrix()
  return prim.getmatrix()
end

function pdf.hasmatrix()
  return prim.hasmatrix()
end

for _, name in ipairs { "lastlink", "retval", "lastobj", "lastannot" } do
  pdf["get" .. name] = function()
    return prim.getlast(name)
  end
end

-- Integer \pdfvariables: the Lua name, the variable, and the range the setter clamps to.
local function integer(name, variable, low, high)
  pdf["get" .. name] = function()
    return prim.getvariable(variable)
  end
  pdf["set" .. name] = function(...)
    local c = number1(...)
    if c then
      if low and c < low then
        c = low
      elseif high and c > high then
        c = high
      end
      prim.setvariable(variable, c)
    end
  end
end

integer("compresslevel", "compresslevel", 0, 9)
integer("objcompresslevel", "objcompresslevel", 0, 9)
integer("recompress", "recompress", 0, 9)
integer("decimaldigits", "decimaldigits", 0)
integer("suppressoptionalinfo", "suppressoptionalinfo")
integer("gentounicode", "gentounicode")
integer("omitcidset", "omitcidset")
integer("omitcharset", "omitcharset")
integer("omitinfo", "omitinfodict")
integer("omitmediabox", "omitmediabox")
integer("omitprocset", "omitprocset")
integer("ptexprefix", "ptexprefix")
integer("imageresolution", "imageresolution")
integer("inclusionerrorlevel", "inclusionerrorlevel")
integer("ignoreunknownimages", "ignoreunknownimages")

function pdf.getpkresolution()
  return prim.getvariable("pkresolution"), prim.getvariable("pkfixeddpi")
end

function pdf.setpkresolution(...)
  local first, second = ...
  if type(first) == "number" then
    local c = C.int(first)
    if c < 72 then
      c = 72
    elseif c > 8000 then
      c = 8000
    end
    prim.setvariable("pkresolution", c)
  end
  if type(second) == "number" then
    prim.setvariable("pkfixeddpi", C.int(first))
  end
end

function pdf.setforcefile(...)
  prim.setforcefile((...) == true)
end

function pdf.getfontname(...)
  local c = number1(...)
  return c and prim.fontname(c) or nil
end

function pdf.getfontobjnum(...)
  local c = number1(...)
  return c and prim.fontobjnum(c) or nil
end

function pdf.getfontsize(...)
  local c = number1(...)
  return c and prim.fontsize(c) or nil
end

function pdf.getpageref(...)
  local c = number1(...)
  if c and c > 0 then
    return prim.pageref(c)
  end
  return nil
end

function pdf.getxformname(...)
  local c = number1(...)
  return c and prim.xformname(c) or nil
end

function pdf.getcreationdate()
  return prim.creationdate()
end

function pdf.getmajorversion()
  return prim.getvariable("majorversion")
end

function pdf.setmajorversion(...)
  local c = number1(...)
  if c and c >= 1 and c <= 2 then
    prim.setversion("major", c)
    prim.setvariable("majorversion", c)
  end
end

function pdf.getminorversion()
  return prim.getvariable("minorversion")
end

function pdf.setminorversion(...)
  local c = number1(...)
  if c and c >= 0 and c <= 9 then
    prim.setversion("minor", c)
    prim.setvariable("minorversion", c)
  end
end

local colormodes = { origin = 0, page = 1, direct = 2, raw = 3, text = 4 }

function pdf.newcolorstack(...)
  local s, l, start = ...
  if type(s) ~= "string" then
    error("pdf.newcolorstack() expects a string as first argument", 2)
  end
  local mode = 0
  if type(l) == "string" then
    mode = colormodes[l]
    if not mode then
      error("invalid literal mode in pdf.newcolorstack()", 2)
    end
  end
  return prim.newcolorstack(C.cstring(s), mode, start == true)
end

function pdf.setorigin(...)
  local h, v = ...
  local x, y = 0, 0
  if type(h) == "number" then
    x = C.round(h)
    y = type(v) == "number" and C.round(v) or x
  end
  prim.setvariable("horigin", x)
  prim.setvariable("vorigin", y)
end

function pdf.getorigin()
  return prim.getvariable("horigin"), prim.getvariable("vorigin")
end

for _, name in ipairs { "threadmargin", "destmargin", "linkmargin", "xformmargin" } do
  pdf["set" .. name] = function(...)
    local v = ...
    if type(v) == "number" then
      prim.setvariable(name, C.round(v))
    end
  end
  pdf["get" .. name] = function()
    return prim.getvariable(name)
  end
end

function pdf.setfontattributes(...)
  local n = select("#", ...)
  local f = C.integer(1, n - 1, n >= 2 and (select(n - 1, ...)) or nil, n >= 2)
  local s = n >= 1 and select(n, ...) or nil
  if type(s) == "string" then
    prim.setfontattributes(f, C.cstring(s))
  end
end

function pdf.includechar(...)
  local f, c = ...
  f = C.int(f)
  if type(c) == "table" then
    for i = 1, rawlen(c) do
      prim.includechar(f, C.int(rawget(c, i)))
    end
  else
    prim.includechar(f, C.int(c))
  end
end

function pdf.includefont(...)
  prim.includefont(C.int((...)))
end

function pdf.includeimage(...)
  return prim.includeimage(C.int((...)))
end

function pdf.getnofobjects()
  return prim.nofobjects()
end

function pdf.settypeonewidemode(...)
  prim.settypeonewidemode(C.int((...)))
end

-- The functions of the tex library that make and use forms (ltexlib.c).

local function tonode(number)
  if number then
    return node.direct.tonode(number)
  end
end

function tex.saveboxresource(...)
  local box, attr, resources, immediate, kind, margin = ...
  return prim.saveboxresource(box, type(attr) == "string" and attr or nil,
                              type(resources) == "string" and resources or nil,
                              immediate == true, type(kind) == "number" and C.int(kind) or 0,
                              type(margin) == "number" and C.int(margin) or nil)
end

function tex.useboxresource(...)
  local index, width, height, depth = ...
  if type(index) ~= "number" then
    return nil, nil, nil, nil
  end
  local rule, w, h, d = prim.useboxresource(C.int(index),
                                            type(width) == "number" and C.round(width) or nil,
                                            type(height) == "number" and C.round(height) or nil,
                                            type(depth) == "number" and C.round(depth) or nil)
  return tonode(rule), w, h, d
end

function tex.getboxresourcedimensions(...)
  local index = ...
  if type(index) ~= "number" then
    return nil, nil, nil, nil
  end
  return prim.boxresourcedimensions(C.int(index))
end

function tex.getboxresourcebox(...)
  local index = ...
  return tonode(prim.boxresourcebox(type(index) == "number" and C.int(index) or 0))
end

pdf.maxobjnum = pdf.getmaxobjnum
pdf.pageref = pdf.getpageref
pdf.objtype = pdf.getobjtype
pdf.fontname = pdf.getfontname
pdf.fontobjnum = pdf.getfontobjnum
pdf.fontsize = pdf.getfontsize
pdf.xformname = pdf.getxformname
