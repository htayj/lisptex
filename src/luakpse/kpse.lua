-- lkpselib.c

local support, host, metatable = ...

local type, select, next, tointeger = type, select, next, math.tointeger
local getmetatable = debug.getmetatable
local checkstring, optstring, integer = support.string, support.optstring, support.integer
local check, int, cstring = support.check, support.int, support.cstring

local formats = {}
for _, name in ipairs {
  "gf", "pk", "bitmap font", "tfm", "afm", "base", "bib", "bst", "cnf", "ls-R", "fmt", "map",
  "mem", "mf", "mfpool", "mft", "mp", "mppool", "MetaPost support", "ocp", "ofm", "opl", "otp",
  "ovf", "ovp", "graphic/figure", "tex", "TeX system documentation", "texpool",
  "TeX system sources", "PostScript header", "Troff fonts", "type1 fonts", "vf", "dvips config",
  "ist", "truetype fonts", "type42 fonts", "web2c files", "other text files",
  "other binary files", "misc fonts", "web", "cweb", "enc files", "cmap files",
  "subfont definition files", "opentype fonts", "pdftex config", "lig files", "texmfscripts",
  "lua", "font feature files", "cid maps", "mlbib", "mlbst", "clua" } do
  formats[name] = true
end

local unset = "Please call kpse.set_program_name() before using the library"

local function badoption(s)
  return "invalid option '" .. cstring(s) .. "'"
end

local function badself(...)
  local v = ...
  local kind = "no value"
  if select("#", ...) > 0 then
    local mt = getmetatable(v)
    kind = mt and type(mt.__name) == "string" and mt.__name or type(v)
  end
  return "luatex.kpathsea expected, got " .. kind
end

-- the optional arguments of find_file, read from the top of the stack down to `first`
local function findoptions(first, ...)
  local format, must = "tex", 0
  for i = select("#", ...), first, -1 do
    local v = select(i, ...)
    local kind = type(v)
    if kind == "boolean" then
      must = v and 1 or 0
    elseif kind == "number" then
      must = int(v)
    elseif kind == "string" then
      if not formats[cstring(v)] then
        return nil, i, badoption(v)
      end
      format = v
    end
  end
  return format, must
end

local function lookup(object, name, options)
  local format, path
  local dpi, all, must, subdirectories = 600, false, false, {}
  if type(options) == "table" then
    local v = options.format
    if type(v) == "string" then
      if not formats[cstring(v)] then
        return false, badoption(v)
      end
      format = v
    end
    v = options.dpi
    if type(v) == "number" then
      dpi = int(v)
    end
    v = options.path
    if type(v) == "string" then
      path = v
    end
    all = options.all == true
    must = options.mustexist == true
    v = options.subdir
    if type(v) == "table" then
      for _, s in next, v do
        if type(s) == "string" then
          subdirectories[#subdirectories + 1] = s
        end
      end
    elseif type(v) == "string" then
      subdirectories[1] = v
    end
  end
  return true, table.pack(host.lookup(object, name, format, dpi, path, all, must,
                                      table.unpack(subdirectories)))
end

local library, methods = {}, metatable

function library.set_program_name(...)
  local executable = checkstring(1, ...)
  local program = optstring(2, executable, ...)
  host.set_program_name(executable, program)
  local config = _G.texconfig
  if type(config) == "table" then
    rawset(config, "kpse_init", false)
  end
end

function library.new(...)
  local executable = checkstring(1, ...)
  local program = optstring(2, executable, ...)
  local instance = host.new(executable, program)
  return instance
end

function library.find_file(...)
  if not host.ready() then
    error(unset, 2)
  end
  local name = ...
  if type(name) ~= "string" then
    error("not a file name", 2)
  end
  local format, must, message = findoptions(2, ...)
  check(format, must, message)
  return (host.find_file(false, name, format, must))
end

function methods.find_file(...)
  local self = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  local name = checkstring(2, ...)
  local format, must, message = findoptions(3, ...)
  check(format, must, message)
  return (host.find_file(self, name, format, must))
end

function library.lookup(...)
  if not host.ready() then
    error(unset, 2)
  end
  local name = checkstring(1, ...)
  local ok, result = lookup(false, name, select(2, ...))
  check(ok, -1, result)
  return table.unpack(result, 1, result.n)
end

function methods.lookup(...)
  local self = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  local name = checkstring(2, ...)
  local ok, result = lookup(self, name, select(3, ...))
  check(ok, -1, result)
  return table.unpack(result, 1, result.n)
end

-- luaL_checkoption(L, -1, "tex", ...): the last argument, reported as argument -1
local function lastformat(...)
  local n = select("#", ...)
  -- with no argument, index -1 is the C function itself
  if n == 0 then
    return nil, "string expected, got function"
  end
  local v = select(n, ...)
  if v == nil then
    return "tex"
  elseif type(v) == "string" or type(v) == "number" then
    local name = cstring(tostring(v))
    if formats[name] then
      return name
    end
    return nil, badoption(name)
  end
  local mt = getmetatable(v)
  return nil, "string expected, got " .. (mt and type(mt.__name) == "string" and mt.__name or type(v))
end

function library.show_path(...)
  local format, message = lastformat(...)
  check(format, -1, message)
  if not host.ready() then
    error(unset, 2)
  end
  return (host.show_path(false, format))
end

function methods.show_path(...)
  local self = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  local format, message = lastformat(...)
  check(format, -1, message)
  return (host.show_path(self, format))
end

for _, name in ipairs { "in_name_ok", "in_name_ok_silent_extended", "out_name_ok",
                        "out_name_ok_silent_extended", "expand_path", "expand_braces",
                        "expand_var", "var_value", "readable_file" } do
  local primitive = host[name]
  library[name] = function(...)
    local argument = checkstring(1, ...)
    if not host.ready() then
      error(unset, 2)
    end
    return (primitive(false, argument))
  end
  methods[name] = function(...)
    local self = ...
    check(getmetatable(self) == metatable, 1, badself(...))
    local argument = checkstring(2, ...)
    return (primitive(self, argument))
  end
end

function library.init_prog(...)
  local prefix = checkstring(1, ...)
  local dpi = int(integer(2, ...))
  local mode = checkstring(3, ...)
  local fallback = optstring(4, nil, ...)
  if not host.ready() then
    error(unset, 2)
  end
  host.init_prog(false, prefix, dpi, mode, fallback)
end

function methods.init_prog(...)
  local self = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  local prefix = checkstring(2, ...)
  local dpi = int(integer(3, ...))
  local mode = checkstring(4, ...)
  local fallback = optstring(5, nil, ...)
  host.init_prog(self, prefix, dpi, mode, fallback)
end

local function version()
  return (host.version())
end

local function default_texmfcnf()
  return (host.default_texmfcnf())
end

local function recorder(primitive)
  return function(name)
    if type(name) == "string" or type(name) == "number" then
      primitive(cstring(tostring(name)))
    end
  end
end

local record_input, record_output = recorder(host.record_input_file), recorder(host.record_output_file)

for _, t in ipairs { library, methods } do
  t.version = version
  t.default_texmfcnf = default_texmfcnf
  t.record_input_file = record_input
  t.record_output_file = record_output
end

function library.check_permission(...)
  local command = checkstring(1, ...)
  local allowed, result = host.check_permission(cstring(command))
  return allowed, result
end

metatable.__index = metatable
_G.kpse = library
package.loaded.kpse = library
