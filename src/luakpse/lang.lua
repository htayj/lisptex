-- llanglib.c

local support, host, metatable = ...

local type, select, tonumber, tointeger = type, select, tonumber, math.tointeger
local getmetatable = debug.getmetatable
local check, int, cstring = support.check, support.int, support.cstring

local function badself(...)
  local v = ...
  local kind = "no value"
  if select("#", ...) > 0 then
    local mt = getmetatable(v)
    kind = mt and type(mt.__name) == "string" and mt.__name or type(v)
  end
  return "luatex.lang expected, got " .. kind
end

local methods, library = {}, {}

function methods.id(...)
  local self = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  return (host.id(self))
end

for name, loader in pairs { patterns = "load_patterns", hyphenation = "load_hyphenation" } do
  local get, load = host[name], host[loader]
  local message = "lang." .. name .. "(): argument should be a string"
  methods[name] = function(...)
    local self, text = ...
    check(getmetatable(self) == metatable, 1, badself(...))
    if select("#", ...) == 1 then
      return (get(self))
    elseif type(text) ~= "string" then
      error(message, 2)
    end
    load(self, text)
  end
end

for _, name in ipairs { "clear_patterns", "clear_hyphenation" } do
  local clear = host[name]
  methods[name] = function(...)
    local self = ...
    check(getmetatable(self) == metatable, 1, badself(...))
    clear(self)
  end
end

local get, set = host.get_character, host.set_character
for which, name in ipairs { "prehyphenchar", "posthyphenchar", "preexhyphenchar",
                            "postexhyphenchar", "hyphenationmin" } do
  local message = "lang." .. name .. "(): argument should be a " ..
    (name == "hyphenationmin" and "number" or "character number")
  methods[name] = function(...)
    local self, value = ...
    check(getmetatable(self) == metatable, 1, badself(...))
    if select("#", ...) == 1 then
      return (get(self, which))
    elseif type(value) ~= "number" then
      error(message, 2)
    end
    set(self, which, int(value))
  end
end

function methods.sethjcode(...)
  local self, character, code = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  if type(character) ~= "number" then
    error("lang.sethjcode(): argument should be a character number", 2)
  end
  character = int(character)
  host.sethjcode(self, character, type(code) == "number" and int(code) or character)
end

function methods.gethjcode(...)
  local self, character = ...
  check(getmetatable(self) == metatable, 1, badself(...))
  if type(character) ~= "number" then
    error("lang.gethjcode(): argument should be a character number", 2)
  end
  return (host.gethjcode(self, int(character)))
end

for name, f in next, methods do
  library[name] = f
  metatable[name] = f
end
metatable.__index = metatable

function library.new(...)
  local language
  if select("#", ...) == 0 then
    language = host.new()
    if not language then
      error("lang.new(): no room for a new language", 2)
    end
  else
    local v = ...
    local id = int(tointeger(tonumber(v)) or 0)
    language = host.new(id)
    if not language then
      error(("lang.new(%d): undefined language"):format(id), 2)
    end
  end
  return language
end

function library.clean(...)
  local first, second = ...
  if type(first) == "string" then
    return (host.clean_current(first))
  end
  check(getmetatable(first) == metatable, 1, badself(...))
  if type(second) ~= "string" then
    error("lang.clean(): second argument should be a string", 2)
  end
  return (host.clean(first, second))
end

function library.hyphenate()
  error("lang.hyphenate(): the node library is not available", 2)
end

_G.lang = library
package.loaded.lang = library
