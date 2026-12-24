-- setup_lua_path and the kpse searchers of luainit.c

local support, host = ...

local package, searchers = package, package.searchers
local checkstring = support.string
local pcall, loadfile = pcall, loadfile

-- luainit.c calls the stock searchers from C, so their errors carry no position of this chunk.
local function unpositioned(searcher)
  return function(name)
    local ok, loader = pcall(searcher, name)
    if not ok then
      error(loader, 0)
    end
    return loader
  end
end

local stocklua, stockc = unpositioned(searchers[2]), unpositioned(searchers[3])

-- Returns the file, or nil and a message; false when no finder is installed (kpse not initialized).
local function locate(name, kind, label)
  local active, file = host.find_module(name:gsub("%.", "/"), kind)
  if not active then
    return false
  elseif not file then
    active, file = host.find_module(name, kind)
  end
  if file then
    return file
  end
  return nil, ("\n\t[kpse %s searcher] file not found: '%s'"):format(label, name)
end

searchers[2] = function(...)
  local name = support.cstring(checkstring(1, ...))
  local file, message = locate(name, "lua", "lua")
  if file == false then
    return (stocklua(name))
  elseif not file then
    return message
  end
  local chunk, reason = loadfile(file)
  if not chunk then
    error(("error loading module %s from file %s:\n\t%s"):format(name, file, reason), 2)
  end
  return chunk
end

searchers[3] = function(...)
  if host.shell_escape() ~= 1 then
    return "\n\t[C searcher requires unrestricted shell escape]"
  elseif host.safer() then
    return "\n\t[C searcher disabled in safer mode]"
  end
  local name = support.cstring(checkstring(1, ...))
  local file, message = locate(name, "clua", "C")
  if file == false then
    return (stockc(name))
  elseif not file then
    return message
  end
  local at, last = file:find(name:gsub("%.", "/"), 1, true)
  if not at then
    return name
  end
  local saved = package.cpath
  package.cpath = file:sub(1, at - 1) .. "?" .. file:sub(last + 1)
  local loader = stockc(name)
  package.cpath = saved
  return loader
end
