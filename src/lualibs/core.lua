-- luatex-core.lua: runs last, once every library (including kpse and texio) is in place.

local support, host = ...

local shellescape, safer = host.shell_escape(), host.safer()
local find, gmatch = string.find, string.gmatch

LUATEXCOREVERSION = 1.180

local function mkdirp(path)
  local full, a, b, c = ""
  for part in gmatch(path, "(/*[^\\/]+)") do
    full = full .. part
    a, b, c = lfs.mkdir(full)
  end
  return a, b, c
end

lfs.mkdirp = mkdirp

if host.kpse_used() and shellescape ~= 1 then
  local denied = "LuaTeX: operation not permitted"
  local readable, writable = kpse.in_name_ok_silent_extended, kpse.out_name_ok_silent_extended
  local record_input, record_output = kpse.record_input_file, kpse.record_output_file
  local open, lines, readline = io.open, io.lines, fio.readline
  local metatable = debug.getmetatable(io.stderr)

  local function both(name)
    return readable(name) and writable(name)
  end

  local function guard(library, name, allowed, code)
    local f = library[name]
    library[name] = function(a, b, c)
      if allowed(a, b) then
        return f(a, b, c)
      end
      return nil, denied, code
    end
  end

  io.saved_lines = lines
  metatable.saved_lines = metatable.lines

  io.open = function(name, how)
    how = how or "r"
    local reading = how == "r" or how == "rb" or how == ""
    local f
    if (reading and readable or writable)(name) then
      f = open(name, how)
      if f then
        if type(how) == "string" and find(how, "w") then
          record_output(name, "w")
        else
          record_input(name, "r")
        end
      end
    end
    return f
  end

  io.lines = function(name, how)
    if type(name) ~= "string" then
      return lines()
    end
    local f = readable(name) and open(name, how or "r")
    if not f then
      error("patched 'io.lines' can't open '" .. name .. "'")
    end
    return function()
      local line = readline(f)
      if not line then
        f:close()
      end
      return line
    end
  end

  metatable.lines = function(f)
    return function()
      return readline(f)
    end
  end

  io.popen = os.kpsepopen

  guard(os, "rename", function(old, new) return readable(old) and writable(new) end, -1)
  guard(os, "remove", both, -1)
  guard(lfs, "attributes", readable, -1)
  guard(lfs, "symlinkattributes", readable, -1)
  guard(lfs, "chdir", both)
  guard(lfs, "lock_dir", both)
  guard(lfs, "touch", both)
  guard(lfs, "link", function(old, new) return both(new) and both(old) end, -1)
  guard(lfs, "mkdir", both, -1)
  guard(lfs, "mkdirp", both, -1)
  guard(lfs, "rmdir", both, -1)

  local dir = lfs.dir
  lfs.dir = function(name)
    if readable(name) then
      return dir(name)
    end
    error(denied)
  end
end

if not host.debug_library() then
  for name in pairs(package.loaded.debug) do
    if name ~= "traceback" then
      debug[name] = nil
    end
  end
end

if safer then
  local function disable(library, prefix, names)
    for name in gmatch(names, "%S+") do
      local reported = false
      library[name] = function()
        if not reported then
          texio.write_nl(("safer option set, function %q is disabled"):format(prefix .. name))
          reported = true
        end
      end
    end
  end
  disable(os, "os.", "execute spawn exec setenv tempdir kpsepopen rename remove")
  disable(io, "io.", "popen open tmpfile output")
  disable(lfs, "lfs.", "chdir lock touch rmdir mkdir mkdirp")
  package.loaded.debug = nil
  debug = nil
end

if safer or shellescape ~= 1 then
  package.loadlib = function() end
  package.searchers[4] = nil
  package.searchers[3] = nil
  os.setenv = function() end
  for name in next, ffi do
    if name ~= "gc" then
      ffi[name] = nil
    end
  end
  ffi = nil
  package.loaded.ffi = nil
  package.preload.ffi = error
end

local function hexadecimal(format)
  local sum, gsub, byte = md5.sum, string.gsub, string.byte
  return function(k)
    return (gsub(sum(k), ".", function(c) return format:format(byte(c)) end))
  end
end

-- kpathsea has set this from the program's name by now, as ex_selfdir does for os.selfdir.
if os.selfdir == "" then
  os.selfdir = os.getenv("SELFAUTOLOC") or ""
end

md5.sumhexa = hexadecimal("%02x")
md5.sumHEXA = hexadecimal("%02X")

unpack = unpack or table.unpack
package.loaders = package.loaders or package.searchers
loadstring = loadstring or load

for _, name in ipairs { "socket", "mime" } do
  package.loaded[name] = package.loaded[name] or package.loaded[name .. ".core"]
end

local lfsattributes, symlinkattributes = lfs.attributes, lfs.symlinkattributes

function lfs.isfile(name)
  local mode = lfsattributes(name, "mode")
  return mode == "file" or mode == "link"
end

function lfs.isdir(name)
  return lfsattributes(name, "mode") == "directory"
end

function lfs.shortname(name)
  return name
end

function lfs.readlink(name)
  return symlinkattributes(name, "target") or nil
end
