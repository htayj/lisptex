-- loslibext.c

local support, host, selfdir = ...

local os, io, sub, byte = os, io, string.sub, string.byte
local checkstring, optstring, checknumber = support.string, support.optstring, support.number
local check, int, cstring = support.check, support.int, support.cstring
local popen = io.popen

local disabled  = "All command execution disabled."
local forbidden = "Command execution disabled via shell_escape='p'"

os.type, os.name, os.selfdir = host.platform_type, host.platform_name, selfdir

os.env = {}
for _, entry in ipairs(host.environ()) do
  local at = entry:find("=", 1, true)
  os.env[sub(entry, 1, at - 1)] = sub(entry, at + 1)
end

function os.sleep(...)
  local interval = checknumber(1, ...)
  local _, units = ...
  if units ~= nil then
    units = checknumber(2, ...)
  end
  host.nanosleep(math.max(0.0, math.min(interval / (units or 1), 4294.967295)))
end

function os.socketsleep(...)
  local seconds = checknumber(1, ...)
  host.nanosleep(seconds < 0 and 0.0 or seconds > 0x7FFFFFFF and 0x7FFFFFFF or seconds)
end

function os.gettimeofday()
  return host.gettimeofday()
end

os.socketgettime = function()
  return host.gettimeofday()
end

function os.times()
  local user, system, childuser, childsystem = host.times()
  return { utime = user, stime = system, cutime = childuser, cstime = childsystem }
end

function os.uname()
  return host.uname()
end

function os.setenv(...)
  local n = select("#", ...)
  local key = n > 0 and optstring(1, nil, ...) or nil
  local value = n > 1 and optstring(2, nil, ...) or nil
  if key then
    if value then
      host.putenv(cstring(key) .. "=" .. cstring(value))
    else
      host.unsetenv(cstring(key))
    end
  end
  return true
end

function os.tmpdir(...)
  local template = cstring(select("#", ...) > 0 and optstring(1, "luatex.XXXXXX", ...) or "luatex.XXXXXX")
  if sub(template, -6) ~= "XXXXXX" then
    return nil, "Invalid argument to os.tmpdir()"
  end
  return host.mkdtemp(template)
end

function os.execute(...)
  local command = select("#", ...) > 0 and optstring(1, nil, ...) or nil
  local mode = host.shell_escape()
  if not command then
    return mode
  elseif mode == 0 then
    return nil, disabled
  elseif mode == 1 then
    return host.system(cstring(command))
  end
  local allow, safe = host.allow_command(cstring(command))
  if allow == 1 then
    return host.system(cstring(command))
  elseif allow == 2 then
    return host.system(safe)
  elseif allow == 0 then
    return nil, forbidden
  end
  return nil, "Quoting error in system command line."
end

local function split(command)
  if command == "" then
    return nil
  end
  local arguments, piece, quote, escaped = {}, {}, false, false
  local size, i = #command, 1
  while byte(command, i) == 32 do
    i = i + 1
  end
  while i <= size + 1 do
    local c = sub(command, i, i)
    local following = sub(command, i + 1, i + 1)
    if c == "\\" and (following == "\\" or following == "'" or following == '"') then
      -- As in LuaTeX, the backslash after an escaping one is itself tested as an escape.
      escaped = true
    elseif quote and c == quote and not escaped then
      quote = false
    elseif (c == '"' or c == "'") and not escaped then
      quote = c
    elseif not quote and c == " " or c == "" then
      arguments[#arguments + 1] = table.concat(piece)
      piece = {}
      while i <= size and byte(command, i + 1) == 32 do
        i = i + 1
      end
    else
      piece[#piece + 1] = c
      escaped = false
    end
    i = i + 1
  end
  return arguments, arguments[1]
end

local function text(v)
  if type(v) == "string" then
    return cstring(v)
  elseif type(v) == "number" then
    return tostring(v)
  end
end

local function flatten(t)
  local arguments = {}
  while true do
    local argument = text(rawget(t, #arguments + 1))
    if not argument then
      break
    end
    arguments[#arguments + 1] = argument
  end
  if #arguments == 0 then
    return nil
  end
  return arguments, text(rawget(t, 0)) or arguments[1]
end

local function command_of(v)
  if type(v) == "string" then
    return split(cstring(v))
  elseif type(v) == "table" then
    return flatten(v)
  end
end

local function run(action, command, environment)
  local mode = host.shell_escape()
  if mode == 0 then
    return nil, disabled
  end
  local arguments, program = command_of(command)
  local allow, safe = 1, nil
  if mode == 2 then
    allow, safe = 0, nil
    if program then
      allow, safe = host.allow_command(program)
    end
  end
  if allow > 0 and program then
    return action(allow == 2 and safe or program, arguments, environment, program)
  elseif allow == 0 then
    return nil, forbidden
  end
  return nil, "invalid command line passed"
end

local function exec(program, arguments, _, name)
  local message, code = host.exec(program, arguments)
  return nil, name .. ": " .. message, code
end

local function spawn(program, arguments, environment, name)
  local code, message = host.spawn(program, arguments, environment)
  if message then
    return nil, name .. ": " .. message, code
  end
  return code
end

function os.exec(...)
  if select("#", ...) ~= 1 then
    return nil, "invalid arguments passed"
  end
  return run(exec, (...))
end

function os.spawn(...)
  local n = select("#", ...)
  if n ~= 1 and n ~= 2 then
    return nil, "invalid arguments passed"
  end
  local command, variables = ...
  local environment
  if type(variables) == "table" and host.shell_escape() == 1 then
    environment = {}
    for key, value in next, variables do
      if type(key) == "string" and type(value) == "string" then
        environment[#environment + 1] = cstring(key) .. "=" .. cstring(value)
      end
    end
  end
  return run(spawn, command, environment)
end

function os.kpsepopen(...)
  local command = cstring(checkstring(1, ...))
  local mode = select("#", ...) > 1 and optstring(2, "r", ...) or "r"
  local shell = host.shell_escape()
  if shell == 0 then
    return nil, "all command execution is disabled"
  elseif shell == 2 then
    local allow, safe = host.allow_command(command)
    if allow == 0 then
      return nil, "specific command execution disabled"
    elseif allow < 0 then
      return nil, "bad command line quoting"
    elseif allow == 2 then
      command = safe
    end
  end
  check(cstring(mode) == "r" or cstring(mode) == "w", 2, "invalid mode")
  return popen(command, cstring(mode))
end
