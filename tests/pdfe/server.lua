-- Runs in the reference luatex. A request is a line with a size and that many octets of Lua. The reply
-- ends with a line "done".
local function write(line)
  io.stdout:write(line, '\n')
  io.stdout:flush()
end
callback.register('show_warning_message', function()
  write('warning ' .. status.lastwarningtag .. ': ' .. status.lastwarningstring)
end)
local tools = assert(loadfile(os.getenv('PDFE_CASE')))(write)
write('\nready')
while true do
  local size = io.stdin:read('n', 'l')
  if not size then os.exit(0) end
  tools.execute(io.stdin:read(size))
  write('done')
end
