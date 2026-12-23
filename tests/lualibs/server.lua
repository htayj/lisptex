local run = dofile(arg[1])
local stdin, stdout = io.stdin, io.stdout

while true do
  local size = stdin:read("n")
  if not size then
    break
  end
  stdin:read(1)
  local cwd = stdin:read("l")
  local reply = run(stdin:read(size), cwd)
  stdout:write(#reply, "\n", reply)
  stdout:flush()
end
