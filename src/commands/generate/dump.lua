tex.enableprimitives('', tex.extraprimitives('etex', 'luatex'))
local out = assert(io.open('primitives.tsv', 'w'))
for _, name in ipairs(tex.primitives()) do
  if token.is_defined(name) then
    local t = token.create(name)
    out:write(name, '\t', t.command, '\t', t.mode, '\n')
  end
end
out:close()
out = assert(io.open('commands.tsv', 'w'))
local names = token.commands()
for code = 0, #names do
  out:write(names[code], '\n')
end
out:close()
