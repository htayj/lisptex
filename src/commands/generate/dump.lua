local out = assert(io.open('commands.tsv', 'w'))
local names = token.commands()
for code = 0, #names do
  out:write(names[code], '\n')
end
out:close()
