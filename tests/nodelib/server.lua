-- Runs in the reference luatex. A request is a line with a size and that many octets of Lua, which
-- calls the functions of case.lua. The reply ends with a line "done" and the highest node number.
local source = os.getenv('NODELIB_CASE')
local start = assert(loadfile(source))()
-- Use up all memory below 1000. Only the smallest nodes fill the first area completely; after bigger
-- ones a gap at its end would be used much later.
local function exhaust(limit, ...)
  for _, id in ipairs { ... } do
    repeat until node.direct.new(id) > limit
  end
end
exhaust(4000, 'attribute')
exhaust(1000, 'hlist', 'disc', 'glue', 'glyph', 'unset', 'noad', 'radical', 'ins', 'kern', 'style',
        'margin_kern', 'glue_spec', 'choice', 'local_par', 'penalty', 'mark', 'attribute')
-- LuaTeX does not show a token in the last cell of its token memory. Make sure that none gets there.
do
  local mark = node.direct.new('mark')
  node.direct.setfield(mark, 'mark', ('x'):rep(200000))
  node.direct.flush_node(mark)
end
local function write(line)
  io.stdout:write(line, '\n')
  io.stdout:flush()
end
write('\nready')
while true do
  local size = io.stdin:read('n', 'l')
  if not size then os.exit(0) end
  local text = size > 0 and io.stdin:read(size) or ''
  local finish = start(write)
  assert(load(text, '=case', 't'))()
  write('done ' .. finish())
end
