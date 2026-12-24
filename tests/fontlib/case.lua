-- Functions for the programs of the tests, the same in the reference luatex and in a Lua state with
-- our libraries. The chunk gets a function that takes one line of output.
local put = ...
local function write(line) put(tostring(line)) end
local F = {}

local function show(value)
  local kind = type(value)
  if kind == 'string' then return ('%q'):format(value)
  elseif kind == 'number' or kind == 'boolean' or kind == 'nil' then return tostring(value)
  elseif node.is_node(value) then return 'node'
  else return kind end
end

local function dump(value, path)
  if type(value) ~= 'table' then write(path .. '=' .. show(value)) return end
  local keys = {}
  for key in pairs(value) do keys[#keys + 1] = key end
  if #keys == 0 then write(path .. '={}') end
  table.sort(keys, function(a, b)
    if type(a) == type(b) and type(a) ~= 'boolean' then return a < b end
    return tostring(a) < tostring(b)
  end)
  for _, key in ipairs(keys) do dump(value[key], path .. '.' .. tostring(key)) end
end

-- Call FUNCTION and show what it returns or the message of its error.
local function call(name, f, ...)
  local results = table.pack(pcall(f, ...))
  if not results[1] then
    write(name .. ' error ' .. show(results[2]))
    return
  end
  write(name .. ' ' .. (results.n - 1))
  for i = 2, results.n do dump(results[i], '  ' .. (i - 1)) end
  return results[2]
end

local function define(t)
  local ok, id = pcall(font.define, t)
  if ok then F[#F + 1] = id end
  write('define ' .. tostring(ok) .. ' ' .. tostring(id))
end

local function pick(n) return F[(n - 1) % math.max(#F, 1) + 1] or 0 end

local function list(head, path)
  for n in node.traverse(head) do
    local kind = node.type(n.id)
    if kind == 'glyph' then
      write(('%sglyph %d %d %d %d %d %d %d'):format(path, n.subtype, n.font, n.char, n.width,
        n.height, n.depth, n.expansion_factor))
      if n.components then list(n.components, path .. '  ') end
    elseif kind == 'kern' then
      write(('%skern %d %d %d'):format(path, n.subtype, n.kern, n.expansion_factor))
    else
      write(path .. kind)
    end
  end
end

local function word(id, codes)
  local head, tail
  for _, code in ipairs(codes) do
    local n = node.new('glyph', 1)
    n.font, n.char, n.lang, n.left, n.right = id, code, 0, 1, 1
    if tail then tail.next, n.prev = n, tail else head = n end
    tail = n
  end
  return head
end

-- What the text passes and hpack make of a run of glyphs of one font.
local function run(id, codes, width, mode)
  local head = word(id, codes)
  head = node.ligaturing(head)
  head = node.kerning(head)
  local box, badness = node.hpack(head)
  write(('box %d %d %d %d'):format(box.width, box.height, box.depth, badness))
  head, box.head = box.head, nil
  node.free(box)
  local box, badness = node.hpack(head, width, mode)
  write(('box %d %d %d %d'):format(box.width, box.height, box.depth, badness))
  list(box.head, '')
  node.flush_list(box)
end

local tools = { F = F, dump = dump, call = call, define = define, pick = pick, run = run, write = write }
setmetatable(tools, { __index = _G })

-- Run a program, which starts without fonts of its own.
function tools.execute(text)
  for i = #F, 1, -1 do F[i] = nil end
  local ok, message = pcall(assert(load(text, '=case', 't', tools)))
  if not ok then write('stopped ' .. show(message)) end
end

return tools
