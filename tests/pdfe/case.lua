-- Functions for the programs of the tests, the same in the reference luatex and in a Lua state with
-- our libraries. The chunk gets a function that takes one line of output.
local put = ...
local function write(line) put((tostring(line):gsub('[\r\n]', ' '))) end

local V, addresses, count      -- the objects seen so far, and what stands for their addresses
local document

local function checksum(s)
  local a, b = 1, 0
  for i = 1, #s do a = (a + s:byte(i)) % 65521 b = (b + a) % 65521 end
  return ('%d octets %04x%04x'):format(#s, b, a)
end

local function text(s)
  if #s > 200 then return checksum(s) end
  return '"' .. s:gsub('[^%w%p ]', function(c) return ('\\%03d'):format(c:byte()) end) .. '"'
end

local function name(value)
  return (tostring(value):gsub('0x%x+', function(address)
    if not addresses[address] then count = count + 1 addresses[address] = '@' .. count end
    return addresses[address]
  end))
end

local function show(value)
  local kind = type(value)
  if kind == 'string' then return text(value)
  elseif kind == 'userdata' then return name(value)
  elseif kind == 'number' then return math.type(value) .. ' ' .. tostring(value)
  elseif kind == 'boolean' or kind == 'nil' then return tostring(value)
  else return kind end
end

local function dump(value, path)
  if type(value) == 'userdata' and #V < 400 then V[#V + 1] = value end
  if type(value) ~= 'table' then write(path .. '=' .. show(value)) return end
  local keys = {}
  for key in pairs(value) do keys[#keys + 1] = key end
  table.sort(keys, function(a, b)
    if type(a) == type(b) then return a < b end
    return type(a) < type(b)
  end)
  write(path .. ' table of ' .. #keys)
  for _, key in ipairs(keys) do dump(value[key], path .. '.' .. show(key)) end
end

-- Call F and show what it returns or the message of its error.
local function results(title, f, ...)
  local r = table.pack(pcall(f, ...))
  if not r[1] then write(title .. ' error ' .. show(r[2])) return end
  write(title .. ' ' .. (r.n - 1))
  for i = 2, r.n do dump(r[i], '  ' .. (i - 1)) end
  return table.unpack(r, 2, r.n)
end

local function call(f, ...) return results(f, pdfe[f], ...) end

-- Object N of the kind, or nil.
local function pick(kind, n)
  local all = {}
  for _, v in ipairs(V) do if pdfe.type(v) == kind then all[#all + 1] = v end end
  return all[(n - 1) % math.max(#all, 1) + 1]
end

-- Key N of a dictionary or stream.
local function key(object, n)
  local kind = object and pdfe.type(object)
  if kind == 'pdfe.stream' then object = select(2, pdfe.getfromstream(object, 1)) and object end
  local keys = {}
  if kind == 'pdfe.dictionary' then
    for k in pairs(pdfe.dictionarytotable(object)) do keys[#keys + 1] = k end
  elseif kind == 'pdfe.stream' then
    for i = 1, #object do keys[i] = pdfe.getfromstream(object, i) end
  end
  table.sort(keys)
  return keys[(n - 1) % math.max(#keys, 1) + 1] or 'Type'
end

local function open(path)
  document = call('open', path)
  return document
end

local function new(path)
  local file = io.open(path, 'rb')
  local data = file:read('a')
  file:close()
  document = call('new', data, #data)
  return document
end

local function facts()
  for _, f in ipairs { 'getversion', 'getstatus', 'getsize', 'getnofobjects', 'getnofpages' } do
    call(f, document)
  end
  for _, f in ipairs { 'getcatalog', 'gettrailer', 'getinfo', 'getpages', 'pagestotable' } do
    call(f, document)
  end
end

-- Look at everything the document has, each object once.
local function walk()
  facts()
  local seen, i = {}, 1
  while i <= #V and i <= 400 do
    local v = V[i]
    local kind = pdfe.type(v)
    if not seen[tostring(v)] then
      seen[tostring(v)] = true
      if kind == 'pdfe.dictionary' then
        call('dictionarytotable', v)
      elseif kind == 'pdfe.array' then
        call('arraytotable', v)
      elseif kind == 'pdfe.reference' then
        call('getfromreference', v)
      elseif kind == 'pdfe.stream' then
        call('readwholestream', v, false)
        call('readwholestream', v, true)
      end
    end
    i = i + 1
  end
end

-- LuaTeX does not check the numbers of the entries of dictionaries.
local function index(object, k)
  if type(k) == 'number' and (pdfe.type(object) == 'pdfe.dictionary'
                              or pdfe.type(object) == 'pdfe.stream')
     and (k < 1 or k > #object) then return end
  results('index', function() return object[k] end)
end
local function size(object) results('size', function() return #object end) end

-- Scan TEXT or streams. The functions in the list METHODS are called one after another at each
-- operator.
local function scan(source, content, methods)
  local operators, seen = {}, {}
  for word in content:gmatch('[^%s/%[%(<]+') do
    if not seen[word] then
      seen[word] = true
      operators[word] = function(scanner, info)
        write('operator ' .. text(word) .. ' ' .. show(info.x))
        for _, method in ipairs(methods) do results(method, scanner[method], scanner) end
      end
    end
  end
  operators.EI = function(scanner)
    write('operator EI')
    results('pop', scanner.pop, scanner)
  end
  results('scan', pdfscanner.scan, source, operators, { x = 1 })
end

local function scanstreams(methods, ...)
  local streams, content = {}, {}
  for _, n in ipairs { ... } do
    local s = pick('pdfe.stream', n)
    if s then
      streams[#streams + 1] = s
      content[#content + 1] = pdfe.readwholestream(s, true)
    end
  end
  if #streams == 0 then return end
  scan(#streams == 1 and streams[1] or streams, table.concat(content, ' '), methods)
end

local function names(t)
  local keys = {}
  for k in pairs(t) do if k:sub(1, 2) ~= '__' then keys[#keys + 1] = k end end
  table.sort(keys)
  write(table.concat(keys, ' '))
end

local tools = {
  names = names,
  call = call, pick = pick, key = key, open = open, new = new, facts = facts, walk = walk,
  index = index, size = size, scan = scan, scanstreams = scanstreams, write = write, text = text,
  results = results, seen = function(v) V[#V + 1] = v end,
  doc = function() return document end,
}
setmetatable(tools, { __index = _G })

function tools.execute(program)
  V, addresses, count, document = {}, {}, 0, nil
  local ok, message = pcall(assert(load(program, '=case', 't', tools)))
  if not ok then write('stopped ' .. show(message)) end
  V, document = {}, nil
  collectgarbage()
end

return tools
