local scratch_box = 65535
local whatsit = node.id("whatsit")
local glue = node.id("glue")
local glyph = node.id("glyph")
local attribute_list = node.id("attribute_list")
local write_node = node.subtype("write")
local type_names = node.types()
local whatsit_names = node.whatsits()
local shipout_names = { "shipout", "tex_shipout:D", "@@shipout" }
local skipped = { id = true, subtype = true, prev = true, next = true, attr = true }

local output
local shipped = 0
local described_fonts = {}
local field_cache = {}

local function emit(depth, ...)
  output:write(string.rep("  ", depth), table.concat({ ... }), "\n")
end

local function number_text(value)
  if math.type(value) == "integer" or value == math.floor(value) and math.abs(value) < 2 ^ 53 then
    return string.format("%d", value)
  end
  return string.format("%.9g", value)
end

local function scalar_text(value)
  local kind = type(value)
  if kind == "number" then
    return number_text(value)
  elseif kind == "string" then
    return (string.format("%q", value):gsub("\\\n", "\\n"))
  elseif kind == "boolean" then
    return tostring(value)
  elseif kind == "table" then
    local token = type(value[1]) == "number" and #value == 3
    if token then
      return value[3] == 0 and value[1] .. ":" .. value[2] or "cs"
    end
    local parts = {}
    for index = 1, #value do
      parts[index] = scalar_text(value[index])
    end
    return "[" .. table.concat(parts, " ") .. "]"
  end
  return "<" .. kind .. ">"
end

-- Reading the data field of a write node expands its tokens, which may run code.
local function readable(n, name)
  return not (skipped[name] or name == "data" and n.id == whatsit and n.subtype == write_node)
end

local function fields_of(n)
  local id, subtype = n.id, n.subtype
  local key = id == whatsit and "whatsit" .. subtype or id
  local fields = field_cache[key]
  if not fields then
    local indices = {}
    local names = id == whatsit and node.fields(id, subtype) or node.fields(id)
    for index, name in pairs(names) do
      if readable(n, name) then
        indices[#indices + 1] = index
      end
    end
    table.sort(indices)
    fields = {}
    for position, index in ipairs(indices) do
      fields[position] = names[index]
    end
    field_cache[key] = fields
  end
  return fields
end

local function attribute_text(n)
  local parts = {}
  local current = n.attr
  while current do
    if current.id ~= attribute_list then
      parts[#parts + 1] = string.format("%d=%d", current.number, current.value)
    end
    current = current.next
  end
  return #parts > 0 and " attr={" .. table.concat(parts, ",") .. "}" or ""
end

local function describe_font(id)
  if described_fonts[id] then
    return
  end
  described_fonts[id] = true
  local data = font.getcopy(id) or font.getfont(id) or {}
  emit(0, "font ", tostring(id), " name=", scalar_text(data.name or "?"),
    " size=", tostring(data.size or "?"))
end

local function describe_fonts(head)
  local n = head
  while n do
    if n.id == glyph then
      describe_font(n.font)
    end
    for _, name in ipairs(fields_of(n)) do
      local value = n[name]
      if node.is_node(value) then
        describe_fonts(value)
      end
    end
    n = n.next
  end
end

local function dump_list(head, depth, parent)
  local n = head
  while n do
    local name = n.id == whatsit and "whatsit." .. whatsit_names[n.subtype] or type_names[n.id]
    local parts = { name, ":", tostring(n.subtype or 0) }
    local lists = {}
    for _, field in ipairs(fields_of(n)) do
      local value = n[field]
      if node.is_node(value) then
        lists[#lists + 1] = { field, value }
      elseif value ~= nil then
        parts[#parts + 1] = " " .. field .. "=" .. scalar_text(value)
      end
    end
    if n.id == glue and parent then
      parts[#parts + 1] = " effective=" .. number_text(node.effective_glue(n, parent, true))
    end
    parts[#parts + 1] = attribute_text(n)
    emit(depth, table.concat(parts))
    for _, list in ipairs(lists) do
      emit(depth + 1, ".", list[1])
      dump_list(list[2], depth + 2, list[1] == "head" and n or nil)
    end
    n = n.next
  end
end

local function dump_shipout(box)
  output = output or assert(io.open(tex.jobname .. ".nodes", "wb"))
  shipped = shipped + 1
  describe_fonts(box)
  emit(0, "shipout ", tostring(shipped),
    " count0=", tostring(tex.count[0]),
    " hoffset=", tostring(tex.hoffset),
    " voffset=", tostring(tex.voffset),
    " pagewidth=", tostring(tex.pagewidth),
    " pageheight=", tostring(tex.pageheight))
  dump_list(box, 1, nil)
  output:flush()
end

local function shipout()
  local box = token.scan_list()
  if box then
    dump_shipout(box)
    tex.setbox("global", scratch_box, box)
    tex.shipout(scratch_box)
  end
end

local functions = lua.get_functions_table()
local slot = #functions + 1
functions[slot] = shipout

for _, name in ipairs(shipout_names) do
  if token.create(name).cmdname == "leader_ship" then
    token.set_lua(name, slot, "global")
  end
end
