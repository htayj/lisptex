-- lnewtokenlib.c

local support, prim, C = ...

local select, tonumber, type = select, tonumber, type

token = {}
package.loaded.token = token

for _, name in ipairs {
  "type", "create", "new", "is_token", "is_defined", "commands", "command_id", "biggest_char",
  "get_next", "scan_token", "expand", "put_next", "unchecked_put_next", "scan_csname",
  "scan_int", "scan_dimen", "scan_glue", "scan_toks", "scan_string", "scan_argument",
  "scan_word", "scan_code", "scan_list", "get_command", "get_index", "get_mode",
  "get_cmdname", "get_csname", "get_id", "get_tok", "get_active", "get_expandable",
  "get_protected", "get_meaning", "get_macro", "set_lua", "set_char",
} do
  token[name] = prim[name]
end

function token.set_macro(...)
  local a = table.pack(...)
  local i = type(a[1]) == "number" and 3 or 2
  if type(a[i]) == "number" then
    a[i] = tostring(a[i])
  end
  prim.set_macro(table.unpack(a, 1, a.n))
end

-- luaL_checkstring(L, -1): with no argument the stack top is the function itself
function token.scan_keyword(...)
  local n = select("#", ...)
  local last = token.scan_keyword
  if n > 0 then
    last = select(n, ...)
  end
  local found = prim.scan_keyword(C.string(1, -1, last, true), false)
  return found
end

function token.scan_keyword_cs(...)
  local n = select("#", ...)
  local last = token.scan_keyword_cs
  if n > 0 then
    last = select(n, ...)
  end
  local found = prim.scan_keyword(C.string(1, -1, last, true), true)
  return found
end

local function float(exponent, ...)
  local text = prim.scan_float(exponent)
  local value
  if select("#", ...) > 0 then
    value = ...
  else
    value = text
  end
  local kind = type(value)
  local number = (kind == "number" or kind == "string") and tonumber(value) or nil
  if number then
    return number + 0.0
  end
  return nil
end

function token.scan_float(...)
  return float(true, ...)
end

function token.scan_real(...)
  return float(false, ...)
end
