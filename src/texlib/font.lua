-- A small part of lfontlib.c: what a node dumper needs to name the fonts of a page.

local support, prim, C = ...

font = font or {}
package.loaded.font = font

local function describe(id)
  if type(id) ~= "number" then
    return nil
  end
  local data = prim.describe(C.int(id))
  if not data then
    return nil
  end
  return { name = data[1], size = data[2], designsize = data[3], type = "real" }
end

font.getfont = describe
font.getcopy = describe

function font.current()
  return prim.current()
end

function font.max()
  return prim.max()
end
