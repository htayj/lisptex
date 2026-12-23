-- lstatslib.c

local support, prim, C = ...

local type, select, setmetatable = type, select, setmetatable

status = {}
package.loaded.status = status

function status.list()
  return prim.list()
end

function status.resetmessages()
  prim.resetmessages()
end

function status.setexitcode(...)
  prim.setexitcode(C.integer(1, 1, (...), select("#", ...) > 0))
end

setmetatable(status, {
  __name = "tex.stats",
  __index = function(...)
    local key = select(select("#", ...), ...)
    if type(key) == "string" then
      return prim.get(key)
    end
  end,
  __newindex = function() end,
})
