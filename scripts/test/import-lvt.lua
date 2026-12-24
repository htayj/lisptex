-- texlua import-lvt.lua MANIFEST DIRECTORY...
-- Lists the l3build tests under each DIRECTORY that run with LuaLaTeX as corpus entries. The
-- build.lua and config-*.lua files say which engines and which format a directory of tests is for.
local manifest = arg[1]
local root
local counts, reasons, entries = {}, {}, {}

local function is_directory(path) return lfs.attributes(path, "mode") == "directory" end

local function names(path)
  local result = {}
  for name in lfs.dir(path) do
    if name ~= "." and name ~= ".." then result[#result + 1] = name end
  end
  table.sort(result)
  return result
end

local function resolve(module, path)
  return path:match("^/") and path or module .. "/" .. path
end

local function settings(module, name, defaults)
  local values = setmetatable({}, { __index = defaults })
  local environment = setmetatable({}, {
    __index = function(_, key)
      local value = values[key]
      if value == nil then value = ({ table = table, string = string, ipairs = ipairs, pairs = pairs })[key] end
      return value
    end,
    __newindex = function(_, key, value) values[key] = value end,
  })
  local function run(path)
    local chunk = loadfile(resolve(module, path), "t", environment)
    if chunk then return chunk() end
  end
  values.dofile = run
  pcall(run, name)
  return values
end

local function skip(reason, count)
  reasons[reason] = (reasons[reason] or 0) + count
end

local function quote(text) return '"' .. text:gsub('[\\"]', "\\%0") .. '"' end

local formats = { latex = "lualatex", ["latex-dev"] = "lualatex-dev", tex = "luahbtex" }

local function import_tests(collection, module, directory, values)
  local tests = {}
  for _, name in ipairs(names(directory)) do
    if name:match("%.[lp]vt$") then tests[#tests + 1] = name end
  end
  if #tests == 0 then return end
  counts[collection] = (counts[collection] or 0) + #tests
  local short = directory:match("[^/]*$")
  if short:match("disabled") or short:match("broken") or short:match("only%-local") then
    return skip("disabled: " .. directory:sub(#root + 2), #tests)
  end
  local runs_luatex = false
  for _, engine in ipairs(values.checkengines) do
    if engine:match("^lua") then runs_luatex = true end
  end
  if not runs_luatex then return skip("not for LuaTeX: " .. directory:sub(#root + 2), #tests) end
  local format = formats[values.checkformat]
  if not format then return skip("format " .. tostring(values.checkformat), #tests) end
  local inputs = "TEXINPUTS=."
  for _, support in ipairs({ values.testsuppdir, values.maindir .. "/support" }) do
    if is_directory(resolve(module, support)) then
      inputs = inputs .. ":" .. resolve(module, support) .. "//"
    end
  end
  for _, name in ipairs(tests) do
    entries[#entries + 1] = string.format(
      "(%s :name %s :format %q :seed 1 :passes %d :tags (:lvt :%s :%s%s)\n :environment (%s))\n",
      quote(directory .. "/" .. name), quote(directory:sub(#root + 2) .. "/" .. name), format, tonumber(values.checkruns) or 1, collection:lower(),
      module:match("[^/]*$"):lower(), name:match("%.pvt$") and " :pvt" or "",
      quote(inputs .. ":" .. directory .. ":"))
  end
end

local function visit(collection, path)
  local children = names(path)
  local base = settings(path, "build.lua", {
    checkengines = { "pdftex", "xetex", "luatex" }, checkformat = "latex", checkruns = 1,
    testsuppdir = "testfiles/support", maindir = ".",
  })
  local configured = {}
  for _, name in ipairs(children) do
    if name:match("^config%-.*%.lua$") then
      local values = settings(path, name, base)
      if rawget(values, "testfiledir") then
        configured[(values.testfiledir:gsub("^%./", ""))] = values
      end
    end
  end
  for _, name in ipairs(children) do
    local child = path .. "/" .. name
    if is_directory(child) then
      if configured[name] or name:match("^testfiles") then
        import_tests(collection, path, child, configured[name] or base)
      else
        visit(collection, child)
      end
    elseif name:match("%.[lp]vt$") then
      counts[collection] = (counts[collection] or 0) + 1
      skip("outside a test directory", 1)
    end
  end
end

for index = 2, #arg do
  root = arg[index]
  for _, name in ipairs(names(arg[index])) do
    if is_directory(arg[index] .. "/" .. name) then visit(name, arg[index] .. "/" .. name) end
  end
end

local file = assert(io.open(manifest, "w"))
file:write(table.concat(entries))
file:close()
for collection, count in pairs(counts) do print(count .. " tests in " .. collection) end
for reason, count in pairs(reasons) do print(count .. " left out: " .. reason) end
print(#entries .. " entries written to " .. manifest)
