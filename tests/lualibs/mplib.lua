-- Helpers of the mplib cases: run MetaPost chunks and return everything mplib tells
-- about them as plain tables, which case.lua prints.

local gsub, type, ipairs, pcall, tostring = string.gsub, type, ipairs, pcall, tostring

local function clean(s)
  if type(s) ~= "string" then
    return s
  end
  s = gsub(s, "%d+ %a%a%a %d%d%d%d %d%d:%d%d", "<DATE>")
  return (gsub(s, "%%%%CreationDate: [^\n]*", "%%%%CreationDate: <DATE>"))
end

local function object(o)
  local r = {}
  for _, name in ipairs(mplib.fields(o)) do
    local v = o[name]
    r[name] = v == nil and "nil" or v
  end
  r.zork = o.zork
  r.peninfo = mplib.pen_info(o)
  return r
end

local function objects(list)
  local r = {}
  for i, o in ipairs(list) do
    r[i] = object(o)
  end
  return r
end

local function figure(f, prologues)
  local r = { box = f:boundingbox(), name = f:filename(), char = f:charcode(), width = f:width(),
              height = f:height(), depth = f:depth(), italic = f:italcorr() }
  r.postscript = clean(f:postscript(prologues))
  r.copied = objects(f:copy_objects())
  r.objects = objects(f:objects())
  r.left = #f:objects()
  return r
end

local function result(res, prologues)
  if type(res) ~= "table" then
    return res
  end
  local r = { status = res.status, term = clean(res.term), log = clean(res.log),
              error = clean(res.error) }
  if res.fig then
    r.fig = {}
    for i, f in ipairs(res.fig) do
      r.fig[i] = figure(f, prologues)
    end
  end
  return r
end

local function run(options, chunks, prologues, after)
  local files = MPFILES
  options.find_file = function(name, mode, kind)
    return mode == "r" and files[name] or mode ~= "r" and name or nil
  end
  options.make_text = function(text, mode)
    if text == "fail" then
      error("make_text fails")
    elseif text == "nothing" then
      return nil
    end
    return "image(addto currentpicture contour ((0,0)..(" .. #text .. ",0)..(3," .. mode
      .. ")..cycle) withprescript \"" .. gsub(text, '"', "'") .. "\";)"
  end
  options.run_script = function(code)
    local f = load(code, "=script")
    return f and f()
  end
  options.script_error = function(message)
    print("script error", message)
  end
  local mp = mplib.new(options)
  if not mp then
    return "no instance"
  end
  local r = {}
  for i, chunk in ipairs(chunks) do
    r[i] = result(mp:execute(chunk), prologues)
  end
  for _, name in ipairs { "n1", "p1", "s1", "b1", "zork" } do
    r[name] = { number = mp:get_numeric(name), boolean = mp:get_boolean(name),
                string = mp:get_string(name) }
  end
  r.path = mp:get_path("p1")
  if after then
    r.after = table.pack(pcall(after, mp))
  end
  r.statistics = mp:statistics()
  r.finished = result(mp:finish(), prologues)
  r.again = mp:execute("show 1;")
  return r
end

local function solve(options, knots, cyclic)
  return run(options, {}, nil, function(mp)
    local ok, message = mp:solve_path(knots, cyclic)
    return ok, message, knots
  end)
end

-- Only the first instance of a process reads the font map. Both sides get that behind them here, or
-- a texlua started anew after a crash would answer differently.
if not rawget(_G, "MPPRIMED") then
  rawset(_G, "MPPRIMED", true)
  local mp = mplib.new { find_file = function(name, mode) return mode == "w" and name or nil end }
  mp:execute("shipout nullpicture;").fig[1]:postscript(1)
  mp:finish()
end

return { run = run, solve = solve }
