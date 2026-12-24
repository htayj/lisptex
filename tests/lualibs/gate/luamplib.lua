-- luamplib.lua without TeX: `luamplib.lua OUT LUAMPLIB'. The tables of TeX are stand-ins that write
-- down what luamplib does with them; OUT gets that and the figures as PDF operators.

local output, source = arg[1], arg[2]
local log = {}
local function say(...)
  log[#log + 1] = table.concat({ ... }, "\t")
end

local function text(v)
  if type(v) == "table" then
    local r = {}
    for i, x in ipairs(v) do
      r[i] = text(x)
    end
    return "{" .. table.concat(r, " ") .. "}"
  end
  return type(v) == "function" and "function" or tostring(v)
end

local function recorder(name, known)
  return setmetatable(known, { __index = function(_, key)
    return function(...)
      local r = table.pack(...)
      for i = 1, r.n do
        r[i] = text(r[i])
      end
      say(name .. "." .. key, table.unpack(r, 1, r.n))
    end
  end })
end

local toks = ""
local boxes = { width = 1234567, height = 654321, depth = 98765 }
texio = recorder("texio", {})
token = recorder("token", { is_defined = function() return false end, get_macro = function() return "" end })
tex = recorder("tex", {
  jobname = "job", outputmode = 1, inputlineno = 7, count = {}, box = {},
  runtoks = function(f) f() end,
  sprint = function(...)
    local r = table.pack(...)
    for i = 1, r.n do
      r[i] = text(r[i])
    end
    local s = table.concat(r, " ")
    say("tex.sprint", s)
    toks = s:match("\\mplibtmptoks\\expandafter{\\expanded{(.*)}}$")
      or s:match("\\dimexpr (.-)\\relax") or "rg 1 0 0"
  end,
  gettoks = function() return toks:gsub("\\unexpanded(%b{})", function(s) return s:sub(2, -2) end) end,
  getbox = function() return boxes end,
  getcount = function() return 42 end,
})
node, pdf, font = recorder("node", {}), recorder("pdf", {}), recorder("font", { current = function() return 1 end })
luatexbase = recorder("luatexbase", { registernumber = function() return 11 end,
                                      provides_module = function(t) return t.version end })
local seed = 0
math.random = function(n)
  seed = seed + 1
  return n and seed % n + 1 or seed / 1000
end
kpse.set_program_name("luatex")

local loaded, message = pcall(dofile, source)
say("loaded", tostring(loaded), tostring(message))

local programs = {
  [[beginfig(1); draw (0,0)--(10,20)--(30,5)--cycle withpen pencircle scaled 2 withcolor red; endfig;]],
  [[beginfig(2); fill fullcircle scaled 50 withcolor (0.1,0.2,0.3,0.4);
    draw fullcircle xscaled 30 yscaled 10 rotated 45 dashed evenly scaled 2
      withpen pencircle xscaled 3 yscaled 1 rotated 20; endfig;]],
  [[beginfig(3); label.rt(btex $x^2$ etex, (10,10)); draw textext("abc") rotated 30; endfig;]],
  [[beginfig(4); picture p; p := image(for i=0 upto 9: draw (i,0)--(i,i**2); endfor);
    clip p to unitsquare scaled 5; draw p shifted (3,4); dotlabel.top("a", (1,2)); endfig;]],
  [[beginfig(5); draw (0,0)..controls (1,2) and (3,4)..(5,6) withcolor mplibcolor("blue");
    x1 = mplibdimen("1cm"); drawarrow (0,0)--(x1,5); fill unitsquare scaled 3 withgreyscale 0.5; endfig;]],
  [[verbatimtex \relax etex; beginfig(6); path p[]; p1 = fullcircle scaled 9; p2 = p1 shifted (4,0);
    draw buildcycle(p1,p2); show p1 intersectiontimes p2; setbounds currentpicture to unitsquare; endfig;]],
  [[beginfig(7); draw zork; endfig;]],
  [[beginfig(8); if; endfig;]],
}
for _, numbers in ipairs { "scaled", "double", "decimal" } do
  luamplib.numbersystem = numbers
  for i, program in ipairs(programs) do
    say("program", numbers, i, tostring((pcall(luamplib.process_mplibcode, program, ""))))
  end
end

local f = assert(io.open(output .. "/log", "w"))
f:write((table.concat(log, "\n"):gsub("0x%x+", "ADDRESS"):gsub("%d+ %a%a%a %d%d%d%d %d%d:%d%d", "DATE")), "\n")
f:close()
