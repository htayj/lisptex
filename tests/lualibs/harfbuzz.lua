local hb = luaharfbuzz
local tostring, ipairs, type = tostring, ipairs, type

local faces = HBFACES
if not faces then
  faces = {}
  rawset(_G, "HBFACES", faces)
end

local function face_of(name)
  local face = faces[name]
  if not face then
    face = assert(hb.Face.new(name), name)
    faces[name] = face
  end
  return face
end

local function shape(name, text, options)
  local font = hb.Font.new(face_of(name))
  if options.scale then
    font:set_scale(options.scale, options.scale)
  end
  if options.variation then
    font:set_variations(hb.Variation.new(options.variation))
  end
  if options.instance then
    font:set_var_named_instance(options.instance)
  end
  local buffer = hb.Buffer.new()
  if options.cluster then
    buffer:set_cluster_level(options.cluster - 1)
  end
  if options.flags then
    buffer:set_flags(options.flags)
  end
  if options.codepoints then
    local codes = {}
    for _, code in utf8.codes(text) do
      codes[#codes + 1] = code
    end
    buffer:add_codepoints(codes)
  elseif options.offset then
    buffer:add_utf8(text, utf8.offset(text, 2) - 1)
  else
    buffer:add_utf8(text)
  end
  if options.invisible then
    buffer:set_invisible_glyph(options.invisible)
  end
  if options.replacement then
    buffer:set_replacement_codepoint(options.replacement)
  end
  buffer:guess_segment_properties()
  if options.direction then
    buffer:set_direction(hb.Direction.new(options.direction))
  end
  if options.script then
    buffer:set_script(hb.Script.new(options.script))
  end
  if options.language then
    buffer:set_language(hb.Language.new(options.language))
  end
  local features = {}
  for _, feature in ipairs(options.features) do
    features[#features + 1] = hb.Feature.new(feature)
  end
  local done = hb.shape_full(font, buffer, features, options.shapers or {})
  if options.reverse then
    buffer:reverse()
  end
  local glyphs = buffer:get_glyphs()
  if options.names then
    for _, glyph in ipairs(glyphs) do
      local id = glyph.codepoint
      glyph.name = font:get_glyph_name(id)
      glyph.extents = font:get_glyph_extents(id)
      glyph.h, glyph.v = font:get_glyph_h_advance(id), font:get_glyph_v_advance(id)
      glyph.back = glyph.name and font:get_glyph_from_name(glyph.name)
    end
  end
  return done, tostring(buffer:get_direction()), tostring(buffer:get_script()),
    tostring(buffer:get_language()), buffer:get_length(), glyphs
end

local function strings(list)
  local r = {}
  for i, v in ipairs(list or {}) do
    r[i] = tostring(v)
  end
  return r
end

local function face(name)
  local f = face_of(name)
  local font = hb.Font.new(f)
  local r = { upem = f:get_upem(), count = f:get_glyph_count(), tables = strings(f:get_table_tags()),
              unicodes = f:collect_unicodes(), h = font:get_h_extents(), v = font:get_v_extents(),
              scale = { font:get_scale() }, names = {}, layout = {}, sizes = {},
              palettes = f:ot_color_has_palettes() and f:ot_color_palette_get_colors(1),
              layers = f:ot_color_has_layers(), png = f:ot_color_has_png(), svg = f:ot_color_has_svg(),
              variable = f:ot_var_has_data() }
  for id = 0, 25 do
    r.names[id] = f:get_name(id)
  end
  for _, tag in ipairs(f:get_table_tags() or {}) do
    local blob = f:get_table(tag)
    r.sizes[tostring(tag)] = { blob:get_length(), md5.sumhexa(blob:get_data() or "") }
  end
  for _, which in ipairs { "GSUB", "GPOS" } do
    local layout = hb.Tag.new(which)
    for s, script in ipairs(f:ot_layout_get_script_tags(layout) or {}) do
      local entry = { find = { f:ot_layout_find_script(layout, script) },
                      languages = strings(f:ot_layout_get_language_tags(layout, s - 1)),
                      features = strings(f:ot_layout_get_feature_tags(layout, s - 1, 0xFFFF)),
                      kern = { f:ot_layout_find_feature(layout, s - 1, 0xFFFF, hb.Tag.new("kern")) } }
      r.layout[which .. " " .. tostring(script)] = entry
    end
  end
  if r.variable then
    r.axes = {}
    for i, axis in ipairs(f:ot_var_get_axis_infos()) do
      axis.tag = tostring(axis.tag)
      r.axes[i] = axis
    end
    r.instances = f:ot_var_named_instance_get_infos()
    r.coordinates = { f:ot_var_named_instance_get_design_coords(1) }
    r.normalized = { f:ot_var_normalize_variations(hb.Variation.new("wght=650")) }
  end
  return r
end

return { shape = shape, face = face }
