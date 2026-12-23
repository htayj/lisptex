# LuaTeX C Source Reference Map (M1–M5)

`reference/luatex/` contains the exact LuaTeX C source corresponding to the pinned parity oracle (`LuaTeX 1.22.0`, `Development id: 7673`, from `texlive-source` tag `svn74917`, subdirectory `texk/web2c/luatexdir/`). It is gitignored study material; run `scripts/env/fetch-luatex-source.sh` to populate or refresh it.

## Top-Level Layout (`reference/luatex/`)

| Path | Role |
| --- | --- |
| `luatex.c`, `luatex.h`, `luatex-common.h`, `ptexlib.h` | Entry point, version metadata (`1.22.0`), shared macros/types |
| `luatex_svnversion.h` | `luatex_svn_revision` (`7673`) |
| `luatexcallbackids.h` | Canonical enum of all callback IDs (`callback_callback_types`) and dispatch macros |
| `tex/` | Core TeX engine: arithmetic, eqtb, tokens, expansion, conditionals, scanning, nodes, packaging, line breaking, page building, alignments, math, format dump |
| `lua/` | Embedded Lua 5.3 VM initialization, `\directlua`/`\latelua` execution, and built-in Lua libraries (`tex`, `token`, `node`, `font`, `lang`, `kpse`, `callback`, `status`, `texio`, `lua`, `pdf`, `img`, …) |
| `font/` | Font records (`texfont`), TFM/OFM (`tfmofm`), VF/OVF (`vfovf`, `vfpacket`), Lua-defined fonts plus ligaturing/kerning (`luafont`), map/encoding/subsetting writers |
| `lang/` | Languages, Liang/hnj hyphenation patterns, exceptions, `new_hyphenation` |
| `dvi/` | DVI output primitives (`dvigen.c`, `dvigen.h`) |
| `pdf/` | Unified shipout/list walker (`pdfshipout.c`, `pdflistout.c`) used by **both** DVI and PDF modes, plus PDF backend writers |
| `utils/` | Sparse arrays (`managed-sa.c`), UTF-8/string utilities (`unistring.c`), AVL trees (`avl.c`), general helpers (`utils.c`) |
| `image/` | Image inspection and embedding (M7/M9) |
| `luafontloader/`, `luaharfbuzz/`, `luapeg/`, `luazlib/`, `luamd5/`, `luafilesystem/`, `luasocket/`, `slnunicode/`, `unilib/` | Bundled C/Lua extension libraries (M7/M8) |

---

## Key Architectural Notes Across Milestones

- **Sparse arrays (`utils/managed-sa.c`)**: LuaTeX replaces TeX82's fixed 256-entry arrays with sparse arrays (`sa_tree`) for catcode tables, `lc`/`uc`/`sf`/`hj` codes, mathcodes, delcodes, attributes, and large registers (`\count`, `\dimen`, `\skip`, `\muskip`, `\toks`, `\box`). Group save/restore integrates directly with `tex/equivalents.c`.
- **Active `token` library**: `lua/lnewtokenlib.c` (`luaopen_token`) implements the user-facing `token` Lua library; `lua/luatoken.c` holds internal/shared token helpers.
- **Ligaturing & kerning location**: Despite being part of the paragraph pipeline, `handle_ligaturing`, `handle_kerning`, and `new_ligkern` live in `font/luafont.c`, not `tex/`.
- **Unified shipout walker**: DVI output does **not** have a separate list walker. `pdf/pdfshipout.c` (`ship_out`) and `pdf/pdflistout.c` (`hlist_out`, `vlist_out`) walk boxes for both DVI and PDF modes, dispatching leaf operations through `tex/backend.c` (`backend_out`, `backend_out_whatsit`, `backend_out_control`) into `dvi/dvigen.c` when `output_mode == OMODE_DVI`.

---

## M1: Macro Processor

Goal: expansion-only programs match at level 1 (log, `\message`, `\showthe`, `\write`).

| Roadmap Area | Primary Files (`reference/luatex/`) | Key Symbols / What to Study |
| --- | --- | --- |
| Scaled arithmetic & RNG | `tex/arithmetic.c`, `tex/arithmetic.h` | `unity`, `half`, `round_decimals`, `print_scaled`, `mult_and_add` (`nx_plus_y`, `mult_integers`), `x_over_n`, `xn_over_d`, `badness`, `arith_error`, `tex_remainder`, `init_randoms`, `unif_rand`, `norm_rand` |
| Memory words & core init | `tex/memoryword.c`, `tex/memoryword.h`, `tex/mainbody.c`, `tex/mainbody.h` | `memory_word`, `main_initialize`, `main_body`, `final_cleanup` |
| Eqtb, save stack, grouping | `tex/equivalents.c`, `tex/equivalents.h`, `utils/managed-sa.c`, `utils/managed-sa.h` | `eqtb`, `save_stack`, `new_save_level`, `unsave`, `eq_define`, `geq_define`, `eq_word_define`, `geq_word_define`, `eq_save`, sparse-array restore hooks |
| Command codes & primitives | `tex/commands.c`, `tex/commands.h`, `tex/primitive.c`, `tex/primitive.h` | `tex_command_code` enum, `primitive`, `init_primitives`, primitive tables and `\primitive` / `\ifprimitive` |
| Hash table, tokenizer, token lists | `tex/textoken.c`, `tex/textoken.h`, `utils/unistring.c`, `tex/stringpool.c`, `tex/stringpool.h` | UTF-8 decoding into Unicode scalar values, `id_lookup` (hash table), `get_next`, `get_token`, `get_x_token`, `str_toks`, `the_toks`, `\csname` / `\endcsname`, `\detokenize`, `\meaning`, `show_token_list` |
| Catcode & textcode tables | `tex/textcodes.c`, `tex/textcodes.h` | `set_cat_code`, `get_cat_code`, `valid_catcode_table`, `copy_cat_codes`, `initex_cat_codes`, `unsave_cat_codes`, `lc_code`, `uc_code`, `sf_code`, `hj_code` |
| Input stack & `\scantokens` | `tex/inputstack.c`, `tex/inputstack.h` | `input_stack`, `in_state_record`, `push_input`, `pop_input`, `begin_token_list`, `end_token_list`, `begin_file_reading`, `end_file_reading`, `pseudo_start` (`\scantokens`) |
| Macro expansion & `\the` | `tex/expand.c`, `tex/expand.h` | `expand`, `macro_call`, `conv_toks` (`\number`, `\romannumeral`, `\string`, `\meaning`, `\detokenize`, `\luaescapestring`, `\jobname`, …), `ins_the_toks`, `get_x_token` |
| Conditionals | `tex/conditional.c`, `tex/conditional.h` | `if_codes` (`\if`, `\ifcat`, `\ifnum`, `\ifdim`, `\ifodd`, `\ifx`, `\ifcsname`, `\ifdefined`, `\ifcase`, …), `\unless` (`unless_code`), `conditional`, `pass_text`, `change_if_limit`, `cond_ptr` |
| Scanning & expression primitives | `tex/scanning.c`, `tex/scanning.h` | `scan_int`, `scan_dimen`, `scan_glue`, `scan_toks`, `scan_expr` (`\numexpr`, `\dimexpr`, `\glueexpr`, `\muexpr`), `scan_keyword`, `scan_file_name`, `scan_register_num` |
| Assignments & main control loop | `tex/maincontrol.c`, `tex/maincontrol.h` | `main_control`, `prefixed_command` (`\global`, `\long`, `\outer`, `\protected`, `\def`, `\edef`, `\gdef`, `\xdef`, `\let`, `\futurelet`, register assignments, `\advance`, `\multiply`, `\divide`, `\chardef`, `\countdef`, …) |
| `\write`, `\read`, extensions | `tex/extensions.c`, `tex/extensions.h`, `tex/texfileio.c`, `tex/texfileio.h`, `tex/filename.c` | `do_extension`, `write_out`, `open_write_file`, `close_write_file`, `expand_macros_in_tokenlist`, `read_toks` (in `textoken.c`), `luatex_find_file`, `process_input_buffer` / `process_output_buffer` hooks |
| Printing, logs, error recovery | `tex/printing.c`, `tex/printing.h`, `tex/errors.c`, `tex/errors.h` | `tprint`, `print_int`, `print_cs`, `print_esc`, `begin_diagnostic`, `end_diagnostic`, `tex_error`, `normal_error`, `fatal_error`, interaction modes (`batch_mode`..`error_stop_mode`), `\errmessage`, `\message` |

---

## M2: Lua Bridge

Goal: Lua-driven expansion programs match at level 1; file lookup agrees with `kpsewhich` on the TeX Live tree.

| Roadmap Area | Primary Files (`reference/luatex/`) | Key Symbols / What to Study |
| --- | --- | --- |
| Embedded Lua VM & bootstrap | `lua/luainit.c`, `lua/luastuff.c`, `lua/luatex-core.c`, `lua/luatex-api.h`, `lua/lauxlib_bridge.h` | `luainterpreter`, `open_oslibext`, library registration order in `luastuff.c`, `Luas`, `luatex_error`, `directlua`, `luafunctioncall`, `luabytecodecall` |
| `\directlua`, `\luaescapestring`, `\latelua` dispatch | `lua/luastuff.c`, `tex/expand.c`, `tex/maincontrol.c`, `tex/textoken.c` | `luatokencall`, `luacstring` input level, `tex.print` / `tex.sprint` / `tex.tprint` / `tex.cprint` / `tex.write` buffering back into TeX input stack, `escape_string` for `\luaescapestring` |
| `tex` library | `lua/ltexlib.c` | `luaopen_tex`: `tex.count`, `tex.dimen`, `tex.skip`, `tex.muskip`, `tex.toks`, `tex.box`, `tex.attribute`, `tex.catcode`, `tex.lccode`/`uccode`/`sfcode`/`mathcode`/`delcode`, `tex.set`/`get`, `tex.print`/`sprint`/`tprint`/`cprint`/`write`, `tex.enableprimitives`, `tex.sp`, `tex.round`, `tex.shipout`, `tex.lists`, `tex.nest` |
| `token` library | `lua/lnewtokenlib.c`, `lua/luatoken.c` | `luaopen_token`: `token.get_next`, `token.scan_*` (`scan_keyword`, `scan_int`, `scan_dimen`, `scan_glue`, `scan_toks`, `scan_code`, `scan_string`, `scan_word`, `scan_csname`), `token.create`, `token.new`, `token.put_next`, `token.set_macro`, `token.get_macro`, `token.is_defined`, token userdata fields (`command`, `cmdname`, `csname`, `id`, `tok`, `active`, `expandable`, `protected`, `mode`, `index`) |
| `lua` library | `lua/llualib.c` | `luaopen_lua`: `lua.bytecode`, `lua.name`, `lua.getluaname`, `lua.setluaname`, `lua.newchunkname`, `lua.getversion` |
| `status` library | `lua/lstatslib.c` | `luaopen_stats`: `status.list`, `status.luatex_version`, `status.luatex_revision`, `status.development_id`, `status.banner`, `status.filename`, `status.linenumber`, `status.inputid`, `status.lasterrorstring`, etc. |
| `texio` library | `lua/ltexiolib.c` | `luaopen_texio`: `texio.write`, `texio.write_nl`, `texio.setescape`, target selectors (`"term"`, `"log"`, `"term and log"`) |
| `kpse` library | `lua/lkpselib.c` | `luaopen_kpse`: `kpse.new`, `kpse.set_program_name`, `kpse.find_file`, `kpse.lookup`, `kpse.expand_path`, `kpse.expand_var`, `kpse.expand_braces`, `kpse.var_value`, `kpse.readable_file`, `kpse.record_input_file`, `kpse.record_output_file` |
| Callback registry & invocation | `lua/lcallbacklib.c`, `luatexcallbackids.h` | `luaopen_callback`: `callback.register`, `callback.find`, `callback.list`, `callback_defined`, `run_callback`, `run_saved_callback`, `run_and_save_callback`, argument/return signature mini-language (`"N"`, `"d"`, `"S"`, `"b"`, `"R"`, …) |

---

## M3: Boxes and Paragraphs

Goal: `\showbox` of generated paragraphs matches at level 1; demerit-optimality property holds.

| Roadmap Area | Primary Files (`reference/luatex/`) | Key Symbols / What to Study |
| --- | --- | --- |
| Node types, allocator, attributes, `\showlists`/`\showbox` | `tex/texnodes.c`, `tex/texnodes.h`, `tex/nesting.c`, `tex/nesting.h` | `tex_node_types` (`hlist`, `vlist`, `rule`, `ins`, `mark`, `adjust`, `boundary`, `disc`, `whatsit`, `local_par`, `dir`, `math`, `glue`, `kern`, `penalty`, `unset`, `style`, `choice`, `noad`, `radical`, `fraction`, `accent`, `fence`, `math_char`, `sub_box`, `sub_mlist`, `math_text_char`, `delim`, `margin_kern`, `glyph`, `align_record`, `pseudo_file`, `pseudo_line`, `inserting`, `split_up`, `attribute`, `attribute_list`, `glue_spec`), `new_node`, `copy_node`, `copy_node_list`, `flush_node`, `flush_node_list`, `current_attribute_list`, `show_node_list`, `show_box`, `nest` semantic nesting stack |
| `node` & `node.direct` libraries | `lua/lnodelib.c`, `lua/luanode.c` | `luaopen_node`: node userdata and direct integer handles, `node.new`, `node.copy`, `node.copy_list`, `node.free`, `node.flush_list`, `node.traverse*`, `node.insert_before/after`, `node.remove`, `node.hpack`, `node.vpack`, `node.dimensions`, `node.kerning`, `node.ligaturing`, `node.protect_glyphs`, `node.unprotect_glyphs`, `node.mlist_to_hlist`, `node.get_attribute`/`set_attribute`, `lua_hpack_filter`, `lua_vpack_filter`, `lua_linebreak_filter` |
| Directions (Omega/Aleph TLT/TRT/…) | `tex/directions.c`, `tex/directions.h` | `dir_TLT`, `dir_TRT`, `dir_LTL`, `dir_RTT`, `push_dir_node`, `pop_dir_node`, `calculate_dimensions` |
| `hpack`, `vpack`, `vpackage`, box building | `tex/packaging.c`, `tex/packaging.h` | `hpack`, `filtered_hpack`, `vpackage`, `filtered_vpackage`, `natural_sizes`, `package`, `begin_box`, `append_to_vlist`, `hpack_filter_callback`, `vpack_filter_callback`, `hpack_quality_callback`, `vpack_quality_callback`, `append_to_vlist_filter_callback` |
| Core font data structures & `\font` | `font/texfont.c`, `font/texfont.h`, `font/dofont.c`, `tex/texdeffont.c`, `tex/texdeffont.h` | `texfont` struct, `charinfo`, `liginfo`, `kerninfo`, `read_font_info`, `define_font_callback`, `tex_def_font` |
| TFM / OFM & Virtual Fonts (VF / OVF) | `font/tfmofm.c`, `font/vfovf.c`, `font/vfpacket.c` | `read_tfm_info`, `read_vf_info`, `do_vf_packet`, VF command bytecode |
| Lua-defined fonts, `font` & `vf` libraries | `font/luafont.c`, `lua/lfontlib.c` | `font_from_lua`, `font_to_lua`, `luaopen_font` (`font.define`, `font.read_tfm`, `font.read_vf`, `font.getfont`, `font.setfont`, `font.fonts`, `font.current`, `font.id`, `font.nextid`, `font.max`), `luaopen_vf` |
| Hyphenation & `lang` library | `lang/texlang.c`, `lang/texlang.h`, `lang/hyphen.c`, `lang/hyphen.h`, `lua/llanglib.c` | `new_hyphenation`, `hnj_hyphenation`, `hnj_hyphen_hyphenate`, `load_patterns`, `load_hyphenation`, `hyphenate_callback`, `luaopen_lang` |
| Ligaturing & kerning | `font/luafont.c` | `handle_ligaturing` (line ~2496), `handle_kerning` (line ~2640), `new_ligkern` (line ~2681), `ligaturing_callback`, `kerning_callback` |
| Paragraph pipeline & line breaking | `tex/linebreak.c`, `tex/linebreak.h`, `tex/postlinebreak.c`, `tex/postlinebreak.h`, `tex/maincontrol.c` (`end_graf`) | `end_graf` -> `pre_linebreak_filter_callback` -> `new_hyphenation` -> `handle_ligaturing` -> `handle_kerning` -> `linebreak_filter_callback` -> `line_break` / `ext_do_line_break` (Knuth-Plass active list, demerits, fitness classes, `\parshape`, `\hangindent`, `\looseness`, discretionaries, protrusion/expansion) -> `ext_post_line_break` -> `post_linebreak_filter_callback` |

---

## M4: Pages

Goal: level 2 parity on generated multi-page vertical material, plus DVI round-trip property.

| Roadmap Area | Primary Files (`reference/luatex/`) | Key Symbols / What to Study |
| --- | --- | --- |
| Page builder, insertions, output routine | `tex/buildpage.c`, `tex/buildpage.h` | `build_page`, `fire_up`, `box_error`, `page_contents`, `page_so_far`, `page_ins_head`, `contrib_head`, `page_head`, `insert_penalties`, `buildpage_filter_callback`, `contribute_filter_callback`, `pre_output_filter_callback`, `build_page_insert_callback` |
| Marks (`\mark`, `\marks`, `\firstmark`, `\botmark`, `\topmark`, `\splitfirstmark`, `\splitbotmark`) | `tex/buildpage.c`, `tex/packaging.c`, `tex/texnodes.c`, `tex/equivalents.c`, `tex/maincontrol.c` | `mark_node`, `top_marks_array`, `first_marks_array`, `bot_marks_array`, `split_first_marks_array`, `split_bot_marks_array`, `update_top_marks`, `delete_top_marks` |
| `\vsplit` & `vert_break` | `tex/packaging.c`, `tex/packaging.h` | `vert_break`, `vsplit`, `prune_page_top`, `split_disc`, `page_disc`, `tail_page_disc` |
| `\shipout` & backend dispatch | `pdf/pdfshipout.c`, `pdf/pdfshipout.h`, `pdf/pdflistout.c`, `pdf/pdflistout.h`, `tex/backend.c`, `tex/backend.h` | `ship_out`, `hlist_out`, `vlist_out`, `init_backend_functionpointers`, `get_o_mode`, `fix_o_mode`, `start_page_number_callback`, `stop_page_number_callback` |
| `\latelua` & whatsits | `tex/extensions.c`, `tex/extensions.h`, `tex/texnodes.c`, `tex/texnodes.h`, `lua/luastuff.c`, `tex/backend.c` | `new_whatsit`, `late_lua_node`, `late_lua` (called via `backend_out_whatsit[late_lua_node]` during shipout for both DVI and PDF), `special_node`, `late_special_node`, `open_node`, `write_node`, `close_node`, `save_pos_node` |
| DVI writer | `dvi/dvigen.c`, `dvi/dvigen.h` | `dvi_open_file`, `dvi_write_header`, `dvi_begin_page`, `dvi_end_page`, `dvi_finish_file`, `dvi_place_glyph`, `dvi_place_rule`, `dvi_special`, `dvi_push_list`, `dvi_pop_list`, `dvi_set_reference_point` |

---

## M5: Alignments and Math

Goal: level 2 parity on generated alignments and math lists; plain-format parity on a plain TeX corpus.

| Roadmap Area | Primary Files (`reference/luatex/`) | Key Symbols / What to Study |
| --- | --- | --- |
| `\halign` & `\valign` | `tex/align.c`, `tex/align.h`, `tex/maincontrol.c` | `init_align`, `init_row`, `init_span`, `init_col`, `fin_col`, `fin_row`, `fin_align`, `align_peek`, `insert_vj_template`, `preamble`, `align_record_node`, `unset_node`, `\noalign`, `\omit`, `\span`, `\cr`, `\crcr`, `\tabskip` |
| Mathcodes & delcodes (TeX82 + Unicode `\Umathcode` / `\Udelcode`) | `tex/mathcodes.c`, `tex/mathcodes.h` | `mathcodeval`, `delcodeval`, `set_math_code`, `get_math_code`, `set_del_code`, `get_del_code`, `scan_mathchar`, `scan_delimiter_as_mathchar`, `unsave_math_codes` |
| Math mode & math list construction | `tex/texmath.c`, `tex/texmath.h`, `tex/maincontrol.c` | `init_math`, `after_math`, `set_math_char`, `math_char_in_text`, `math_math_comp`, `math_limit_switch`, `math_radical`, `math_ac`, `math_fraction`, `math_left_right`, `sub_sup`, `no_sub_sup`, `append_choices`, `build_choices`, `start_eq_no`, `finish_display_alignment`, `fam_fnt`, `def_fam_fnt`, `\Umath*` parameter primitives |
| Math styles, `mlist_to_hlist`, traditional & OpenType math parameters | `tex/mlist.c`, `tex/mlist.h`, `font/texfont.c`, `font/luafont.c` | `run_mlist_to_hlist` (`mlist_to_hlist_callback`), `mlist_to_hlist`, `fixup_math_parameters`, `make_op`, `make_ord`, `make_scripts`, `make_fraction`, `make_radical`, `make_math_accent`, `make_left_right`, `make_extensible` (`make_extensible_callback`), OpenType `MathConstants` / `MathVariants` / `MathKern` vs legacy TFM `fontdimen` parameter lookup |

---

## Quick Pointers for Later Milestones (M6–M9)

- **M6 (LaTeX format)**: `tex/dumpdata.c` (`store_fmt_file`, `load_fmt_file`, `pre_dump_callback`), plus per-subsystem `dump_*` / `undump_*` functions across `tex/`, `lang/`, `font/`, `lua/`.
- **M7 (Remaining Lua libs)**: `luapeg/`, `slnunicode/`, `luazlib/`, `luafilesystem/`, `luamd5/`, `luafontloader/`, `lua/limglib.c`, `lua/lpdfelib.c`, `lua/lpdfscannerlib.c`, `lua/mplibstuff.c`, `luasocket/`, `lua/liolibext.c`, `lua/loslibext.c`, `lua/lstrlibext.c`.
- **M8 (OpenType & HarfBuzz)**: `luafontloader/`, `luaharfbuzz/`.
- **M9 (PDF backend)**: `pdf/*`, `image/*`, `font/write*.c`, `font/mapfile.c`, `font/sfnt.c`, `font/tt_*.c`, `font/tounicode.c`, `lua/lpdflib.c`.
