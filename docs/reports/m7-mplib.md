# Report: m7-mplib

lisptex now has `mplib`, `luaharfbuzz` when it runs as luahbtex, every option of `luatex --help`, and LuaTeX's `loadfile` and `dofile`. All six items are done, except that the `\ETC.` test is skipped until m6-plain merges.

## For the lead

- **Turn on the `\ETC.` test after m6-plain merges.** Set `*traces-stop-at-limit*` in `tests/main/differential.lisp` to true. The change it needs is 4f65886 in `src/engine/print.lisp`; this branch does not touch `src/engine`. Run against m6-plain's binary with `LISPTEX_TRACE_LIMIT=1`, the test passes with 60 random programs.
- **Options after the file name no longer count as options.** luatex stops at the first operand, so `lisptex main.tex --ini` now puts `--ini` on the first line. Scripts have to give options first.
- **`src/engine/math.lisp:1006` can go.** It works around the meaning of the frozen `\right`, which `lisptex.eqtb` now has right.
- **Four gaps are left in `src/engine`:**
  - With `--file-line-error` the log announces the style, but errors still start with `! `. The host has no `file-line` method.
  - A run with `--output-format=pdf` and no pages ends with DVI's `No pages of output.` instead of the warning of the PDF backend.
  - `-recorder` lists only what Lua and kpse record. The engine does not record `main.tex`, the log or `\openout` files. The slots `%kpse-record-input` and `%kpse-record-output` of its kpse instance are set, so it only has to call them.
  - `make-printer` gets a fixed `:shell-status :restricted`; `src/main/libraries.lisp` corrects it before the banner.
- **`status.luatex_engine`** is set from `src/main/libraries.lisp` through the internal `lisptex.texlib::*status-fields*`, because `src/texlib` is not mine. An exported setter would be better.

## 1. mplib

`lualibs.so` has LuaTeX's MetaPost and `lmplib.c`. `scaled`, `double` and `decimal` work. `binary`, interval math, SVG and PNG are the stubs of `mplibstuff.c`, as in luatex.

- **Census:** the same names as texlua, including the metatables.
- **Random programs:** 300, of which 217 produce figures. Results, objects, bounding boxes, PostScript, logs and terminal output agree. 22 others kill texlua and are left out. `solve_path` agrees too; 3 of 300 cases crash or hang texlua.
- **PostScript with fonts** agrees for `prologues` 0 to 3 in a fresh process.
- **luamplib 2.39.0** loads under `--luaonly` with stand-ins for the tables of TeX (`tests/lualibs/gate/luamplib.sh`). 24 runs, 8 programs in 3 number systems, give identical logs of 56 KB. Two of the programs are wrong on purpose. The dev shell has no luamplib; the script takes it from the pinned nixpkgs.

**Two deliberate differences.** psout.w reads the font map only for the first MetaPost instance of a process. In luatex a later instance that needs it recurses until the stack overflows. `modules.nix` patches that one case, so lisptex reads the map and goes on.

`mp_gr_copy_dashes` in psout.w copies a dash pattern without the -1 that ends it. Reading `dash` of an object from `copy_objects` then runs on through memory until it meets a -1 or the end of the heap. Depending on the layout of the heap, luatex answers correctly, returns stray dashes or crashes. `modules.nix` copies the -1 too.

## 2. luaharfbuzz and luahbtex

- **HarfBuzz is 14.5.1** (`harfbuzzFull` of the pinned nixpkgs), not the 10.2.0 in the TeX Live source, because the reference luahbtex uses 14.5.1. A test fails if the two versions ever differ.
- **The switch:** `--engine=luahbtex` or `--engine=luatex`, spelled in full. Otherwise the program name decides: names with `luahb`, or starting with `lualatex`, are luahbtex. `status.luatex_engine` and the environment variable `engine` follow.
- **Tests:** glyphs, clusters, advances and offsets agree for 300 random cases with the fonts of the dev shell, and for 1500 cases with 39 fonts (TeX Gyre, Libertinus, STIX Two, Haranoaji, Inter). Census and wrong arguments agree too.

`flake.nix` has a new derivation with the test fonts from luaharfbuzz's own source (`LISPTEX_TEST_FONTS`).

## 3 and 4. eqtb

- **`\ETC.`:** `lisptex.eqtb` already passed the limit of 32; the engine ignored it. The test covers `\toks`, `\output`, `\everypar`, `\errhelp` and macros, local and global, with restores.
- **Frozen `\right`:** it is called `\right` and means `\Umiddle`. There is a unit test, and a comparison of five formulas in which TeX inserts it.

## 5. Command line

Every option of `luatex --help` is known, and a test reads that list from luatex. Random combinations are compared by what they leave to Lua: which libraries exist, the functions of `debug`, C modules, `tex.outputmode`, configuration variables and the time.

| Library | Available |
|---|---|
| `socket` | with unrestricted shell escape or `--socket`; never with `--safer` or `--nosocket` |
| all of `debug` | with `--luadebug`, unrestricted shell escape or `--luaonly` |

- **`--no-file-line-error` turns the style on.** luatex stores -1 and then tests for zero. lisptex does the same.
- **`--luaconly`** runs LuaTeX's own texluac, from a second library, `luac.so`.
- **Parsed, but without effect yet:** `--fmt`, `--synctex`, `--output-comment`, `--mktex`, `--debug-format`, `--check-dvi-total-pages` and `--luahashchars`.

## 6. loadfile and dofile

Both report files to the recorder, and in batch mode refuse standard input. The `.fls` lines that come from Lua are identical, including `INPUT (null)` for standard input.

## Results

Every suite passes with 0 failures:

| System | Checks | Trials |
|---|---|---|
| `lisptex-lualibs` | 163 | `LUALIBS_TRIALS=300` |
| `lisptex` | 218, with the `\ETC.` test skipped | `LISPTEX_MAIN_TRIALS=300` |
| `lisptex-engine` | 110 | `LISPTEX_ENGINE_TRIALS=10` |
| `lisptex-eqtb` | 756 | default |
| `lisptex-commands` | 3243 | default |
| `lisptex-lua` | 161 | default |
| `lisptex-luakpse` | 36 | default |
| `lisptex-texlib` | 16 | default |

`lisptex/tests` now needs `lisptex-harness` and `build/lisptex`. Where the known `src/engine` gaps would show (`--file-line-error`, `--output-format=pdf`), the option test compares only what Lua sees.
