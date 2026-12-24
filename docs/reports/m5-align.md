# m5-align: alignments in the engine

Branch `w/m5-align`, master merged at `9c726a9` (the Lua font library). `w/m4-pages` had not
landed on master when this was written, so the merge with the page builder is still to do; the
edits it will meet are listed under "Edits to existing files".

`\halign` and `\valign` work in the engine. Ported from the pinned LuaTeX 1.22.0 sources:
`tex/align.c` in full, `do_endv` and `run_halign_mmode` of `maincontrol.c`, and the alignment
check at the end of `get_next` in `textoken.c`.

## Gate result

Level 1 against `luatex --ini`, 300 generated programs per family, fixed seed, one run on the
final code (the merge commit `ba0773b`):

```
lisptex-engine exit 0
GATE MACROS: programs=300 agreed=290 out-of-scope=10 transient=0 diverged=0
GATE CONDITIONALS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE EXPRESSIONS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE REGISTERS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE CSNAMES: programs=300 agreed=290 out-of-scope=10 transient=0 diverged=0
GATE GROUPS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE TOKEN-LISTS: programs=300 agreed=298 out-of-scope=2 transient=0 diverged=0
GATE FILES: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MIXED: programs=300 agreed=297 out-of-scope=3 transient=0 diverged=0
GATE HBOX-MATERIAL: programs=300 agreed=289 out-of-scope=11 transient=0 diverged=0
GATE VBOX-MATERIAL: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE PARAGRAPHS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE HYPHENATION: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE UNBOXING: programs=300 agreed=270 out-of-scope=30 transient=0 diverged=0
GATE LUA-NODE-ACCESS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE NODE-CALLBACKS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE HALIGN: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE VALIGN: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE PERIODIC-PREAMBLES: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE ALIGN-ERRORS: programs=300 agreed=250 out-of-scope=50 transient=0 diverged=0
GATE ALIGN-CELLS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE ALIGN-MACROS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE ALIGN-CALLBACKS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
Passed:    60
Failed:     0
Skipped:    0
lisptex-texlib exit 0
KEYS reference=544 subject=544 missing=0 extra=0
LOOKUP files=43 disagreements=0
GATE REGISTERS: programs=300 agreed=299 out-of-scope=1 transient=0 diverged=0
GATE PRINTING: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE TOKENS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE CALLBACKS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE ERRORS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MISCELLANY: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MIXED: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
Passed:    16
Failed:     0
Skipped:    0
lisptex exit 0
Passed:    51
Failed:     0
Skipped:    0
```

Alignments: 2,100 programs, 2,050 identical, 50 out of scope, 0 diverging. M1 to M3 are
unchanged from the m3-builder report.

Read the numbers with these limits in mind:

- **Out of scope means the reference shipped a page**, which this branch cannot do. It is 50
  of 300 in `align-errors` (error recovery leaves material on the main vertical list) and none
  in the other alignment families. Those 50 programs are not compared at all.
- Every alignment is built inside `\setbox`, so the end of `fin_align` in outer vertical mode
  (the `buildpage_filter` call with `alignment`, `build_page`) is written and never run.
- Two bugs planted one at a time were both caught: float instead of integer division in the
  glue set of `\valign` cells (43 of 100 `valign` programs diverged), and span widths merged
  without subtracting the column (3 of 25 `halign` programs diverged). No wider mutation run
  was made.

## What exists

`src/engine/align.lisp` holds all the alignment code:

| Function | LuaTeX |
|---|---|
| `init-align`, `get-preamble-token`, `scan-u-template`, `scan-v-template` | `init_align`, `get_preamble_token`: `to`/`spread`, `\tabskip` changes (with `\globaldefs`), `\span` expansion, `&&` periodic preambles, the two `#` errors, the interwoven-preamble fatal error |
| `push-alignment`, `pop-alignment` | the align stack |
| `align-peek`, `init-row`, `init-span`, `init-col` | the same names; `\noalign` with its group, `\crcr`, `\omit`, `\everycr` |
| `insert-vj-template` | the same; called from `get-next` |
| `fin-col`, `lengthen-preamble`, `record-span-width`, `package-cell` | `fin_col`: periodic lengthening, the extra-tab error, unset boxes, span widths, adjust and pre-adjust material |
| `fin-row` | `fin_row`, with `append_to_vlist` at location `alignment` |
| `fin-align`, `settle-column-widths`, `merge-span-widths`, `package-preamble`, `set-row`, `set-cell-glue` | `fin_align`: column widths, the prototype row packed with the alignment's spec and `pack_begin_line`, unset rows and cells turned into boxes with glue set, empty boxes for spanned columns, running rules |
| `do-endv`, `run-halign-mmode` | the same |

Callbacks at the call sites of `align.c`: `hpack_filter` and `vpack_filter` with the groups
`align_set`, `fin_row` and `preamble`, `hyphenate`, `ligaturing`, `kerning` on cells and rows,
`append_to_vlist_filter`, `hpack_quality`, `vpack_quality`, and `buildpage_filter`.

Differences in representation, none visible in the compared output:

- The preamble is a list of tabskip glue and unset nodes from the start. What an align record
  holds besides its width is in a `column` structure beside the node, so no `align_record`
  node is ever made.
- The span nodes of a column are an alist from span count to width, not `span` nodes.
- The alignment stack is a chain of `alignment` structures in the new engine slot
  `cur-alignment`, not `align_stack` nodes.

Reproduced on purpose: the glue set of a `\valign` cell uses C's integer division, and
`\spacefactor` of the paragraph around a `\valign` is not touched by `fin_align`.

## Edits to existing files

Every edit outside the new files:

| File | Edit |
|---|---|
| `lisptex-engine.asd` | `align` after `paragraph` in the engine, `align` after `builder` in the tests |
| `src/engine/state.lisp` | one slot, `(cur-alignment nil)`, after `cur-box` |
| `src/engine/input.lisp` | `get-next` ends with the check of `get_next`: a tab mark or `\cr` with a zero `align_state` calls `insert-vj-template` and reads on |
| `src/engine/input.lisp` | `trace-token-list` no longer prints an empty line first. LuaTeX prints none; this changes `\tracingmacros=2` for every token register (`\everypar`, `\everyhbox`, ...), not only `\everycr` |
| `src/engine/main.lisp` | three jump table entries: `do-endv` for `endv` in vertical and horizontal mode, `run-halign-mmode` for `\halign` in math mode |
| `src/engine/build.lisp` | the `init-align` stub removed; the `\noalign` group ends with `align-peek` instead of the not-implemented error |
| `src/engine/errors.lisp` | `runaway` shows the template being scanned for a runaway preamble |
| `src/engine/nodelua.lisp` | `call-list-callback` resets the Lua stack before `luatex-error` when the callback has a warning tag, as `luanode.c` does. The error after the warning of a failing `hpack_filter`, `vpack_filter`, node filter or `append_to_vlist_filter` now prints `.` and not the message a second time |

The last two rows of `input.lisp` and `nodelua.lisp` are fixes to existing behaviour that the
alignment families exposed; they are not alignment code.

## Tests

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c scripts/test/build.sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  LISPTEX_ENGINE_TRIALS=300 agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform \
  --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine
```

The families are in `tests/engine/align.lisp`, on the generator of `builder.lisp` (lists of
atoms `(i a b)`), with fragments in `tests/engine/align-fragments.txt`. A preamble is made of
column fragments, a row of cell fragments with separators and a row end, so the numbers of
columns, cells, spans, omits and `\noalign`s come from the atoms.

| Family | What a program does |
|---|---|
| `halign` | `\halign` with a random spec in a `\vbox`: 1 to 4 columns out of 25 templates, rows of cells out of 56, `&`/`\span`/`\omit` separators, 27 row ends (`\noalign` material, `\crcr`), settings before it (`\tabskip`, `\everycr`, the tracing parameters), `\showlists` |
| `valign` | The same for `\valign`, in an `\hbox` or inside a paragraph |
| `periodic-preambles` | 40 whole preambles with `&&`, `\span` followed by macros, conditionals and `\the`, `\tabskip` with expanding glue; rows of up to 8 cells |
| `align-errors` | Up to ten of 95 statements: misplaced `&`, `\cr`, `\span`, `\noalign`, `\omit`, extra tabs, missing and doubled `#`, missing `\cr`, unbalanced braces in cells, runaway preambles, overfull and underfull alignments, `\halign` in a paragraph, `\valign` in vertical mode |
| `align-cells` | Templates that put cells in `\vtop`/`\vbox` with an `\hsize`; cells with paragraphs, nested `\halign` and `\valign`, `\vadjust`, marks, inserts |
| `align-macros` | Rows whose `&`, `\cr`, `\span`, `\omit`, `\noalign` come from macros, protected macros, `\let`, conditionals (taken and skipped branches), `\iffalse{\fi`, `\uppercase`, `\scantokens`, `\the\toks`, `tex.sprint`, `\aftergroup`, `\afterassignment`, changed catcodes |
| `align-callbacks` | Up to ten of 23 callback registrations, each followed by one of 17 alignments; the callbacks log their group and change or drop lists |

Pinned: `tests/engine/programs/align-basic.tex` (the example of `align.c`, `\valign`, an
alignment in a paragraph, error recovery) and `align-tracing-callbacks.tex`.

Found by the families and fixed: the runaway preamble without its tokens, the empty line in
token list tracing, the repeated message after a failing filter, and a crash where LuaTeX
reports `bad box` for a row whose list a callback removed.

## Known gaps

- **An alignment in a display** (`\halign` in math mode, `finish_display_alignment`, the
  `\displayindent` shift of rows and rules) is left to the math worker. `init-align` in math
  mode reports "an alignment in a display is not implemented yet". Math mode cannot be entered
  yet, so this was not run.
- **`Infinite glue shrinkage` in alignments**: the brief names this message, but LuaTeX's
  `align.c` has no such check, so there is nothing to port.
- **`tex.lists.align_head`** is not there; the preamble is not reachable from Lua.
- A `vpack_filter` or `hpack_filter` that changes the prototype row or the node types in a
  row beyond what the callback family does was not compared.
- Fragments that make LuaTeX loop were left out of `align-errors`: an `\everycr` that starts a
  row or ends one (`\everycr{x}`, `\everycr{\cr}`, `\everycr{\omit}`).

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
