# m5-mathmode: math mode in the engine

Branch `w/m5-mathmode`, master merged twice: at `038def2` (pages and shipout in the engine) and at
`9939c8b` (fix-up batch 3).

Formulas work in the engine. `tex/texmath.c` of the pinned LuaTeX 1.22.0 is ported in full, with
the math entries of the `maincontrol.c` jump table and the display half of `align.c`. The engine
scans a formula into a math list; `lisptex-math` converts it (`mlist_to_hlist`); the engine puts
the result into the surrounding list, inline or displayed.

## Gate result

Level 1 against `luatex --ini`, 300 generated programs per family, fixed seed. The runs were made
in chunks with `LISPTEX_ENGINE_FAMILIES` so that each hold of the test slot stayed short; the
commit each chunk ran on is given, and see "What the gate does not show" below.

Math families:

```
GATE MATH-INLINE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-PARAMETERS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LISTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-DISPLAYS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-ALIGNMENTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-MACROS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-PAGES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LUA: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

Earlier families, on the final code:

```
GATE MACROS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE CONDITIONALS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE EXPRESSIONS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE REGISTERS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE CSNAMES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE GROUPS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE TOKEN-LISTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE FILES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MIXED: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE HBOX-MATERIAL: programs=300 agreed=298 transient=0 diverged=0 timed-out=0 crashed=2
GATE VBOX-MATERIAL: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PARAGRAPHS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE HYPHENATION: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE UNBOXING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LUA-NODE-ACCESS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE NODE-CALLBACKS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE HALIGN: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE VALIGN: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PERIODIC-PREAMBLES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-CELLS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-MACROS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-CALLBACKS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PAGE-BREAKING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE INSERTIONS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MARKS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OUTPUT-ROUTINES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE WHATSITS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PAGE-TRACING: programs=300 agreed=299 transient=0 diverged=0 timed-out=1 crashed=0
```

The pinned programs (`tests/engine/programs/*.tex`, three of them new: `math-inline-display`,
`math-shapemode-hang`, `math-getmath-spacing`) pass in every one of these runs.

### What the gate does not show

- `math-inline`, `math-parameters` and `math-lists` ran on `0b53c3c`; `math-displays` and
  `math-alignments` on `9939c8b`; the others and all earlier families on the final code. The two
  commits after `0b53c3c` are the merge of fix-up batch 3 (no engine files) and the change to the
  inserted `\right`, which only the recovery from a missing `\right` reaches. Those five families
  were not run again at 300 after it.
- `HBOX-MATERIAL` counts 2 programs as crashed: `luatex` itself aborts (signal 6) on `\boundary`
  and `\wordboundary` in an `\hbox`. `PAGE-TRACING` counts 1 program as timed out (lisptex, on
  an output routine that puts material back). No formula is involved in any of the three, nothing
  diverged, and `docs/reports/m4-pages.md` shows the same two counts for the same seed.
- Four fragments were taken out of the math families because LuaTeX's own behaviour on them
  cannot be reproduced; they are listed under "Known gaps".

## What exists

`src/engine/math.lisp` (new, about 1350 lines), in the order of `texmath.c`:

- The math state. The table of equivalents owns the math parameters and the family fonts, with
  their save stack. `current-math-state` brings the `lisptex-math` state up to date from it before
  a conversion; what `fixup_math_parameters` (on a family font assignment, through
  `host-math-family-changed`) and `finalize_math_parameters` set in the state is written back as
  assignments by `store-math-parameters`. Spacing parameters are glue values or the codes of
  `\thinmuskip`, `\medmuskip`, `\thickmuskip` in the table and glue specification nodes in the
  state. Font lookups go through `mt:find-font` and `mt:font-skew-char` on the engine font table.
- Entering math: `init-math`, `enter-ordinary-math`, `enter-display-math` (`\predisplaysize` from
  `actual-box-width` over the last line of the broken partial paragraph, `\displaywidth`,
  `\displayindent`, `\predisplaydirection`, `\everymath`, `\everydisplay`, `\Ustartmath` and its
  relatives), `push-math`, `new-save-level-math`, `unsave-math`, `flush-math`.
- Math characters: `scan-math`, `set-math-char`, `math-char-in-text`, `\mathcode` with `"8000`,
  `\mathchar`, `\Umathchar`, `\Umathcharnum`, `\mathchardef` and `\Umathchardef` tokens,
  `\delimiter`, `\Udelimiter`, `\fam` and `\variablefam`.
- Atoms: `math-left-brace`, `math-math-comp` (`\mathord` … `\mathinner`, `\underline`,
  `\overline`), `math-limit-switch`, `sub-sup` (also `\Usuperscript`, `\Unosuperscript` and the
  subscript forms), `math-radical` (`\radical`, `\Uradical`, `\Uroot`, the delimiter-over and
  -under family, with keywords), `math-ac` (`\mathaccent`, `\Umathaccent` with keywords),
  `math-fraction` (`\over` family, `\Uskewed`, options), `append-choices` and `build-choices`,
  `setup-math-style` (`\Ustack`), styles, `\nonscript`, `\vcenter`, `math-left-right` (`\left`,
  `\middle`, `\right`, `\Uleft` … `\Uvextensible` with keywords), `close-math-group` with
  `\mathflattenmode`, `fin-mlist`.
- Leaving math: `after-math` (math nodes with `\mathsurround` or `\mathsurroundskip`, the
  conversion, penalties), `finish-displayed-math` with `\eqno` and `\leqno`,
  `resume-after-display`, `finish-display-alignment`, the checks for `$$` and `\Ustopmath`.
- The dispatcher `math-command`, `run-non-math-math`, `insert-dollar-sign-par-end`,
  `print-math-style` (`\mathstyle`).
- Lua: the `mlist_to_hlist` and `make_extensible` callbacks; `lua-mlist-to-hlist`,
  `lua-family-font`, `lua-make-extensible` for the node library hooks.

In `src/texlib/tex.lisp`: `tex.setmath` and `tex.getmath`, `tex.mathstyle`, and the `mathdir` and
`mathstyle` fields of a nest level.

Three behaviours of LuaTeX that look like accidents are reproduced on purpose, each with a
comment at its place:

- `swap-hang-indent`: under `\shapemode` ±1 or ±3 LuaTeX's macro negates `\hangindent` itself
  when a display begins, without a save stack entry, so the paragraph after the display hangs on
  the other side.
- `fin-align` in a display with `\displayindent` ≠ 0: a rule is put in a shifted box, and when
  that rule ends the alignment the list tail stays on the rule, so what follows lands in the box.
- `math-left-right`: the `\right` that the recovery from a missing `\right` inserts acts as
  `\Umiddle`, so the recovery repeats to the limit of 100 errors. LuaTeX copies the frozen
  `\right` from `cur_val` after defining `\Uvextensible`, which leaves the location of `\Umiddle`
  there. The right place for this is the meaning of `+frozen-right+` in `src/eqtb/init.lisp`.

No symbols are exported; the engine package has no new entry points.

## Edits to existing files

| File | Edit |
|---|---|
| `lisptex-engine.asd` | depends on `lisptex-math`; `(:file "math")` after `align`; the test system loads `math` after `pages` |
| `src/engine/package.lisp` | local nickname `mt` for `lisptex.math` |
| `src/engine/state.lisp` | engine slot `math-state` |
| `src/engine/nest.lisp` | list state slots `math-style`, `math-dir`, `delim`; `\showgroups` is told whether a level was opened by `\left` |
| `src/engine/build.lisp` | `handle-right-brace` calls `build-choices` and `close-math-group`; `finish-vcenter` wraps the box with `math-vcenter-group`; `box-end` and `indent-in-hmode` wrap a box with `new-sub-box` in math mode; the stubs `init-math`, `math-command`, `run-non-math-math` are gone |
| `src/engine/main.lisp` | `\par` in math mode runs `insert-dollar-sign-par-end`; `\mathoption old` stores its value |
| `src/engine/convert.lisp` | `\mathstyle` prints the current style |
| `src/engine/paragraph.lisp` | `line-break` hands the directions left open by the lines before a display to the line breaker and keeps those it returns (`dir-save` of the enclosing list) |
| `src/engine/align.lisp` | `\halign` in a display: the "Improper \halign inside $$'s" check, rows and rules shifted by `\displayindent`, `finish-display-alignment` instead of the stub |
| `src/engine/nodelua.lisp` | the node library hooks `:mlist-to-hlist`, `:family-font`, `:make-extensible` |
| `src/texlib/tex.lisp` | `setmath`, `getmath`, `mathstyle`, nest fields `mathdir` and `mathstyle` |

## Tests

`tests/engine/math.lisp` with `tests/engine/math-fragments.txt`, after the pattern of
`builder.lisp` and `align.lisp`. A formula is grown from the numbers of the atoms (44
constructions, to depth 3), so a shrunk list of atoms is a shrunk formula; settings, the context
of displays, errors and macros are fragments.

| Family | What it runs |
|---|---|
| `math-inline` | random formulas in `\setbox\hbox{$…$}`: atoms, scripts, fractions, radicals, accents, delimiters, styles, choices |
| `math-parameters` | font parameters, `\Umath…` settings and spacing, family fonts, math codes, modes; then a formula and reads |
| `math-displays` | displays in `\setbox\vbox`, with and without `\eqno`/`\leqno`, at random widths, hanging indentation and paragraph shapes, directions |
| `math-alignments` | `\halign` in a display |
| `math-errors` | 244 faulty or unusual inputs and their recovery |
| `math-macros` | plain-TeX style `\mathpalette`, `\phantom`, `\cases`, `\eqalign`, primes through an active `'`, `\ifmmode`, `\mathchoice` |
| `math-lists` | `\showlists` of open math lists |
| `math-lua` | the callbacks, `tex.setmath`/`getmath`, `node.mlist_to_hlist`, `node.family_font`, `node.make_extensible` |
| `math-pages` | displays on the main vertical list with the page builder and output routines of `pages.lisp`; transcript and DVI |

One family or several:

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  LISPTEX_ENGINE_TRIALS=300 LISPTEX_ENGINE_FAMILIES=math-inline,math-displays \
  agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform \
  --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine
```

Real output of the last such run (`math-lua,math-pages`):

```
GATE MATH-PAGES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LUA: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
;; Summary:
Passed:   110
Failed:     0
Skipped:    0
```

## Known gaps

In this work:

- `\tracingassigns`: LuaTeX traces every `def_math_param` that a family font assignment or the
  finalizing before a conversion makes. `store-math-parameters` assigns them with the tracing off.
  Not tested.
- A failing `mlist_to_hlist` callback: LuaTeX then uses whatever the last conversion left behind
  `temp_head`, freed nodes included. Here the formula comes out empty. The fragment that raised an
  error in the callback was removed from `math-lua`.
- `tex.getmath` of a spacing parameter gives nil when it names a glue parameter that was never
  assigned, as LuaTeX does; this goes by the identity of the initial zero glue, and was checked
  for unassigned parameters and for assigned ones, not for a parameter restored by a group.
- OpenType math fonts wait, as the brief said; only the cmr/cmmi/cmsy/cmex kind was run.
- LuaTeX 1.22 has no primitive for primes in `texmath.c`; primes are the plain-TeX active `'`,
  which `math-macros` runs.

For other modules (not edited here):

- `lisptex-nodes`, show of noads: LuaTeX's `print_delimiter` reads the fence fields (height,
  depth, options, class) of a plain delimiter node, that is, memory behind the node, and prints
  things like `\radicalheight=0.00233 "270370`. `\showlists` of an open math list that holds a
  radical-like noad or a fence can therefore differ. The fragments `\left(a\showlists\right)` and
  `\eqno(1)\showlists` were removed for this; the remaining ones agreed in every run.
- `lisptex-eqtb`: with `\tracingassigns=1`, LuaTeX abbreviates the token list of
  `{into \output={…}}` with `\ETC.`; lisptex prints it in full. `math-pages` sets its display
  parameters after the output routine to stay clear of it.
- `lisptex-eqtb`: the meaning of the frozen `\right` (see above).
- LuaTeX itself: `node.make_extensible(font, 0x7A, …)` on cmex10 segfaults, and
  `\everymath{$$} $ a $` never ends in either engine; both fragments were removed.

## Environment

The build once produced a binary without `lisptex.texlib::flag` after an incremental rebuild that
followed the merge of master: the compiler reported the function as undefined and every Lua
print failed. Touching `src/texlib/package.lisp` to recompile the system cured it; the cause was
not found. It did not come back in the later builds, which include a second merge.

The first build waited 2 h 50 min for the test slot behind a 300-trial run of the whole engine
suite; the `LISPTEX_ENGINE_FAMILIES` knob that came with the pages merge removes that.
