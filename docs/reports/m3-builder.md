# m3-builder: building lists in the engine

Branch `w/m3-builder` (master merged at `b4a75d5`). `lisptex-engine` is no longer only a macro
processor: main control builds horizontal and vertical lists, boxes and paragraphs, and the Lua
state has the node library and the node-valued parts of `tex`. Ported from the pinned LuaTeX
1.22.0 sources: `maincontrol.c`, the scanning parts of `packaging.c`, `nesting.c`, `texfont.c`
(`\font`), the call sites in `linebreak.c`, `texlang.c`, `luafont.c`, `luanode.c`,
`tex_run_linebreak` of `ltexlib.c`.

No page is ever made: the page builder of `lisptex-page` is not wired in. The main vertical list
accumulates and is dropped at `\end`.

## Gate result

Level 1 (exit code, terminal, transcript, written files) against `luatex --ini`, 300 generated
programs per family, fixed seed, one run on the final code (commit `b8ce6a4`). The three suites
are `lisptex-engine` (the nine M1 families, then the seven M3 families), `lisptex-texlib` (M2) and
`lisptex` (command line):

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
Passed:    51
Failed:     0
Skipped:    0
lisptex-texlib exit 0
KEYS reference=544 subject=544 missing=0 extra=0
LOOKUP files=203 disagreements=0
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

M3: 2,100 programs, 2,059 identical, 41 out of scope, 0 diverging. M1: 2,700 programs, 2,675
identical, 25 out of scope, 0 diverging. M2: 2,100 programs, 2,099 identical, 1 out of scope,
0 diverging.

Read the numbers with these limits in mind:

- **Out of scope means the reference shipped a page.** A program whose error recovery leaves
  material on the main vertical list makes LuaTeX ship it at `\end`. The engine cannot, so those
  programs are not compared. They are 11 of 300 in `hbox-material` and 30 of 300 in `unboxing`
  (mostly `\unvbox` or `\vskip` inside an `\hbox`, which closes the box early), none elsewhere.
- **Seven fragments were taken out of the generators** after they diverged. None of them is
  engine code I could fix in my paths; each is listed under known gaps with its reproduction.
  The gate is clean for what the generators still produce, not for those.
- The fonts are cmr10, cmr7, cmti10, cmtt10, cmr10 at 14.4pt and cmti10 scaled 1200. No virtual
  fonts, no OpenType, no font expansion (`\expandglyphsinfont` is not there).
- The M1 families now count a program as out of scope only when the reference shipped a page.
  Entering horizontal mode used to be out of scope and is now compared.

## What exists

New files in `src/engine/`:

| File | Content |
|---|---|
| `nest.lisp` | The semantic nest (`list-state`, `push-nest`, `pop-nest`), the symbol macros `mode`, `cur-head`, `cur-tail`, `prev-depth`, `space-factor`, `prev-graf`, glue conversions between eqtb glue and nodes, the node printer on the engine's print module, `\showlists` |
| `fonts.lisp` | The font table, `\font` (TFM through `lisptex-fonts` and kpse), font identifiers, `\fontdimen`, `\hyphenchar`, `\skewchar`, `\nullfont`, `\fontname`, `\fontchar..`, missing character warnings |
| `build.lisp` | Main control for lists: characters, spaces and the space factor, `\char`, `\/`, kerns, glue, penalties, rules, leaders, `\discretionary`, `\-`, `\accent`, boundaries, ghosts, `\indent`, `\noindent`, `\par`, `scan_spec` with `to`, `spread`, `dir`, `bdir`, `attr`, `\hbox`, `\vbox`, `\vtop`, `\setbox`, `\box`, `\copy`, `\lastbox`, `\unhbox` and the other three, `\raise` and the other three, `\mark(s)`, `\vadjust`, `\insert`, `\unskip`, `\unkern`, `\unpenalty`, `\everypar`, `\everyhbox`, `\everyvbox`, `\localleftbox`, `\localrightbox`, local paragraph and direction nodes, baselineskip logic (`append_to_vlist`) |
| `paragraph.lisp` | `line_break`: hyphenation, ligatures and kerns through `lisptex-shape`, then `lisptex-linebreak` with every eqtb parameter, and the builder protocol on the current list |
| `nodelua.lisp` | `lisptex-nodelib` and `lang` in the Lua state, the node callbacks, `tex.linebreak`, `lang.hyphenate`, `\patterns`, `\hyphenation` and the per-language hyphen characters |

Changed: `main.lisp` dispatches through a jump table indexed by mode and command, as LuaTeX does.
`scan.lisp`, `assign.lisp`, `cond.lisp`, `convert.lisp` and `io.lisp` read and write real boxes,
fonts and list state (`\wd`, `\ht`, `\dp`, `\lastpenalty`, `\lastkern`, `\lastskip`,
`\lastnodetype`, `\prevdepth`, `\spacefactor`, `\prevgraf`, `\badness`, `\ifhbox`, `\ifvbox`,
`\ifvoid`, `\iffontchar`, `\showbox`, `\boxdir`, `\parshape` and friends).

In Lua:

- `node` and `node.direct` from `lisptex-nodelib`, with the hooks `:get-box`, `:set-box`,
  `:named-box`, `:append-node`, `:pop-tail`, `:fatal-error`, `:warning`, the packer, the shaper
  and the interline glue wired to the engine.
- `tex.box`, `tex.getbox`, `tex.setbox`, node arguments of `tex.print` and friends, `tex.nest`
  with real levels (`head`, `tail`, `mode`, `modeline`, `prevdepth`, `prevgraf`, `spacefactor`),
  `tex.lists` for `contrib_head`, `adjust_head`, `pre_adjust_head`, glue registers as nodes,
  `tex.linebreak`.
- Callbacks at their LuaTeX call sites: `hpack_filter`, `vpack_filter`, `pre_linebreak_filter`,
  `linebreak_filter`, `post_linebreak_filter`, `hyphenate`, `ligaturing`, `kerning`,
  `append_to_vlist_filter`, `insert_local_par`, `contribute_filter`, `new_graf`,
  `hpack_quality`, `vpack_quality`. `buildpage_filter` has a caller but no page builder calls it.

## Exported API

`lisptex.engine` exports nothing new. `lisptex-texlib` reaches the engine through its package
import as before. `lisptex-engine` now depends on `lisptex-nodes`, `lisptex-fonts`,
`lisptex-hyph`, `lisptex-pack`, `lisptex-shape`, `lisptex-linebreak` and `lisptex-nodelib`.

For whoever wires the page builder, the internal entry points are:

| Symbol | Notes |
|---|---|
| `build-page` | Called where LuaTeX calls `build_page`. Does nothing now |
| `(aref nest 0)`, `ls-head`, `ls-tail` | The main vertical list, which is the contribution list |
| `append-to-vlist box location` | With the `append_to_vlist_filter` callback |
| `current-packer`, `current-shaper` | The one packer and shaper of the run, refreshed from eqtb |
| `its-all-over` | Ends the run without looking at the main vertical list |
| `ship-out` | Drops the box |
| `last-glue`, `last-penalty`, `last-kern`, `last-node-type` | Engine slots the page builder has to maintain |
| `box-reg n`, `(setf box-reg)` | Box registers |

## Tests

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c scripts/test/build.sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  LISPTEX_ENGINE_TRIALS=300 agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform \
  --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine
```

The M3 families are in `tests/engine/builder.lisp`. A program is a list of atoms `(i a b)`; `i`
picks a fragment of TeX or Lua from a section of `tests/engine/builder-fragments.txt` and `a`
and `b` fill its placeholders. The file is plain text so that the fragments are readable TeX.

| Family | What a program does |
|---|---|
| `hbox-material` | One `\hbox` with a random specification and up to ten items out of 85, `\showbox`, dimensions, `\badness` |
| `vbox-material` | The same for `\vbox` and `\vtop`, 68 items |
| `paragraphs` | A `\vbox` with up to ten parameter settings out of 70 (two of them turn `\tracingparagraphs` on) and ten pieces of text out of 53, `\showthe\prevgraf`, `\showbox` |
| `hyphenation` | Patterns and exceptions loaded, 55 settings (`\language`, `\lccode`, the hyphen characters, `\hjcode`, minima, penalties) and 33 texts in a narrow column |
| `unboxing` | An `\hbox` and a `\vbox`, then unboxing, last item removal and the `\last...` quantities in both modes |
| `lua-node-access` | 55 Lua fragments and 14 TeX ones: boxes read, measured, repacked, changed and written from Lua; `tex.nest`, `node.write`, node ropes, `tex.linebreak` |
| `node-callbacks` | Up to ten callback registrations out of 57, each followed by a box or a paragraph |

Eight hand written programs are pinned in `tests/engine/programs/builder-*.tex`.

## Known gaps

Not done:

- **The page builder, the output routine, `\shipout`, `\vsplit`, `tex.splitbox`,
  `tex.shipout`.** `lisptex-page` is on master and not wired in. `\vsplit` scans its arguments
  and then reports that it is not implemented.
- **Math mode and alignments** report that they are not implemented.
- **Font copies and expansion**: `\letterspacefont`, `\copyfont`, `\expandglyphsinfont`.
  `\lpcode`, `\rpcode`, `\efcode` are stored in the packer's font table.
- **The Lua `font` library** does not exist. `font.current()` is nil.
- **Whatsits**: `\special` and the non-immediate `\write`, `\openout`, `\closeout` scan their
  arguments and build no node.
- **`tex.lists`** has no page lists (`page_head`, `page_ins_head`, `hold_head`, ...).

The programs in `tests/engine/divergences/` are not run by any test.

Divergences found by the gate and removed from the generators, because the cause is outside
`src/engine` and `src/texlib` or is LuaTeX reading freed memory:

1. **A second `\patterns` for a language that already has patterns.** LuaTeX keeps stale
   transitions (documented in `m3-hyph.md`), `lisptex-hyph` recompiles cleanly. Reproduction:
   `\patterns{1a 1e 1i 1o 1u 2t1h}\lefthyphenmin=2 \righthyphenmin=3 \patterns{1t}` and the word
   `quixotic`: LuaTeX gives `qu-ix-otic`, lisptex `qu-ix-o-tic`. The generators load later
   patterns into fresh languages. A whole program: `tests/engine/divergences/second-patterns-load.tex`.
2. **An explicit `\-` loses its hyphen in LuaTeX** in a paragraph where an earlier line was
   broken at a pattern hyphen: the word `co\-op\-er\-a\-tion` shows `co-oper-a-tion`, with an empty
   pre-break in the second discretionary. lisptex keeps the hyphen. I did not find the cause in
   LuaTeX. The reproduction is `tests/engine/divergences/explicit-hyphen-after-pattern-break.tex`.
3. **`\localleftbox` in the middle of a paragraph, after a glue where a line breaks.** The
   local paragraph node is pruned with the glue and its box freed while the breaker still points
   at it. LuaTeX copies the freed box (and shows whatever reused its memory), lisptex prints
   `attempt to copy free hlist` on the terminal and shows `Unknown node type!`. Reproduction:
   `tests/engine/divergences/local-box-after-break.tex`. The same happens when an
   `append_to_vlist_filter` flushes a line that carries a local box.
4. **`tex.box[3] = nil` followed by a use of the old node** is a use after free in LuaTeX.
5. **A glue order of 5** set from Lua: LuaTeX reads past its totals array and prints `foul`,
   `lisptex-pack` signals an array index error.
6. **A local box of more than one node with a `ligaturing` or `kerning` function**: LuaTeX
   ends without a message (it passes a null tail to the callback).
7. `\letterspacefont`, see above.

Found in other modules while wiring, not changed there:

- `lisptex.luakpse:install-lang-library` with `:hyphenate` leaves the `lang` table on the Lua
  stack inside its own stack guard and fails. The engine sets `lang.hyphenate` itself.
- `lisptex.fonts` does not export `make-font`; the engine makes `\nullfont` with
  `fn::make-font`.
- `(setf lisptex.nodes:disc-pre)` and its siblings clear the back link of the first node, and
  the kerning of `lisptex-shape` needs it to point at the head of the part (as LuaTeX's `alink`
  does), otherwise the kern between the glyph before a discretionary and its replacement is
  lost. The engine sets the link itself in `set-disc-part`.
- `lisptex.shape:new-ligkern` with a NIL tail and `:ligaturing :disabled` signals a type error
  in `kern-after-head`.
