# m4-pages: pages in the engine

Branch `w/m4-pages`, master merged with the alignments (`04ff5f2`). Main control of `lisptex-engine` now builds
pages with `lisptex-page` and ships them with `lisptex-shipout`. The engine writes a DVI file for
documents without math and alignments.

## Gate result

Level 1 against `luatex --ini`, 300 generated programs per family, fixed seed, DVI files compared
octet by octet with `SOURCE_DATE_EPOCH` pinned. Code as of the merge with master that has the
alignments.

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
lisptex-texlib
KEYS reference=544 subject=544 missing=0 extra=0
LOOKUP files=203 disagreements=0
GATE REGISTERS: programs=300 agreed=300 transient=0 diverged=0
GATE PRINTING: programs=300 agreed=300 transient=0 diverged=0
GATE TOKENS: programs=300 agreed=300 transient=0 diverged=0
GATE CALLBACKS: programs=300 agreed=300 transient=0 diverged=0
GATE ERRORS: programs=300 agreed=300 transient=0 diverged=0
GATE MISCELLANY: programs=300 agreed=300 transient=0 diverged=0
GATE MIXED: programs=300 agreed=300 transient=0 diverged=0
Passed:    16
Failed:     0
lisptex
Passed:    51
Failed:     0
```

29 engine families, 8,700 programs: 8,697 identical, 0 diverging, 1 timed out, 2 where the
reference crashed. `scripts/test/diff.sh --level=2 harness/samples/multipage.tex` is clean
(exit code, terminal, `main.aux`, `main.dvi`, `main.log`, `main.nodes`).

Read the numbers with these limits in mind:

- **The engine numbers come from three runs, not one.** The first run of all families was
  stopped in its last family (`page-tracing`) after two hours: a program on which both engines
  make pages without end ran to the 60 s limit, and shrinking repeated that. 28 families had
  finished; their lines above are from that run (the `timed-out` and `crashed` columns did not
  exist then and are filled in as 0). `page-tracing` and `hbox-material` were then run again
  alone, after the test support got a 20 s limit per program (`LISPTEX_ENGINE_TIMEOUT`), the
  two new columns and `LISPTEX_ENGINE_FAMILIES`. The engine code is the same in all three.
- **timed-out=1**: one `page-tracing` program does not end in the reference within 20 s
  (lisptex neither). Its output routine is
  `\output={\setbox0\vbox{\unvbox255 \unskip\unpenalty\global\setbox6\lastbox}\shipout\box0 \ifnum\count9<3 ... \box6 \fi}`
  with `\vsize=143pt` and insertions held over at `\end`. It is not compared. Programs of this
  kind are printed in the log of the run with the words `timed out after`.
- **crashed=2**: in `hbox-material`, `\setbox2\hbox dir TRT to 0pt{\boundary 0}` ends LuaTeX
  with `new_ligkern: Assertion \`cur!=null' failed` (signal 6). lisptex stops too, with exit
  code 1 and a type error from `lisptex.shape` (`NIL` bound to `B`) instead of an abort. The first
  run counted both programs as diverged. They are now counted as crashed, which only asks that
  lisptex fails as well; the messages are not compared.
- The out-of-scope rule is gone everywhere, so the 50 `align-errors` programs and the others
  that ship pages are now compared in full.
- Alignments outside `\setbox` (the end of `fin_align` with `buildpage_filter` `alignment` and
  `build_page`) are exercised by 12 fragments in `page-breaking` and `page-tracing`.
- Two bugs planted one at a time in `src/engine/page.lisp` were both caught: `\maxdepth`
  replaced by `\splitmaxdepth` for the page (16 of 20 `page-breaking`, 17 of 20 `marks` programs
  diverged), and the output routine started while one is active together with a lost tail update
  (the first three `page-breaking` programs diverged, then the probe process ended before it
  printed a count). No wider mutation run was made.

## What exists

New files in `src/engine/`:

| File | Content |
|---|---|
| `page.lisp` | `engine-page-host` (parameters, insertion registers, box registers, `\outputpenalty`, the start of `\output` with its nest level and group), `build-page`, `resume-after-output`, `split-box`, the mark commands, the page part of `\showlists` |
| `shipout.lisp` | `engine-ship-host` (parameters, `\count0` to `\count9`, `\mag`, callbacks, fonts, the output file), `ship-out`, `finish-shipping`, the whatsit commands and their execution at shipout, `\latelua` |

Changed in `src/engine/`:

- `state.lisp`: `page-builder`, `page-host`, `shipper`, `ship-host`. `dead-cycles`, `insert-penalties`, `last-glue`, `last-penalty`, `last-kern` and `last-node-type` are now symbol macros on the page builder. The `late-lua` queue is gone.
- `build.lisp`: `\vsplit`, `\pagediscards`, `\splitdiscards`, `\clearmarks`, `its-all-over` with the page test, the output group in `handle-right-brace`, `checked-page-filter` where LuaTeX has `checked_page_filter`, `nd:attach-disc-part`, `with-shape-errors`.
- `io.lisp`: `\special` (also `shipout` and `\deferred`), `\write`, `\openout`, `\closeout` make whatsits; `\immediate` runs and removes them; `\latelua`, `\lateluafunction`, `\savepos`.
- `scan.lisp`, `assign.lisp`, `expand.lisp`: `\pagegoal` and its seven relatives read and written, `\lastxpos`, `\lastypos`, `\topmark` to `\splitbotmarks`.
- `errors.lisp`: the end of the run goes through `finish-shipping` (`Output written on`, `No pages of output.`, `stop_run`).
- `nodelua.lisp`: `pre_output_filter`; the group of a pack filter can be a name (`output`, `split_off`, `split_keep`).
- `main.lisp`: trailing blanks of the first line are dropped, as LuaTeX does. The jump table is untouched.

In `src/texlib/`:

- `tex.lists`: `page_head`, `page_ins_head`, `hold_head`, `contrib_head`, `page_discards_head`, `split_discards_head`, `best_page_break`, `least_page_cost`, `best_size`, read and write.
- `tex.triggerbuildpage`, `tex.getpagestate`, `tex.splitbox`, `tex.shipout`, `tex.getmark`.
- `token.scan_list` (`local_scan_box`), which the node dumper of the harness needs.
- A `font` table with `getfont`, `getcopy` (name, size, design size only), `current`, `max`. It exists for the node dumper; the Lua font library is still not there.

Callbacks that now fire: `buildpage_filter` (all contexts), `pre_output_filter`, `vpack_filter` for `\vsplit`, `start_page_number`, `stop_page_number`, `stop_run` at the output report.

`\outputmode=1`: `\shipout` reports `lisptex: PDF output is not implemented yet` and drops the box. A change of `\outputmode` after the first page is the fatal error of LuaTeX.

## How the modules are joined

- The head of the outermost list of the nest is the contribution head of the page builder; the builder tells the engine when it changed the tail.
- The engine refreshes the packer and the node printer from eqtb before every call into the builder.
- `pg:start-output` only pushes the nest, begins the token list and scans the brace. The tokens run when `build-page` has returned.
- Mark token lists are counted in the node library's reference table, so `node.mark` in Lua shows the counts of LuaTeX.
- A `shipout-error` becomes `confusion`, `overflow` or `normal_error`; page 65536 ends the run with `jump_out` as `dvi_end_page` does.
- The DVI file is created empty at the first page and written at the end of the run.

## Tests

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c scripts/test/build.sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  LISPTEX_ENGINE_TRIALS=300 agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform \
  --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine
```

and the same with `LISPTEX_TEXLIB_TRIALS=300 LISPTEX_TEXLIB_LOOKUPS=200` and `lisptex-texlib`.

- **Chunks**: `LISPTEX_ENGINE_FAMILIES=page-tracing,marks` runs only those families, so a gate
  run can take the test slot one family at a time (about 70 s per family at 300 programs).
  `LISPTEX_ENGINE_TIMEOUT` is the limit per program and engine in seconds, 20 by default.
- **Rule for all families**: a program agrees when exit code, terminal, log and written files agree and every `.dvi` file is the same octets. The harness compares DVI files by presence only, so `same-opaque-files-p` in `tests/engine/support.lisp` and `tests/texlib/support.lisp` compares the octets. The out-of-scope rule is gone from M1, M2 and M3.
- **M4 families** (`tests/engine/pages.lisp`, fragments in `tests/engine/page-fragments.txt`): a program is four lists of atoms joined (4 to about 24 fragments). The first third chooses parameters, the rest makes the body; most body fragments are followed by one or two lines so that pages fill up. `\vsize` is 60pt unless a fragment changes it. Every program starts by reserving node memory in the reference, as `tests/page/oracle.lisp` does.

| Family | Body fragments | `\output` |
|---|---|---|
| `page-breaking` | 70 kinds of vertical material, page dimensions read and set, `\lastskip` family, `\showlists`, `\shipout` | one program in three |
| `insertions` | 34 insertion fragments mixed with material | one in two |
| `marks` | 26 mark fragments (`\marks`, `\clearmarks`, `\vsplit` marks, `tex.getmark`) mixed with material | one in two |
| `output-routines` | material, insertions and marks | always, one of 31 shapes or none |
| `whatsits` | 43 fragments: `\write` in all forms, `\openout`, `\closeout`, `\special`, `\latelua`, `\lateluafunction`, `\savepos` | one in three |
| `page-tracing` | all of the above and 22 Lua fragments (callbacks, `tex.lists`, `tex.splitbox`, `tex.shipout`), `\tracingpages=1 \tracingoutput=1` always | one in two |

  The other five families turn both tracing parameters on in half of the programs. The 38 parameter fragments include `\vsize`, `\maxdepth`, `\topskip`, `\holdinginserts`, `\savingvdiscards`, `\maxdeadcycles`, `\mag`, the offsets and the page size.
- **Pinned**: `tests/engine/programs/pages-*.tex` (three programs) and `builder-second-patterns-load.tex`, which was a divergence before master's fix. Pinned programs now also compare DVI octets.
- **Level 2**: `harness/samples/multipage.tex`, two pages with marks in a headline, footnotes as insertions, `\write` to an `.aux` file, `\special`, `\latelua`, `\savepos`, leaders, hyphenation.

## Known gaps

- **PDF output** is not wired; see above.
- **`\tracingstats`** greater than 1: the `Memory usage` numbers at shipout are zeros, and the node memory lines of the end are missing. The generators do not set it.
- **65536 pages**: the terminal and the log end as in LuaTeX. The DVI file has one `eop` more, since `lisptex-dvi` cannot finish a file inside a page. Not compared.
- **`tex.shipout` of a void box** does nothing. LuaTeX ships address 0 and stops with `no vlist or hlist in (xform) shipout`.
- **`tex.print` inside `\latelua`** is not read back at a defined place. Not generated.
- **`pdf.getpos`**: there is no `pdf` table. `\lastxpos`, `\lastypos` and `tex.lastxpos` work.
- **Virtual fonts** cannot be loaded by the engine, so `char-packet` is never asked.
- **SyncTeX**, `\dump`, math, alignments: unchanged.
- Output routines that add material on every call make both engines loop until page 65536. The log of such a run is 70 MB and the harness reads it whole, which exhausted the heap of the test process. The fragments that add material are limited by a counter. A size limit in the harness would be safer.

## Found in other modules, not changed there

- `lisptex.eqtb`: `+one-inch+` is 4736286. LuaTeX's `one_inch` is 4736287 (`(7227 * 65536 + 50) / 100`), so `\pageleftoffset` and its three relatives started at 72.26999pt, and `true-inch` is one too small at `\mag=1000`. The engine sets the four parameters itself (`initialize-page-offsets`) and corrects the inch in `one-true-inch`.
- `lisptex.print`: `normal-error` does not close the `\write` files. LuaTeX's `exit` flushes them. The engine closes them in `finish-output-file` after a fatal error.
- `lisptex.nodelib`: `node.new("whatsit")` without a subtype reports `[C]: in ?` and a tail call in the traceback where LuaTeX has `[C]: in function 'node.new'`.
- The engine reaches into `lisptex.page` for six slots that have no exported writer: `builder-best-size`, `builder-least-cost`, `builder-best-break`, `builder-page-tail`, `builder-page-discards`, `builder-page-discards-tail`, `builder-split-discards` (all for `tex.setlist`).

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
