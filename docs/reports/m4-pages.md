# m4-pages: pages in the engine

Branch `w/m4-pages` (master merged at `e03d6e6`). Main control of `lisptex-engine` now builds
pages with `lisptex-page` and ships them with `lisptex-shipout`. The engine writes a DVI file for
documents without math and alignments.

## Gate result

GATE-RESULT-PLACEHOLDER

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
