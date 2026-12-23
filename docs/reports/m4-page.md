# m4-page: the page builder

## What exists

`lisptex-page` (package `lisptex.page`, `src/page/`), on `lisptex-nodes`, `lisptex-pack` and `lisptex-arith`. Ported from `tex/buildpage.c` and the splitting part of `tex/packaging.c` of LuaTeX 1.22.0:

- `build_page` with the page totals, the three page states, `\topskip`, the discards and the kern that waits for its successor.
- Insertions: the page insertion list, `\count`/`\dimen`/`\skip` of a class, split insertions, `\floatingpenalty`, `\holdinginserts`.
- `fire_up`: `\outputpenalty`, marks, filling the insertion boxes, the output box, held-over insertions, the dead cycle check, and the hand-over to the output routine or to shipout.
- The builder's half of `resume_after_output`.
- `vert_break`, `vsplit` (`to` and `upto`) with split marks, `prune_page_top`, `\savingvdiscards`.
- The `\tracingpages` lines and the display of deleted boxes.

It does not depend on the engine. What the engine supplies comes through one protocol class.

## Exported API

**Host protocol.** Subclass `page-host` and implement:

| Generic function | Meaning |
|---|---|
| `parameter host name` | `:vsize :max-depth :split-max-depth :tracing-pages :holding-inserts :saving-vdiscards :max-dead-cycles :output-box :ignore-primitive-error` |
| `glue-parameter host name` | `:top-skip`, `:split-top-skip`: a glue or glue-spec node, NIL for zero |
| `insert-count`, `insert-dimen`, `insert-skip host n` | Registers of an insertion class |
| `box-register host n`, and its `setf` | Direct access to `box(n)`, no save stack |
| `define-output-penalty host value` | Global assignment of `\outputpenalty` |
| `output-routine-p host` | Is `\output` non-empty |
| `start-output host` | Push the nest, begin the `\output` token list in an output group, scan the brace |
| `ship-out host box` | The default output; must set `(setf (dead-cycles builder) 0)` as `ship_out` does |
| `report-page-error host id message help &key ignored` | `print_err`, help, `error()`; the builder continues on return. Default: `cerror` with a `page-error` |
| `contribution-tail-changed host tail` | The builder changed `nest[0].tail`. Optional |
| `retain-tokens`, `release-tokens host tokens` | Token reference counts of marks. Optional |

`simple-host` implements all of it with tables; tests and callers without an engine can use it.

**Builder.** `(make-page-builder host &key packer printer marks buildpage-filter build-page-insert)`.

- `packer` is a `lisptex.pack` packer. The engine keeps its parameters current; the builder sets `vbadness`, `vfuzz` and `output-active` on it where LuaTeX does. Its `pre-output-filter` and `vpack-filter` hooks are the callbacks of the output box and of `\vsplit` (groups `"output"`, `"split_off"`, `"split_keep"`).
- `printer` is a nodes printer that also implements pack's `put-fresh-line`, `begin-diagnostic`, `end-diagnostic`.
- `buildpage-filter` is called by `run-page-filter builder context`; `build-page-insert` gets class and position and returns the `\skip` register to use.

| Function | Notes |
|---|---|
| `contribution-head`, `append-contribution builder node` | The head node of the outermost vertical list, and `tail_append` on it |
| `build-page builder` | `build_page` |
| `fire-up builder node` | Called by `build-page` |
| `resume-after-output builder list` | After the engine closed the output group: `list` is the material the routine built. The engine then pops the nest, calls `(run-page-filter builder :after-output)` and `build-page` |
| `vsplit builder n height &optional mode` | `:exactly` or `:additional`; the remainder stays in `\box n` |
| `vert-break builder list height max-depth`, `best-height-plus-depth` | |
| `prune-page-top builder list &key split-top-skip keep-discards` | |
| `page-dimen builder which` (setf-able) | `\pagegoal` etc. by index 0-7 or `:goal :total :stretch :fil-stretch :fill-stretch :filll-stretch :shrink :depth`; `raw-page-dimen` skips the empty-page rule |
| `dead-cycles`, `insert-penalties` (setf-able) | |
| `last-glue last-penalty last-kern last-node-type` | For `\lastskip` etc. when the outer list is empty |
| `page-contents page-list page-tail page-insert-head hold-head best-page-break least-page-cost best-size page-max-depth output-active-p` | State, also for `tex.lists` |
| `page-discards`, `split-discards`, `take-page-discards`, `take-split-discards` | The latter two are `\pagediscards` and `\splitdiscards` |
| `builder-marks`, `mark-text marks kind class` | Kinds `:top :first :bot :split-first :split-bot`. Second value: is the mark set. Also `set-mark`, `delete-mark`, `clear-marks`, `mark-classes` |

Error identifiers: `:infinite-shrink-on-page :infinite-shrink-in-insert-skip :infinite-shrink-in-split :insert-into-hbox :output-box-not-void :output-box-not-used :output-loop :vsplit-needs-vbox`.

## Notes for the engine

- `start-output` is called from inside `build-page`. It must only set things up; the routine's tokens run after `build-page` returns.
- The engine decides when to call `build-page` and the page filter, as in `maincontrol.c` (after boxes, penalties, insertions, paragraphs, `\end`).
- `\lastskip` and friends read the builder only when the outer list is empty; the rest of that rule is the engine's.
- The record of a class changes identity when its insertion is split (a new `split_insert` node replaces the `page_insert` node), because the two types are different structures in `lisptex-nodes`.

## LuaTeX behaviour reproduced on purpose

- Stretch of order `fi` is added to the `fil` total of the page; `vert_break` keeps the two apart.
- Infinite shrink on the page zeroes the whole glue node, width included, after its stretch and shrink were added to the totals. In a box being split only the order is reset.
- `\vsplit` packs the remainder with `\maxdepth`, not with an unlimited depth.
- A penalty chosen as the break is changed to 10000.
- With a negative depth limit the first candidate break of `vert_break` is measured before the limit applies.

## Known gaps

- Not compared with LuaTeX, only ported and covered by examples: the `build_page_insert` and `buildpage_filter` hooks, the filters of the packer, `\ignoreprimitiveerror`, token reference counting.
- Boundary nodes and whatsits other than `\special` are handled as the source says but are not generated by the tests.
- Dimensions near 2^30 are not generated; the totals wrap at 32 bits as C does on this platform.
- The error texts are compared up to the message line; context and help lines belong to the engine.
- `contribute_filter` belongs to `post_line_break`, not to this module. Shipout, `\pagediscards` as a command, `its_all_over` and `\lastnodetype` of a non-empty list are the engine's; the test driver has small versions of the first three.
- Bodies mirrored by direction: `is_mirrored` is constant 0 in LuaTeX 1.22.0, so there is nothing to port.

## Tests

```
TMPDIR=/home/taylor/.cache/lisptex-tmp flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 \
  agent-job -- nix develop -c make test JOBS=1 SYSTEMS="lisptex-page"
```

`LISPTEX_PAGE_TRIALS` (default 300) sets the cases per model property, `LISPTEX_PAGE_ORACLE_TRIALS` (default 120) the LuaTeX runs per oracle property. Every reference run has `timeout 60` and `ulimit -v 2000000`, and its scratch directory is under `TMPDIR`.

Without the reference:

- `vert-break` and the pages of a list against a model that measures every candidate prefix from scratch and applies TeX's rule (try candidates in order until one is forced or does not fit, the last cheapest wins).
- No node lost or duplicated: every node made ends in exactly one of the pages, the insertion boxes, the builder's lists or the discards, or is freed; boxes, rules, marks and specials are never freed. The same for `\vsplit`.
- Examples for the accessors, hooks, errors and the output hand-over.

Against LuaTeX: random boxes, rules, glue of all orders, kerns, penalties, marks in three classes, specials, insertions in three classes with random `\count`, `\dimen`, `\skip`, `\splittopskip`, `\splitmaxdepth`, `\floatingpenalty`, `\vsplit ... to/upto`, parameter changes in mid-page, boxes left in `\box255` or an insertion register, `\holdinginserts`, `\savingvdiscards`, `\maxdeadcycles` 25, 2 and 0. Compared is the transcript: all `\tracingpages` lines, error messages, and

- with no `\output`: the shipped boxes under `\tracingoutput`;
- with `\output`: `\showbox` of box 255 and of the insertion boxes, the page discards, all marks, `\outputpenalty`, `\insertpenalties`, `\deadcycles` and the eight page dimensions; the routine then discards the page, or puts it back with `\unvbox255\penalty\outputpenalty` under a new `\vsize`, and may or may not empty the insertion boxes and reset `\deadcycles`.

Status lines in the material check the page dimensions and `\lastpenalty`, `\lastkern`, `\lastskip`.

Default run (300 cases per model property, 120 LuaTeX runs per oracle property):

```
  0.014 ✔ LISPTEX.PAGE.TESTS::VERT-BREAK-FINDS-THE-CHEAPEST-BREAK
  0.013 ✔ LISPTEX.PAGE.TESTS::PAGE-BREAKS-ARE-THE-CHEAPEST
  0.046 ✔ LISPTEX.PAGE.TESTS::NO-NODE-IS-LOST-OR-DUPLICATED
  0.009 ✔ LISPTEX.PAGE.TESTS::VSPLIT-KEEPS-EVERY-NODE
  6.347 ✔ LISPTEX.PAGE.TESTS::BUILDER-DECISIONS-AGREE-WITH-LUATEX
  6.440 ✔ LISPTEX.PAGE.TESTS::OUTPUT-ROUTINE-MATERIAL-AGREES-WITH-LUATEX
  ... eight example tests ...
Passed:    57
Failed:     0
Skipped:    0
PASS      lisptex-page               14s
```

Larger runs: 3000 model cases and 400 LuaTeX runs per oracle property before specials and boxes left in registers were generated, 2000 and 300 after. No disagreement with LuaTeX in either.

24 bugs planted one at a time in `src/page` (tie rule of the two break searches, `fi` total, insertion penalties, mark updates, `\topskip` and `\splittopskip` widths, depth limit, insertion scaling and splitting, held-over count, `\vsplit` depths, accessors, error recovery, legal breakpoints) at 400 and 80 cases: all made the suite fail, 23 through a named property or example, one (every glue a legal break) by not terminating normally. The unmodified control passed.

Found while testing, both in the test side and fixed there:

- `\lastskip`, `\lastkern` and `\lastpenalty` read 0 inside `\write`, because TeX sets the mode to 0 while it expands the text. The oracle reads them in an `\edef`.
- The first model applied a negative depth limit to an empty prefix; `vert_break` does not.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it. During this work `/tmp` (tmpfs) was full from other sessions, so all runs wrote under `/home/taylor/.cache/lisptex-tmp`.
