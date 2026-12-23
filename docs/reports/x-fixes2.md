# x-fixes2: cross-module fixes

| Item | Result |
|---|---|
| 1. `install-lang-library` with `:hyphenate` | Fixed |
| 2. Exports of `lisptex.fonts` | `make-font` added, the only symbol the engine reached with `fn::` |
| 3. Back link of discretionary parts | The setters were right and are unchanged; `attach-disc-part` is new |
| 4. `new-ligkern` without a tail | Fixed |
| 5a. Second `\patterns` for a language | Now as in LuaTeX, no difference in 20,000 cases |
| 5b. Exceptions past the end of a word | The port was right except for one error, no difference in 44,400 cases |
| 6. Deadlines and shrinking of generated tests | Moved to `tests/nodes`; every user of `batch-generator` has them |
| 7. Log of a failing suite | Kept whole, its path is printed |
| 8. Glue order outside 0 to 4 | A `pack-error`; LuaTeX's result is not defined |

## For the lead

- **Item 3 differs from the brief.** LuaTeX fills discretionaries in two ways, and only one leaves the back link (see below). The engine can replace its `set-disc-part` with `nd:attach-disc-part`, which takes the same arguments.
- **`shape-error` is not handled in `src/engine`.** An exception can now signal it where LuaTeX stops with a failed assertion, for example `a{-}{}{b}--` at the end of a list. Before, this was a type error.
- `fn::make-font` in `src/engine/fonts.lisp` can become `fn:make-font`, and the engine's own `lang.hyphenate` can go through `install-lang-library`.
- `tests/engine/divergences/second-patterns-load.tex`: no longer diverges. The log is the same as LuaTeX's, so it can become a pinned program.
- `tests/page` still has its own copy of the deadline and shrinking code. It can import `every-case-right-p` from `lisptex.nodes.tests` instead.

## Discretionary parts (item 3)

| Who fills the part | Back link of its first node |
|---|---|
| `set_disc_field`: every write from Lua, the hyphenator | cleared |
| `copy_node` | cleared |
| `maincontrol.c`: `\-`, `\discretionary`, automatic hyphens | the head of the part |

`(setf disc-pre)` and its siblings are `set_disc_field`. Lua and the hyphenator go through them, so pointing them at the head would add kerns that LuaTeX does not have.

`(attach-disc-part disc part list)`, with `part` one of `:pre`, `:post` and `:replace`, is the other way. After it, `lisptex-shape` keeps the kern between the glyph before a discretionary and its replacement without help.

The test compares 401 discretionaries filled each way, 802 in all, with cmr10 in LuaTeX.

## Patterns loaded in steps (item 5a)

The result is defined by `hnj_hyphen_load`, no stray memory is involved:

- Each load builds a complete automaton of all patterns so far and adds it behind the states that exist.
- Only the start is shared, and there the first transition for a character wins.
- So a character that already started a pattern leads into the automaton of that earlier load for good. New patterns that start with it have no effect, and a changed pattern keeps its old numbers.
- `clear_patterns` starts afresh. So does loading what `lang.patterns()` returns into a new language, as a format does.

`m3-hyph.md` still describes the clean recompilation used before.

A unit test expected `a2b` to replace `a1b` from an earlier load. LuaTeX still breaks `ab`, so the test now says so.

Tests: a naive model of the above, 1,000 random cases against LuaTeX (`LISPTEX_HYPH_LOADS`), and the English patterns dealt out at random over 2, 3 and 5 loads.

## Exceptions past the end of a word (item 5b)

`apply-exception` already went on after the word as `do_exception` does. What changed is the end of the list: a hyphen there is a `shape-error`.

The new test puts words with such exceptions next to letters of other languages, glue, kerns, boxes, rules, penalties, discretionaries and other words. It also covers the errors `broken pattern 1` to `3`, which m3-shape.md lists as not compared.

- In the 44,400 cases, LuaTeX stopped on 277, and we signal an error on all of them.
- 498 cases have no defined result and are skipped: LuaTeX reads the style of a character from a node that has none, or uses a node it has freed.
- With a planted bug, a pass that stops at the end of the word, 7 to 12 of 400 cases differed. The generator has aimed at the end more often since then.

## Generated tests (item 6)

In `tests/nodes/package.lisp`:

| Symbol | Use |
|---|---|
| `every-case-right-p judge cases` | A judge returns NIL or a plist with the `:case` |
| `every-result-right-p judge cases results` | The same with what the reference made of each case |
| `same-as-luatex function` | The judge that compares with `equal` |

- **Deadline:** 10 s per case on our side (`LISPTEX_CASE_SECONDS`), with a second try. `lisptex-shape` keeps its own 5 s.
- **Shrinking:** starts from the failing case alone. If that does not fail, the whole batch is run once more and cut down. If that does not fail either, the report says `:not-reproduced`. It stops after 120 s (`LISPTEX_SHRINK_SECONDS`), plus the run that is going on.
- **Log:** failing cases go to `test-failures.log` in the temporary directory.
- **A gap closed:** in several suites a LuaTeX that stopped early ended the comparison, and the cases after it passed unseen. They fail now.

Switched: `tests/nodes` (5 properties), `tests/pack` (2), `tests/math` (2), `tests/shape` (3) and `tests/shipout` (2). The brief excluded `src/shipout`, so only its tests were changed.

With a bug planted behind each of 12 of these properties, all 12 failed and shrank, in at most 5.3 s with a shrinking limit of 5 s.

## Glue orders (item 8)

`total_stretch` and `total_shrink` in `packaging.c` have five elements. An order of 5 writes past them, so what happens depends on where the linker puts the variables. `hpack` and `vpack` now signal `glue order 5 is not between 0 and 4`, which the engine reports as a normal error.

## Failing suites (item 7)

`run-all.sh` copies the log of each failing suite to `lisptex-failed-*/` in `$TMPDIR`. Under `nix develop` that is the directory above its `nix-shell.*`, which may be deleted at the end. Tried with a suite that was made to time out.

## Test runs

All through the machine-wide slot, with `TMPDIR=/home/taylor/.cache/lisptex-tmp` and `JOBS=1`:

    make test JOBS=1

    PASS      lisptex-harness             8s
    PASS      lisptex-arith               3s
    PASS      lisptex                     4s
    PASS      lisptex-commands            8s
    PASS      lisptex-dvi                 2s
    PASS      lisptex-engine              2s
    PASS      lisptex-eqtb              120s
    PASS      lisptex-fonts               4s
    PASS      lisptex-hyph               10s
    PASS      lisptex-kpse               16s
    PASS      lisptex-linebreak           7s
    PASS      lisptex-lua                 1s
    PASS      lisptex-luakpse            30s
    PASS      lisptex-lualibs             3s
    PASS      lisptex-math                8s
    PASS      lisptex-nodelib            29s
    PASS      lisptex-nodes              12s
    PASS      lisptex-pack                5s
    PASS      lisptex-page               18s
    PASS      lisptex-pdffont-sfnt        6s
    PASS      lisptex-pdffont-t1         22s
    PASS      lisptex-pdfimage            6s
    PASS      lisptex-pdfobj              3s
    PASS      lisptex-pdfpage            27s
    PASS      lisptex-print              13s
    PASS      lisptex-shape              31s
    PASS      lisptex-shipout             7s
    PASS      lisptex-texlib              1s
    PASS      lisptex-tokens              1s

By default the engine and texlib suites generate hardly any programs. With 60 per family:

    LISPTEX_ENGINE_TRIALS=60 LISPTEX_TEXLIB_TRIALS=60 make test JOBS=1 SYSTEMS="lisptex-engine lisptex-texlib"

    PASS      lisptex-engine            127s
    PASS      lisptex-texlib             54s

That is 1,380 programs: 1,364 agree, 16 are out of scope because LuaTeX shipped a page, none diverge.

Environment: the repo flake, with LuaTeX 1.22.0, SBCL, parachute and check-it.
