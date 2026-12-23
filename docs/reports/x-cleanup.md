# x-cleanup: follow-ups across modules

Six items collected from worker reports. Master at 914e316 is merged into the branch, as the lead asked for item 6.

## What changed

1. **Right boundary character (`lisptex-fonts`, `lisptex-shape`).** `load-tfm` copies the ligatures and kerns of the TFM's boundary character to the right boundary, as `copy_charinfo` does. `program-code` in `src/shape` is gone.
2. **Nodes (`lisptex-nodes`, `lisptex-nodelib`).** Concrete nodes print through the `print-object` method of `node`, so a linked node prints as one short object. `new-node` gives an `unset` node direction 0. The `*print-level*` binding and `fresh-node` in nodelib are gone. `retype-node` still leaves the direction alone.
3. **Exports.** `lisptex.shape` exports `shaper-origin`, `lisptex.linebreak` exports `cp-skipable-p`. Shape uses the exported `lisptex-hyph` symbols. No `::` between modules is left in `src/shape` and `src/nodelib`.
4. **Reference runner.** `lisptex.nodes.tests::run-luatex` runs LuaTeX under `ulimit -v` and `timeout`. The limits are `*luatex-seconds*` (120) and `*luatex-kilobytes*` (2000000). It returns a third value, true if LuaTeX ran out of time. A missing log now reads as an empty string instead of an error. The pack tests use this runner too. In `tests/math`, `run-reference` is now a one-line call of it, kept because `formulas.lisp`, which I do not own, calls it by that name.
5. **Scratch files.** The tests of pdfimage, pdfobj and pdffont-sfnt build their paths with `scratch-path`, which uses `uiop:temporary-directory` and so honours `TMPDIR`.
6. **`print-cs` (`lisptex-print`).** Locations before the null control sequence, and those from `undefined_control_sequence` to `eqtb_size`, print as `\IMPOSSIBLE.` without a space after it. LuaTeX also does so beyond `eqtb_size + hash_extra`; the printer does not know that limit, and such locations still print as `\NONEXISTENT.`.

## Tests added

| Test | Checks |
|---|---|
| fonts: `the-right-boundary-has-the-program-of-its-character` | item 1 on a small font |
| fonts: the two existing `font.read_tfm` comparisons | now include the program of the right boundary, which they skipped |
| shape: `the-right-boundary-character-ligatures-with-what-follows` | item 1 against LuaTeX: `node.ligaturing` up to a node inside a word, then over the whole list |
| nodes: `a-linked-node-prints-without-its-neighbours`, `only-hlist-and-vlist-nodes-start-without-a-direction` | item 2, the second also against LuaTeX |
| nodes: `a-looping-luatex-is-stopped`, `luatex-has-a-memory-limit` | item 4 |
| print: `locations-outside-the-hash-table-are-impossible`, `impossible-control-sequences-agree-with-luatex` | item 6; the second compares the whole log and terminal output |

With master's `load.lisp`, `model.lisp`, `memory.lisp` and `tokens.lisp` put back, the fonts, nodes and print suites fail. In nodes the stack overflow ends the run, so the direction test was not seen failing on its own. The shape suite passed at first with the old `load-tfm` and no workaround: nothing in it covered this case. The shape test above was added for that reason, and fails with the old `load-tfm`.

## Test runs

Command, with `SYSTEMS` as listed:

    flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp agent-job -- nix develop -c make test JOBS=1 SYSTEMS="..."

After the merge of master:

    PASS      lisptex-fonts               4s
    PASS      lisptex-nodes              10s
    PASS      lisptex-shape              14s
    PASS      lisptex-linebreak           7s
    PASS      lisptex-nodelib            31s
    PASS      lisptex-pack                5s
    PASS      lisptex-math                8s
    PASS      lisptex-print              14s
    PASS      lisptex-pdfobj              2s
    PASS      lisptex-pdfimage            6s
    PASS      lisptex-pdffont-sfnt        5s
    FAIL      lisptex-hyph               16s
    PASS      lisptex-engine              4s
    PASS      lisptex-texlib              1s
    PASS      lisptex                     1s

`lisptex-hyph` passed when run again (20s); see below. Shape passed again (13s) after its new test was added, the only change since this run. `lisptex-pdfpage`, `lisptex-pdffont-t1` and `lisptex-dvi` passed before the merge and were not run again.

## Open: failures of randomised tests

None of these is fixed, except the second one.

- **`fields-agree` in nodelib failed once, unexplained.** It was in the first run of the changes, and the log had been cut before the counterexample. It did not come back in the later runs of the suite or in 24,000 further cases of that property (9,000 with the old generator, 15,000 with the new one). I cannot say whether this branch has anything to do with it.
- **`everything-agrees` in nodelib failed on a flaw of its generator, fixed.** Steps could store the number 1000 in a property table, and 1000 is also the first node number, so the transcript took it for a node. The generated numbers now stop at 999.
- **`lisptex-pack` signals an error for leaders that are neither a box nor a rule.** `plain-extent` in `src/pack/extent.lisp` falls through its `etypecase` for a glue of subtype 257 whose leader is a disc, set from Lua; `node.direct.vpack` returns a box in LuaTeX. Found by a larger run of `everything-agrees` (6,000 cases asked for), so the nodelib suite can fail on it now and then. `src/pack` is not mine and not changed here.
- **`lisptex-hyph` differs from LuaTeX on some malformed exceptions.** `exceptions-parse-and-apply-like-luatex` failed in one of three runs. For the exception `a{}}a}[2]{aa}}{}[x]b` LuaTeX gives a second discretionary, `D:|120,93,98,0||50`, which lisptex does not. It may be the known gap of m2-kpse2.md about replace counts past the end of the word. `src/hyph` and `tests/hyph` are the same as on master.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL, parachute, check-it.
