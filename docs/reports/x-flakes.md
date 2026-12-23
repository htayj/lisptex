# x-flakes: randomised tests that failed now and then

| Failure | Result |
|---|---|
| `lisptex-pack`: error for leaders that are neither a box nor a rule | Fixed |
| `lisptex-hyph`: `exceptions-parse-and-apply-like-luatex` | Fixed; no difference in 100,000 cases |
| `lisptex-nodelib`: `fields-agree` failed once | Not reproduced in 60,000 cases; cause still unknown |

## Leaders of any type (`lisptex-pack`)

`packaging.c` never looks at the type of a leader. `hpack` and `natural_sizes` read `height` and `depth` of the node, `vpackage` reads `width`. These are fixed words of node memory (`vlink` of words 2 to 4), so other nodes than boxes and rules give whatever they keep there. `leader-extent` in `src/pack/extent.lisp` returns the same numbers:

| Leader | Width | Height | Depth |
|---|---|---|---|
| Box, rule, unset, annotation-like whatsits | width | height | depth |
| Insertion | cost | height | depth |
| Glue, math | width | order of shrink | stretch |
| Glyph | font | vertical offset | 0 |
| Kern, margin kern | width | 0 | 0 |
| Discretionary, penalty | penalty | 0 | 0 |
| `local_par` | broken penalty | 0 | 0 |
| Direction | level | 0 | 0 |
| Fraction | thickness | 0 | 0 |
| `math_char`, `math_text_char` | character | 0 | 0 |
| Delimiter | small character | 0 | large character |
| User whatsit, colour stack | user id, stack | 0 | 0 |
| `pdf_action` | type | new window | id, if a number |

Not reproduced, as they are accidents of LuaTeX's memory; they count as 0 here:

- References to nodes, tokens or strings. A discretionary in an hbox, for instance, has its own address plus 9 as its height.
- Words past the end of short nodes, such as the height of a penalty.
- The SyncTeX line of a kern, which LuaTeX reads as its height. It is kept in `lisptex-nodelib`, where the packer cannot see it.

Tests:

- `leaders-of-any-type-have-the-size-luatex-reads` compares each type with LuaTeX, in all three functions where the numbers are defined. `pdf_action` is not among them.
- The random lists of `tests/pack` now have such leaders too, also with subtype 257.
- `a-discretionary-as-leader-does-not-stop-packing` is the case reported in x-cleanup.md.
- The nodelib properties `packing-agrees` and `everything-agrees` have a new step `leader`, which gives a glue any list as leader and packs or measures it at once. `case.lua` skips only the undefined words listed above.

## Exceptions past the end of the word (`lisptex-hyph`)

The cause is in `do_exception` of `texlang.c`. It stops when `vlink(t) == r`, where `r` is the node after the word. If a replacement uses up exactly the rest of the word, `t` becomes `r` itself, the test is never true again, and the rest of the exception is applied after `r`. In `a{}}a}[2]{aa}}{}[x]b` the first group replaces all of `a[x]b`, and the second then adds the extra discretionary.

`hyphenate-word` treats a word as alone in its list, and now does what LuaTeX does there:

- A further group gives a break at the length of the word.
- A hyphen signals `hyph-error`: LuaTeX stops with a failed assertion in `insert_syllable_discretionary`, for example on `a{-}{}{b}--`.
- A replace count larger than the rest of the word is still cut to it. LuaTeX also takes the next node into the replacement, and then stops.

The engine is not affected: `src/shape/hyphenation.lisp` has its own port of `do_exception`, which works on nodes. What follows when the word is not alone in its list is up to that port and was not tested here.

The oracle test now runs 500 exceptions in one LuaTeX process instead of one, and starts it again after a failed assertion. Half of its cases aim at the end of the word. `LISPTEX_HYPH_EXCEPTIONS` sets the number of cases (default 2,000, before 150). 18 exceptions are pinned, the reported one among them.

Of 20,000 cases of this generator, the old code differs on 82.

## `fields-agree` (`lisptex-nodelib`)

It did not fail in 60,000 cases (4.5 million lines of transcript). With the 24,000 cases of x-cleanup.md, that is 84,000 without a failure. So there is no case to report and no module to name.

One possible cause, not confirmed: a luatex that does not answer within 20 seconds counts as a failure, which a busy or swapping host can cause. The large runs had no such hang.

If it happens again, the case is not lost. Every nodelib property now appends its first and its shrunk counterexample to `$TMPDIR/nodelib-divergences.log`, with both whole transcripts, the number of hangs and any Lisp error.

## Test runs

All through the machine-wide slot, with `TMPDIR=/home/taylor/.cache/lisptex-tmp` and `JOBS=1`:

    flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp agent-job -- nix develop -c make test JOBS=1 SYSTEMS="..."

    PASS      lisptex-hyph               10s
    PASS      lisptex-pack                4s
    PASS      lisptex-nodelib            32s
    PASS      lisptex-nodes              10s
    PASS      lisptex-shape              14s
    PASS      lisptex-linebreak           7s
    PASS      lisptex-math                9s
    PASS      lisptex-luakpse            33s

Larger runs, all without a difference:

| Property | Cases |
|---|---|
| hyph: exceptions | 100,000, and 40,000 through the test suite |
| nodelib: `fields-agree` | 60,000 |
| nodelib: `packing-agrees` | 20,000 |
| nodelib: `everything-agrees` | 20,000 |
| pack: each of the five properties | 20,000 |

With the old handling of leaders put back, `packing-agrees` and `everything-agrees` both fail within the default 400 cases.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL, parachute, check-it.
