# m3-linebreak: the paragraph builder

## What exists

`lisptex-linebreak` (package `lisptex.linebreak`, `src/linebreak/`), on `lisptex-arith`, `lisptex-nodes` and `lisptex-pack`. Ported from `linebreak.c` and `postlinebreak.c` of LuaTeX 1.22.0:

- `ext_do_line_break` with every parameter `tex.linebreak` passes, the three passes, looseness, `\lastlinefit`, `\parshape`, hanging indentation and `\shapemode`.
- Active, passive and delta records, `try_break` with the four fitness classes, and TeX's last-resort rule.
- Break rules for glue, penalties, kerns, math nodes (with math skip) and discretionaries, including the first/second pair (`init_disc`/`select_disc`) and LuaTeX's rule that the first pass tries only `\\discretionary`, explicit and automatic ones.
- Protrusion (`find_protchar_left/right`, protrusion boundaries) and font expansion in the width arrays, with LuaTeX's arithmetic.
- `post_line_break`: discretionary resolution, left and right skips, local paragraph boxes and penalties, direction nodes reopened on every line, margin kerns, penalties between lines, pruning, adjust migration.
- `\tracingparagraphs` output.

The hpack shim of the first version is gone. Lines are packed by `lisptex-pack`.

## Exported API

| Symbol | Notes |
|---|---|
| `line-break head parameters builder &key final-par-glue` | Breaks the hlist starting at `head` and hands the lines to `builder`. Returns a `result`: `result-demerits`, `result-looseness`, `result-prev-graf`, `result-directions` (open directions, innermost first), `result-last-box` (`just_box`) |
| `parameters`, `make-parameters`, `parameters-...` | One slot per argument of `ext_do_line_break`, plus the engine state it reads: `shape-mode`, `shape-hsize`, `break-after-dir-mode`, `prev-graf`, `directions`, `level`, `last-line-fill`, `tracing-paragraphs`, `printer` |
| `add-paragraph-end head par-fill-skip` | The tail handling of `line_break`: drops a final glue, adds `\penalty10000` and `\parfillskip`. Returns the head and the glue |
| `builder-packer`, `pack-line`, `append-box`, `append-nodes`, `break-filter` | The protocol for the enclosing vertical list |
| `vlist-builder` | An implementation of it on `lisptex-pack`: `:packer`, `:baseline-skip`, `:line-skip`, `:line-skip-limit`, `:prev-depth`; `builder-list`, `builder-prev-depth` |
| `find-protchar-left`, `find-protchar-right`, `pack-width` | |
| `linebreak-error`, `infinite-shrinkage` | LuaTeX's fatal errors; the warning for infinite shrink, signalled once per paragraph |

Representation: `par-shape` is a vector of `(indent . width)`; the penalty arrays are vectors of integers; the skips are glue specifications or NIL. Fonts, `\adjustspacing` for packing, `\glyphdimensionsmode` and `\mathsurroundmode` come from the packer of the builder.

Caller obligations:

- The list starts with a `local_par` node and ends with a glue, as `line_break` leaves it. Hyphenation and ligaturing have already run.
- The semantic nest does not exist yet. Whoever writes it implements the builder protocol on the current list, or uses `vlist-builder` and takes `builder-list`. `break-filter` marks the four places of the `buildpage_filter` callback.
- `parameters-last-line-fill` is the glue `\lastlinefit` inspects and changes. In `line_break` it is the `\parfillskip` glue.
- Tracing needs a nodes printer with `lisptex.pack:put-fresh-line`, `begin-diagnostic` and `end-diagnostic`.

## For the `tex.linebreak` binding

These belong to the Lua library, not to this module. The tests reproduce them on the test side.

- `tex.linebreak` takes the paragraph direction from the *second* node if that is a `local_par`. Pass `pardir` as given, else that.
- A table given as `interlinepenalties` is ignored: `ext_do_line_break` hands `post_line_break` the `\interlinepenalties` of eqtb. Put the eqtb value in `inter-line-penalties`.
- `last_line_fill` is not set by `tex.linebreak`: it is the `\parfillskip` node of the last paragraph TeX broke itself. That node is what `\lastlinefit` changes.
- The node library stores 16 unsigned bits of a discretionary's penalty.
- Without a leading `local_par`, LuaTeX reads node 0 as the predecessor of the first node.

## LuaTeX behaviour reproduced on purpose

- After a first discretionary, the pre-break of the second is added to the discretionary width but not to the line width, and then subtracted from both.
- A line that must shrink more than expandable fonts allow gets a *positive* shortfall, because the shrink limit is kept negative.
- The margin kern variation of `try_break` is always zero in 1.22.0 (font substitution no longer changes the font), so it is left out.
- The direction in effect and the direction stack are not reset between passes.
- In the final pass, a line from the only active node to a forced break gets zero demerits even when it is acceptable.
- A math node at the start of a line loses its surround and its glue.

## Tests

```
agent-job -- nix develop -c make test SYSTEMS="lisptex-linebreak"
```

The run below went through the machine-wide slot with a 1500 MB heap, which was enough:

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform --non-interactive \
  --no-userinit --load scripts/test/run-system.lisp lisptex-linebreak
```

Scratch files go under `TMPDIR`.

`LISPTEX_LINEBREAK_TRIALS=n` multiplies every budget. The generators are not seeded.

Without the reference:

- `demerits-are-minimal`: 400 paragraphs. Every sequence of legal breakpoints is tried by an independent model that measures each line from the items between its breaks, with its own badness and demerits. The breaker must report exactly the least total demerits and make that many lines.
- `looseness-picks-the-nearest-line-count`: 1500 paragraphs with `\looseness` of ±1 or ±2, same model.
- Every line has the width of its number; no glyph is lost or reordered.
- `a-second-discretionary-needs-its-first`: 200 paragraphs dense with first/second pairs. A second discretionary left without its first is an ordinary one afterwards. `\showbox` does not show the subtype, so the reference cannot check this.

The model only covers paragraphs where TeX is in fact optimal; `model-covers-p` states the conditions. One paragraph outside them is pinned: a hyphen wider than what follows it makes TeX drop the better break.

Against `luatex` (lists built with the node library, broken with `tex.linebreak`, info table and `\showbox` of all lines compared as text):

| Test | Paragraphs | Varies |
|---|---|---|
| `agrees-with-luatex` | 400 | everything below at once |
| `protrusion-agrees-with-luatex` | 150 | `protrudechars` 1 and 2 |
| `expansion-agrees-with-luatex` | 150 | `adjustspacing` 1 to 3 |
| `last-line-fit-agrees-with-luatex` | 150 | `lastlinefit` |
| `line-shapes-agree-with-luatex` | 150 | `parshape`, `hangindent`, `hangafter` |
| `looseness-agrees-with-luatex` | 150 | `looseness`, all three passes |
| `tracing-agrees-with-luatex` | 150 | `tracingparagraphs`: the log text too |
| `discretionary-pairs-agree-with-luatex` | 150 | words made of first/second discretionary pairs, with protrusion and expansion |

The paragraphs have glyphs of cmr10 at two sizes with `\lpcode`, `\rpcode`, `\efcode` and `\expandglyphsinfont`, font and explicit kerns, glue of all orders, penalties, all discretionary subtypes including first/second pairs, math with surround and math skip, boxes, rules, direction nodes, protrusion boundaries, marks, adjustments, local paragraph boxes and penalties, skips with finite and infinite stretch, and penalty arrays.

A failing paragraph is shrunk (items dropped, parameters reset) and printed with the first differing line.

Output of the default run:

```
  0.178 ✔ LISPTEX.LINEBREAK.TESTS::DEMERITS-ARE-MINIMAL
  0.749 ✔ LISPTEX.LINEBREAK.TESTS::LOOSENESS-PICKS-THE-NEAREST-LINE-COUNT
  0.018 ✔ LISPTEX.LINEBREAK.TESTS::LINES-HAVE-THE-WIDTH-OF-THEIR-NUMBER
  0.040 ✔ LISPTEX.LINEBREAK.TESTS::NO-GLYPH-IS-LOST-OR-REORDERED
  0.057 ✔ LISPTEX.LINEBREAK.TESTS::A-SECOND-DISCRETIONARY-NEEDS-ITS-FIRST
  1.431 ✔ LISPTEX.LINEBREAK.TESTS::AGREES-WITH-LUATEX
  0.484 ✔ LISPTEX.LINEBREAK.TESTS::PROTRUSION-AGREES-WITH-LUATEX
  0.445 ✔ LISPTEX.LINEBREAK.TESTS::EXPANSION-AGREES-WITH-LUATEX
  0.475 ✔ LISPTEX.LINEBREAK.TESTS::LAST-LINE-FIT-AGREES-WITH-LUATEX
  0.444 ✔ LISPTEX.LINEBREAK.TESTS::LINE-SHAPES-AGREE-WITH-LUATEX
  0.488 ✔ LISPTEX.LINEBREAK.TESTS::LOOSENESS-AGREES-WITH-LUATEX
  1.198 ✔ LISPTEX.LINEBREAK.TESTS::TRACING-AGREES-WITH-LUATEX
  0.706 ✔ LISPTEX.LINEBREAK.TESTS::DISCRETIONARY-PAIRS-AGREE-WITH-LUATEX
  ... 8 pinned tests ...

;; Summary:
Passed:    48
Failed:     0
Skipped:    0
```

The counts are assertions, not paragraphs. The times printed by parachute exclude the work done inside the property loops; the whole run takes about two minutes.

Planted bugs. Twelve one-line changes were made to the sources one at a time, the suite run, and the source restored: adjacent-fitness demerits dropped, the loose threshold moved by one, `<=` to `<` in the best-demerits update, the easy-line class test, the break width after a discretionary without post-break text, the first-discretionary branch disabled, the widow penalty one line off, the retyping of a second discretionary dropped, font kerns discarded at the start of a line, one protrusion boundary subtype ignored, the last-line-fit clamp removed, one label of the trace. Nine failed the suite as it stood. Three passed (the break width, the retyping, the font kern), and each led to a test change after which it fails: word-final discretionaries, the node-level property with the pair generator, kerns at the start of words. Eight of the twelve were last run before those generator changes and not repeated.

Divergences found on the way, all on the test side or in the reference:

- The 16-bit penalty of the node library (above).
- A `local_par` in the middle of a paragraph that carries boxes: when a line break discards it, LuaTeX frees the boxes while breakpoints still point at them, and later lines show whatever reuses the memory. The generator gives boxes only to the first one.

## Known gaps

- Not compared with the reference: vertical directions, `\shapemode`, `\mathsurroundmode` 6 and 7, `\breakafterdirmode`, a nonzero `\prevgraf`, directions open at the start, insertions, leaders, attributes of the nodes made here, and paragraphs TeX breaks itself (`\par`). The last means `\lastlinefit` acting on the paragraph's own glue has one unit test only.
- `line_break` itself (hyphenation, ligaturing, the `pre_linebreak_filter`, `linebreak_filter` and `post_linebreak_filter` callbacks, `just_box` for display math) belongs to the caller.
- The glyph in a margin kern has no language data (`lisptex-pack` makes it).
- Where the expansion limit of a font is smaller than its step LuaTeX divides by zero; here that is a `linebreak-error`.
- Sums of widths and demerits are exact integers; LuaTeX's wrap at 32 bits.
- The brief names "pdfignoreddimen cases". `linebreak.c` and `postlinebreak.c` of 1.22.0 have none; `ignore_depth` is in `append_to_vlist`, which is `lisptex-pack`'s.
- Error and warning texts are not compared.

## Environment

`nix develop` from the repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
