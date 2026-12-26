# m10-lvt: the l3build tests, beamer, the control sequence count, further packages

## How to run

    scripts/test/corpus.sh --tag=lvt --shard=1/20 --jobs=1      # one of 20 shards of the 1421 l3build tests
    scripts/test/corpus.sh --tag=latex --shard=1/4 --jobs=1     # the LaTeX documents
    scripts/test/corpus.sh --tag=plain --jobs=1
    scripts/test/corpus.sh --keep NAME                          # keeps the run directories of both engines
    LISPTEX_ENGINE_TRIALS=20 LISPTEX_ENGINE_FAMILIES=MACROS,GROUPS \
      sbcl --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine

In the nix shell and through the machine-wide slot, as in docs/CONVENTIONS.md.

## Results

The numbers at the end are from commit 605dad0, which has the later work on speed, OpenType PDF output, packages, limits and node counts, with JOBS=1.

### l3build tests (`--tag=lvt`, lualatex format, PDF, level 3)

| Shard | Documents | Clean at the start | Clean at the end |
|---|---|---|---|
| 1 | 72 | 68 | 72 |
| 2 | 71 | 67 | 71 |
| 3 | 71 | 70 | 71 |
| 4 | 71 | 69 | 71 |
| 5 | 71 | 70 | 71 |
| 6 | 71 | 67 | 71 |
| 7 | 71 | 67 | 71 |
| 8 | 71 | 67 | 71 |
| 9 | 71 | 67 | 71 |
| 10 | 71 | 68 | 71 |
| 11 | 71 | 67 | 71 |
| 12 | 71 | 69 | 71 |
| 13 | 71 | 68 | 71 |
| 14 | 71 | 69 | 71 |
| 15 | 71 | 65 | 71 |
| 16 | 71 | 68 | 71 |
| 17 | 71 | 68 | 71 |
| 18 | 71 | 70 | 71 |
| 19 | 71 | 69 | 71 |
| 20 | 71 | 66 | 71 |

At the start 1359 of 1421 were clean and 62 were not. On b8b5227, the last source commit of this branch, 1420 were clean; `varlim-commands.pvt` was not (docs/reports/x-freed.md). On 605dad0 all 1421 are.

### Corpus

`--tag=latex`: 115 of 115 clean. `--tag=plain`: 12 of 12 clean.

### Engine families

Every family of the engine suite at 20 programs, `configurable-limits` at 100: no divergence, no timeout, no crash.

### Test systems

The 31 systems other than the engine suite pass.

## Causes found in the l3build tests

The 62 failures at the start, by what differed:

| Tests | Verdict |
|---|---|
| 33 | PDF `same-pixels` without luamml; 17 of them with the terminal and the log |
| 21 | luamml: `main-luamml-mathml.html` differed, 16 of them with another exit status |
| 8 | terminal, log, `.aux` or exit status, with a PDF that was identical, different or absent |

Several causes were fixed between two runs, so the tests are not counted for each cause. Each cause has a pinned program that both engines run (`tests/engine/programs`, `tests/texlib/programs`) or a test in the owning module.

| Cause | Fix | Seen in | Test |
|---|---|---|---|
| A box register that was set again kept its old box alive. The Lua references of late Lua nodes in it were never released, so `<lua data reference N>` in `\showbox` counted on | `host-destroy` flushes the old box of a `box_ref` (src/engine/build.lisp) | the tagged PDF tests that show boxes | `box-register-frees.tex` |
| `tex.lists.align_head` was nil, and the preamble had `unset` nodes where LuaTeX has `align_record` nodes. luamml reads both, failed with exit code 1 or lost `columnalign` | src/texlib/tex.lisp, src/engine/align.lisp | `mathml-luamml-array`, `label-*-pdf.pvt` | `lists-align.tex` |
| `status.total_pages` was always 0. tagpdf takes the page of a structure from it, so `/Pg` and the parent tree were wrong from page 2 on. `status.output_file_name` and `status.output_active` were missing or wrong too | src/texlib/status.lisp | `blocks-itemize-01b` and the other tagged documents of more than one page | `status-pages-dvi.tex`, `status-pages-pdf.tex` |
| `tex.getmodevalues()` gave 127 and 253 for horizontal and math; LuaTeX has 134 and 267 | src/texlib/tex.lua | `tagging-957` | `modevalues.tex` |
| `tex.setattribute` and `tex.attribute[n] = v` did not invalidate the cache of the current attribute list, so nodes made afterwards kept the old attributes. This left an empty marked content chunk in tagged footnotes | src/texlib/tex.lisp | `footmisc-009-multiple-tagging` | `attribute-cache.tex` |
| `tex.hashtokens()` had another order and no active characters | src/texlib/tex.lisp | found while tracing the count below | `hashtokens.tex` |
| `\meaning\botmark` and the other mark primitives printed the name only; LuaTeX prints the name, a colon and the mark | src/engine/print.lisp | `m3names001` | `meaning-marks.tex` |
| `(\end occurred when ...)` named each open conditional; LuaTeX reads the subtype of a node there and prints `\if` after the first | src/engine/main.lisp | `github-1041` | `end-in-conditionals.tex` |
| `\input "|command"` and `\openin` of a pipe were not there | `read-pipe`, `shell-command-permission` (src/engine/lua.lisp) | `github-1092`, `m3shell001` | `pipe-input.tex` |
| `os.execute`, `io.popen` and `os.spawn` refused every command in restricted mode; LuaTeX allows the programs in `shell_escape_commands` | the Lua libraries get a command filter (src/engine/lua.lisp) | `m3shell001` | `os-execute.tex` |
| No limit of open input files. A file that inputs itself ran until the timeout; LuaTeX stops at 15 with `TeX capacity exceeded, sorry [text input levels=15]` | `check-file-levels` (src/engine/input.lisp, io.lisp) | `tlb-filecontents-001` (timed out; now 15 s and exit code 1 as the reference) | `input-levels-files.tex`, `input-levels-scantokens.tex` |
| `\advance` on a glue register did not wrap as C does past 2^31 | `add-glue` (src/engine/assign.lisp) | `m3skip001` | `advance-glue-wraps.tex` |
| Trace of a long macro meaning: the `->` counts toward the cut of 32 characters only when the trace goes to the terminal, since `tprint` adds to the tally only there | `limited-token-text` (src/engine/print.lisp) | `m3plain002` | `trace-meaning-limit.tex` |

`blocks-itemize-01b` (109 structural differences in the brief) was the page count and the box registers together.

## beamer

`latex/beamer.tex` was `same-structure`. The two files had the same length and differed in two object numbers: the Type0 dictionary of a wide font and the object stream that holds it had exchanged their numbers with the descendant font. LuaTeX takes the number of the descendant font after it has begun the Type0 object. If that object opens a new object stream, the stream gets the lower number. lisptex took the number before.

Fixed in src/pdfbackend/wide-fonts.lisp. `latex/beamer.tex` is `identical`. The test `wide-font-opening-an-object-stream` (tests/pdfbackend/examples.lisp) puts 90 to 101 destinations before a wide font, so that one of the documents has the object stream full at the font; it fails without the fix.

## The count of multiletter control sequences

lisptex counted 2 more than LuaTeX at the end of a LaTeX run. `tex.hashtokens()` in both engines gave the two names: `__file_seen_atbegshi.sty:` and `__file_seen_atveryend.sty:`. They are in lisptex's format and not in the reference's.

The cause is not in lisptex. nixpkgs dumps each TeX Live format in its own derivation with only the packages the format depends on. `atbegshi.sty` and `atveryend.sty` are not in that tree, so the reference's format never saw them. The harness dumped lisptex's format in the full tree, where they exist.

- flake.nix exports `LISPTEX_FORMAT_TREES`: for each format package the tree nixpkgs dumped it in.
- The harness (`format-dump-environment`) dumps lisptex's format with `TEXMFDIST` set to that tree. The engine's LaTeX tests do the same.
- The line ` N multiletter control sequences out of ...` is compared now (harness/normalize.lisp).

The same reasoning applies to the clock. `latex-dev` keeps the date of the dump in its banner (`develop 1980-1-1 branch`). `LISPTEX_FORMAT_EPOCH` gives the clock of the nixpkgs builds, and the harness dumps with it. `latex/minimal.tex (lualatex-dev)` differed in that line before and is identical now.

## The import of texlib

src/texlib/package.lisp imported every symbol of `lisptex.engine`, also the ones the reader had interned there for local variables. Which of them existed depended on what had been loaded before, so an incremental build could see other symbols than a clean one.

The import now takes a symbol of `lisptex.engine` only if it is external, or is not homed there, or names a function, a variable, a class or a type. Of the 343 engine symbols texlib uses, 131 have no definition, and all of them are names of local variables in texlib. The test `engine-names` (tests/texlib/pinned.lisp) checks the rule.

## Further packages

New documents in harness/corpus/latex, each with a PDF and a DVI entry unless noted, all identical:

booktabs, geometry, fancyhdr, listings, xcolor, memoir, koma (scrartcl), komabook (scrbook), caption, mathtools, natbib, fancyvrb, multicol, lua (`\directlua` and Lua callbacks in LaTeX), tagpdf (PDF only, with `:seed`), pdfpages (PDF only).

No fix in lisptex was needed for any of them.

## Gaps

- **Packages.** biblatex, siunitx, pgfplots, tcolorbox, luamplib and others came later: docs/reports/m10-packages.md.
- **Per-cause counts.** The table of causes names tests, not counts: some rebuilds had several fixes.
- **Statistics.** Memory sizes, string counts and the buffer maximum in the end-of-run statistics are masked in the comparison.
