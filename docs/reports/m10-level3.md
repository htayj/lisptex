# m10-level3: parity level 3 and the document corpus

## How to run

    scripts/test/diff.sh --level=3 --pdf FILE.tex            # lisptex against luatex
    scripts/test/diff.sh --level=3 --self --format=lualatex --passes=5 FILE.tex
    scripts/test/corpus.sh --tag=plain                       # part of the corpus
    scripts/test/corpus.sh --self                            # determinism of all documents
    scripts/test/corpus.sh --reference-only --tag=lvt --shard=1/12 --jobs=2

In the nix shell and through the machine-wide slot, as in docs/CONVENTIONS.md. `--help` lists all options. Exit codes: 0 clean, 1 diverged, 2 usage or setup error. `corpus.sh` prints a table and writes a JSON summary (`--summary=FILE`, default `build/corpus-summary.json`).

Level 3 is level 1 (status, terminal, log, `.aux` and `\write` files) plus the PDF and DVI files. It does not load the node dumper of level 2.

## Verdicts

Each PDF or DVI file gets the first verdict that applies:

| Verdict | Meaning | Passes |
|---|---|---|
| `identical` | Same octets, after the `/ID` was checked and masked | yes |
| `same-structure` | PDF: the objects match one to one from the pages and the trailer, whatever their numbers, order, compression or object streams | yes |
| `same-pixels` | PDF: structure differs, but every page renders the same at 72 and 300 dpi, in RGB and gray | with `--accept=same-pixels` |
| `different` | Anything else; for DVI every difference of octets | no |

- **Structure.** `qpdf --json` with decoded streams. The report names the path (`page 2/Resources/Font/F1/...`), and for content streams the first operator that differs, with a diff. The matching is one to one, so a link to the wrong one of two equal pages is seen. A direct value against a reference to the same value is a difference. Objects that nothing refers to are not compared.
- **Pixels.** Rendered page by page by `pdftoppm`, and only if the structure differs. The report has the number of differing pixels and their box, and a PPM picture (reference only: cyan, subject only: red). It goes to `--pictures=DIR`, or to a new directory under `$TMPDIR` that nothing deletes. Rendering stops after 3 differing pages. A file of more than 200 pages (`LISPTEX_HARNESS_PAGE_LIMIT`) is not rendered and is `different`.
- **Extraction.** `pdftotext -layout`, `pdffonts` and `pdfinfo` are compared if the structure differs. They explain a difference and do not change the verdict.
- **DVI.** The harness has its own decoder, independent of `lisptex-dvi`, and prints a diff of the commands without file offsets.

## What LuaTeX makes deterministic

| Source | Finding | Handling |
|---|---|---|
| Clock: `\year`, `\time`, `/CreationDate`, `/ModDate`, DVI comment | `SOURCE_DATE_EPOCH` fixes all. LuaTeX ignores `FORCE_SOURCE_DATE` (same octets without it); it is set for pdfTeX | Pinned |
| `/ID` | md5 of the time as `%Y%m%dT%H%M%SZ`, the working directory, `/` and the file name, in upper case hexadecimal, twice | Recomputed for each run directory; only the right value is masked. **lisptex has to produce it** |
| `/Producer`, `/PTEX.FullBanner` | Constant for one binary. luatex and luahbtex differ in the banner | Compared |
| `\randomseed`, `\uniformdeviate` | Seeded from the microseconds of the real clock, whatever `SOURCE_DATE_EPOCH` says | Documents call `\setrandomseed`, or have `:seed` in the manifest. tagpdf uses it for a UUID |
| `math.random` in Lua | Differs between runs if not seeded | Not used by the corpus |
| `pairs` over string keys in Lua | The hash seed comes from the clock and addresses, so the order differs | Not used directly; a package may |
| luaotfload's font cache | PDF identical with a warm and an empty cache; the log names the directory | Nothing to do |
| Lua addresses in the log | Differ | Masked. LuaTeX breaks strings in the log at column 80 and on the terminal at 79; the mask only knew 79 |

A kern of up to 600 sp in a line of 10 pt text gives the same PDF, one of 1000 sp does not: LuaTeX rounds to 1/1000 of the font size. So a glyph moved by 1 sp is seen at level 2 and in DVI (`right 1`), and not in a PDF.

## Tests of the comparison

`harness/tests/level3.lisp`, `luatex` against `luatex`:

| Change | Verdict |
|---|---|
| None | `identical` |
| Two reserved object numbers, which renumber the rest | `same-structure` |
| Another `/Title` in `/Info` | `same-pixels` |
| Glyph moved by 1 bp; other font; one more page | `different` |
| luahbtex instead of luatex | `same-pixels` (banner) |
| pdftex instead of luatex | `different` |

A property checks on random documents that the comparison is reflexive and gives each change its verdict.

## Formats and cache

- `--format=` takes `luatex`, `luahbtex`, `lualatex`, `lualatex-dev`, `luahblatex` and `ini-plain`. TeX Live has no `luahblatex`; the name stands for `lualatex`, which is LuaHBTeX. `ini-plain` runs `--ini` with `\input plain` first and needs no format file.
- lisptex gets `--engine=`, `--progname=` and `--fmt=NAME`.
- Reference runs are cached in `~/.cache/lisptex-ref`. The key covers the document and its inputs, the binary with its store path (and so the format), arguments, level, passes, and the TeX environment. `LISPTEX_REF_CACHE_MIB` (512) limits the size; what was used least recently goes first. An entry appears by a rename, so parallel runs see all of it or nothing.
- **The cache does not notice** a changed file that the document reads through a search path outside the nix store.
- `check-parity` and `compare` do not use the cache unless given `:cache :use`.

## Corpus

`harness/corpus/manifest.lisp` has a line for each document. Passes are repeated until no file but the log, PDF and DVI changes, at most 6 times; a run that ends with an error is not repeated. The count includes the pass that finds nothing changed. A document whose reference run fails is `broken`, never clean.

Every document was run twice in the reference at the same time and in different directories, without the cache, and is `identical`. None had to be left out; the random numbers in `tikz.tex` and `expl3.tex` are seeded.

| Document | Format | Grade | Passes | Pages | Reference s | Self |
|---|---|---|---|---|---|---|
| `plain/story.tex` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/story.tex (dvi)` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/story.tex (dvi, ini-plain)` | ini-plain | 1 | 1 | 1 | 0.1 | identical |
| `plain/math.tex` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/math.tex (dvi)` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/math.tex (dvi, ini-plain)` | ini-plain | 1 | 1 | 1 | 0.1 | identical |
| `plain/tables.tex` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/tables.tex (dvi)` | luatex | 1 | 1 | 1 | 0.1 | identical |
| `plain/tables.tex (dvi, ini-plain)` | ini-plain | 1 | 1 | 1 | 0.1 | identical |
| `plain/pages.tex` | luatex | 1 | 1 | 6 | 0.1 | identical |
| `plain/pages.tex (dvi)` | luatex | 1 | 1 | 6 | 0.1 | identical |
| `plain/pages.tex (dvi, ini-plain)` | ini-plain | 1 | 1 | 6 | 0.1 | identical |
| `latex/minimal.tex` | lualatex | 1 | 2 | 1 | 0.8 | identical |
| `latex/minimal.tex (lualatex-dev)` | lualatex-dev | 1 | 2 | 1 | 0.8 | identical |
| `latex/sections.tex` | lualatex | 2 | 3 | 9 | 1.8 | identical |
| `latex/floats.tex` | lualatex | 2 | 2 | 3 | 1 | identical |
| `latex/bibliography.tex` | lualatex | 2 | 2 | 1 | 1 | identical |
| `latex/expl3.tex` | lualatex | 2 | 2 | 1 | 0.8 | identical |
| `latex/amsmath.tex` | lualatex | 3 | 2 | 1 | 1 | identical |
| `latex/longtable.tex` | lualatex | 3 | 2 | 3 | 0.9 | identical |
| `latex/graphics.tex` | lualatex | 3 | 2 | 1 | 0.8 | identical |
| `latex/fontspec.tex` | lualatex | 3 | 2 | 1 | 1.6 | identical |
| `latex/babel.tex` | lualatex | 3 | 2 | 1 | 1.1 | identical |
| `latex/polyglossia.tex` | lualatex | 4 | 2 | 1 | 1.4 | identical |
| `latex/hyperref.tex` | lualatex | 4 | 3 | 2 | 2 | identical |
| `latex/unicode-math.tex` | lualatex | 4 | 2 | 1 | 3.6 | identical |
| `latex/microtype.tex` | lualatex | 4 | 2 | 1 | 1 | identical |
| `latex/tikz.tex` | lualatex | 4 | 2 | 1 | 1.3 | identical |
| `latex/beamer.tex` | lualatex | 5 | 2 | 6 | 2.2 | identical |

Seconds are for all passes, with two engines running at once. A second run from the cache took 0.4 s for all 17 LaTeX documents. The grade is my estimate of the difficulty, 1 to 5. `latex/bibliography.tex` comes with its `.bbl`, so there is no biblatex document. `latex/pages.pdf` was made with luatex.

### l3build tests

`scripts/test/import-lvt.sh [DIRECTORY]` reads the l3build configuration files and adds the tests for LuaTeX to the corpus under the tag `lvt`. They run only when a tag or name selects them. The number of passes is l3build's `checkruns`.

**Where they come from.** TeX Live 2025 contains 3 `.lvt` files (two of multiexpand, one of fontscripts), and nixpkgs has no LaTeX repository. So the flake package `lvt-tests` also fetches latex2e at `release-2025-11-01` and latex3 at `2026-01-19`, the releases the oracle has. This goes beyond the pinned TeX Live source.

| | Tests |
|---|---|
| Found (`.lvt` and `.pvt`): latex2e 1557, latex3 263, multiexpand 2, fontscripts 1 | 1823 |
| Left out: suites configured for other engines, disabled ones, one for ConTeXt | 402 |
| Imported | 1421 |
| Run to their `\END` in the reference | 1296 |
| Stop before `\START` | 102 |
| Stop between `\START` and `\END` | 23 |

- Reaching `\END` is all that was checked. The results were not compared with the `.tlg` files.
- Most of the 125 that stop need a package the oracle does not have, above all `hypdoc` and `kantlipsum`. A few read `main.lvt`: the harness calls every document `main.tex`.
- All 1421 took 1284 s of engine time, in 12 shards with `--jobs=2`.
- **Determinism was only sampled:** one shard of 51. Six tagged PDFs differed, because tagpdf writes a UUID made with `\int_rand`. The importer now sets `:seed 1`, which puts `\setrandomseed 1` before the document, and all 51 are clean. The 1421 were run before that and not again.

## lisptex today

At master 927cc37, `corpus.sh --tag=plain`: 0 of 12 clean. This is the state of the engine before the plain format branch is merged.

- PDF (4 documents): "PDF output is not implemented yet".
- DVI with `ini-plain` (4): all run to the end. The first differences are shifts by 1em or .5em and a `\c` accent. The cause seen is that `1em` and `1ex` are 0 (`src/engine/scan.lisp:636`); branch `w/m6-plain` already has a fix. Whether other differences are behind it is not known.
- DVI with the `luatex` format (4): fail, because `--fmt` has no effect.

`diff.sh --level=3 --dvi harness/samples/level3.tex` is `identical`.

## Changes to what was there

- `flake.nix`: the oracle also has TeX Gyre, TeX Gyre Math, l3build and lualatex-math, so its store path changes and the first `nix develop` rebuilds the formats. The package `lvt-tests` is built only by the importer.
- `scripts/test/gate.sh` has two level 3 checks.
- The reference runs with 8 GiB of address space at most.

## Known gaps

- lisptex writes no PDF yet, so level 3 on PDF has only been tested between TeX Live's engines.
- The LaTeX documents have not been run with lisptex: `--fmt` has no effect at this commit.
- Files above 64 MiB cannot be written by an engine (`ulimit -f`), and text files are compared up to 4 MiB. PDF and DVI files are compared whole.
