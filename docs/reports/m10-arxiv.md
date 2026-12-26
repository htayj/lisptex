# m10-arxiv: real arXiv papers, level-3 parity, and fixes

Branch `w/x-arxiv` (from `master` `d64a858`, final source commit `f31c611`). Sixty real arXiv papers with LaTeX sources are compared between TeX Live 2025 `lualatex` and `build/lisptex` at level 3 (`--accept=identical`, up to 6 passes for stable references, `--no-shell-escape`, `.bbl` files as shipped).

## How to run

```sh
scripts/test/arxiv.sh fetch                          # fetch and safely unpack all 60 papers into ~/.cache/lisptex-tmp/arxiv
scripts/test/arxiv.sh verify                         # verify SHA-256 of every unpacked archive against harness/arxiv/manifest.lisp
scripts/test/arxiv.sh --accept=identical --jobs=1    # run all 60 papers at level 3 (use --shard=I/N for shards)
scripts/test/arxiv.sh report build/arxiv-summary.json
python3 -B harness/arxiv/test_fetch.py               # adversarial safe-unpacker and main-file detection unit tests
```

All builds, tests, and corpus runs ran inside `nix develop` through the machine-wide slot (`flock`, `JOBS=1`, `TMPDIR=/home/taylor/.cache/lisptex-tmp`).

## Sample and safety

- **Stratification:** 60 papers drawn with fixed seed `20250101` via `harness/arxiv/fetch.py sample`: 10 papers in each of 6 fields (`math`, `cs`, `physics`, `stat`, `econ`, `q-bio`), spanning 5 eras from 2011 to 2025 (`econ` started on arXiv in late 2017, so its 5 windows span 2018–2025).
- **Fetching policy:** Queries and e-print downloads used `export.arxiv.org` exclusively (with a strict redirect handler rejecting non-`export.arxiv.org` hosts), one request at a time with at least 3.5 s between requests and `User-Agent: lisptex-corpus-fetch` (no personal data). Sampling made 100 sequential requests with 0 rate-limit errors or blocks (12 PDF-only and 2 withdrawn/404 candidates were skipped; 60 LaTeX sources were accepted).
- **Licensing and storage:** No paper sources, figures, or excerpts are committed. Only `harness/arxiv/manifest.lisp` (versioned arXiv IDs, field, year, main `.tex` path, SHA-256 of the downloaded archive), `harness/arxiv/fetch.py`, `harness/arxiv/test_fetch.py`, `harness/arxiv/runner.lisp`, and `scripts/test/arxiv.sh` are in the repository. Downloaded archives and unpacked trees live in `/home/taylor/.cache/lisptex-tmp/arxiv/<id>/{raw,src}`.
- **Untrusted input handling:** `fetch.py` unpacks tar, gzip, and zip archives without shell tools, rejecting absolute paths, `..` components, symlinks, hardlinks, zip symlink entries, and device/FIFO nodes, bounding decompressed size, and stripping executable bits (`0o644` with `O_NOFOLLOW`). No scripts inside paper trees are executed, and both engines run with `--no-shell-escape`.
- **Main file and `.bbl` handling:** `fetch.py` resolves `00README.XXX` / `00README.json` directives and `%auto-ignore` headers to identify each paper's main `.tex` file. Since the harness runs `--jobname=main` on `main.tex`, `harness/arxiv/runner.lisp` maps any shipped `<stem>.bbl` to `main.bbl` (36 of 60 papers).

## Results: before and after fixes

Most arXiv papers were written for pdfLaTeX and load packages outside the flake's `texliveSmall`-based `texliveOracle` closure. In the unmodified flake, 51 of 60 papers halt in the preamble on a missing `.sty`/`.cls` file and 4 more fail on missing font metrics (`phvb`, `rsfs10`), so only 4 papers succeed in LuaLaTeX (and 4 more ship partial PDFs before halting, 102 pages total).

To exercise `lisptex` on the full LaTeX bodies, fonts, figures, tables, and multi-pass cross-references of the sample without modifying `flake.nix` or `flake.lock`, the same 60 papers were also run against a temporary read-only TeX Live 2025 overlay (`/home/taylor/.cache/lisptex-tmp/arxiv-extra-tl`, built from the same pinned nixpkgs revision `3ec636362e1816bc2f0888fa0fa2c69f1bc9e504` and injected via `TEXMF`/`TEXMFDBS`/`TEXFONTMAPS`). Under that overlay, 49 of 60 papers compile real PDFs totaling 994 pages (25 succeed cleanly in LuaLaTeX; 24 ship partial PDFs despite pdfLaTeX-specific errors).

### Summary: unmodified flake (`flake.nix` as shipped)

**Before fixes (`d64a858`):**

| Group | Papers | PDFs | Pages | identical | same-structure | same-pixels | different | broken | term agree | log agree | all clean | ref s | lisptex s |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| LuaLaTeX ok | 4 | 4 | 56 | 4 | 0 | 0 | 0 | 0 | 4/4 | 4/4 | 4/4 | 8.1 | 14.6 |
| LuaLaTeX failing | 56 | 4 | 46 | 56 | 0 | 0 | 0 | 0 | 56/56 | 56/56 | 56/56 | 29.2 | 38.4 |
| **Total** | **60** | **8** | **102** | **60** | **0** | **0** | **0** | **0** | **60/60** | **60/60** | **60/60** | **37.3** | **52.9** |

**After fixes (`f31c611`):**

| Group | Papers | PDFs | Pages | identical | same-structure | same-pixels | different | broken | term agree | log agree | all clean | ref s | lisptex s |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| LuaLaTeX ok | 4 | 4 | 56 | 4 | 0 | 0 | 0 | 0 | 4/4 | 4/4 | 4/4 | 8.0 | 14.4 |
| LuaLaTeX failing | 56 | 4 | 46 | 56 | 0 | 0 | 0 | 0 | 56/56 | 56/56 | 56/56 | 29.0 | 39.2 |
| **Total** | **60** | **8** | **102** | **60** | **0** | **0** | **0** | **0** | **60/60** | **60/60** | **60/60** | **37.0** | **53.6** |

Reference self-determinism (`scripts/test/arxiv.sh --self --no-cache --accept=identical 1108.0317v1 1411.0221v1 2103.00765v1 2503.00391v3`): **4/4 `identical`**.

### Summary: expanded TeX Live 2025 stress test (read-only overlay, flake unchanged)

**Before fixes (`d64a858`):**

| Group | Papers | PDFs | Pages | identical | same-structure | same-pixels | different | broken | term agree | log agree | all clean | ref s | lisptex s |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| LuaLaTeX ok | 25 | 25 | 466 | 23 | 0 | 0 | 0 | 2 | 21/25 | 21/25 | 21/25 | 93.2 | 181.2 |
| LuaLaTeX failing | 35 | 24 | 528 | 32 | 0 | 0 | 0 | 3 | 31/35 | 32/35 | 31/35 | 52.0 | 104.8 |
| **Total** | **60** | **49** | **994** | **55** | **0** | **0** | **0** | **5** | **52/60** | **53/60** | **52/60** | **145.2** | **286.0** |

The 8 non-clean papers before fixes were:
- `1806.02375v4` (ok, 24 p) and `2509.01504v3` (ok, 28 p): `identical` PDF, `terminal` and `main.log` differed on subdirectory `\input` path prefix (`./`).
- `1603.00162v2` (ok, 23 p), `1401.0304v2` (ok, 34 p), and `2109.03882v1` (fail, 41 p): `broken` (fatal Type 3 PK font missing because `mktexpk` was not invoked for `bbm10`).
- `1910.00159v1` (fail, 9 p): `broken` (`acmart.cls`/`hyperxmp.sty` crashed on nil `fontloader`, plus `scaled_to_string` rounding diff in `Improper at size` error).
- `1612.00315v2` (fail, 16 p): `identical` PDF and `main.log`, missing `main.synctex.gz` (unimplemented SyncTeX writer).
- `2105.00619v2` (signal 6, 0 p): `broken` (upstream LuaTeX `SIGABRT` assertion failure in `vfovf.c:823`).

**After fixes (`f31c611`):**

| Group | Papers | PDFs | Pages | identical | same-structure | same-pixels | different | broken | term agree | log agree | all clean | ref s | lisptex s |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| LuaLaTeX ok | 25 | 25 | 466 | 25 | 0 | 0 | 0 | 0 | 25/25 | 25/25 | 25/25 | 95.6 | 197.3 |
| LuaLaTeX failing | 35 | 24 | 528 | 33 | 0 | 1 | 0 | 1 | 33/35 | 34/35 | 32/35 | 48.8 | 104.6 |
| **Total** | **60** | **49** | **994** | **58** | **0** | **1** | **0** | **1** | **58/60** | **59/60** | **57/60** | **144.4** | **301.9** |

All 25 LuaLaTeX-ok papers (466 pages) are byte-for-byte `identical` in PDF, terminal, log, and auxiliary files. Across all 60 papers, 57 are completely clean (`identical` on every output file), 1 (`1612.00315v2`) has an `identical` PDF and `main.log` with only SyncTeX missing, 1 (`1910.00159v1`) has `same-pixels` PDF with clean terminal and log (only `/Info/Producer` and XMP `<pdf:Producer>` differ via `\luatexbanner`), and 1 (`2105.00619v2`) aborts inside upstream LuaTeX (`SIGABRT`).

### Per-paper results (after fixes, `f31c611`)

Verdict column shows `pdf_verdict (term/log)`; times are `ref/lisptex` in seconds.

| Paper | Field | Year | Flake ref | Flake p | Flake verdict | Flake s | Expanded ref | Pas | Exp p | Expanded verdict | Exp s | Expanded note |
|---|---|---:|---|---:|---|---|---|---:|---:|---|---|---|
| `1108.0317v1` | math | 2011 | ok | 12 | identical (ok/ok) | 1.8/3.3 | ok | 2 | 12 | identical (ok/ok) | 1.6/3.0 | |
| `1108.0375v2` | math | 2011 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | fail(1) | 1 | 54 | identical (ok/ok) | 2.5/5.7 | |
| `1411.0233v1` | math | 2014 | fail(1) | 0 | identical (ok/ok) | 0.5/0.5 | fail(1) | 1 | 12 | identical (ok/ok) | 1.1/2.2 | |
| `1411.0221v1` | math | 2014 | ok | 5 | identical (ok/ok) | 1.9/2.7 | ok | 2 | 5 | identical (ok/ok) | 2.0/3.0 | |
| `1612.00315v2` | math | 2016 | fail(1) | 0 | identical (ok/ok) | 0.5/0.5 | fail(1) | 1 | 16 | identical (diff/ok) | 0.9/1.6 | `terminal`, `main.synctex.gz` |
| `1612.00190v9` | math | 2016 | fail(1) | 0 | identical (ok/ok) | 0.6/0.9 | ok | 2 | 24 | identical (ok/ok) | 2.6/5.6 | |
| `1903.01282v3` | math | 2019 | fail(1) | 23 | identical (ok/ok) | 1.4/3.0 | ok | 2 | 23 | identical (ok/ok) | 2.5/5.3 | |
| `1903.00243v6` | math | 2019 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | fail(1) | 1 | 0 | identical (ok/ok) | 2.5/6.0 | |
| `2210.00307v1` | math | 2022 | fail(1) | 0 | identical (ok/ok) | 0.8/1.4 | ok | 3 | 19 | identical (ok/ok) | 4.5/9.7 | |
| `2210.00353v2` | math | 2022 | fail(1) | 0 | identical (ok/ok) | 0.5/0.7 | ok | 3 | 7 | identical (ok/ok) | 3.1/6.0 | |
| `1205.0651v3` | cs | 2012 | fail(1) | 0 | identical (ok/ok) | 0.5/0.7 | ok | 2 | 11 | identical (ok/ok) | 2.0/4.3 | |
| `1205.0282v1` | cs | 2012 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 3 | 13 | identical (ok/ok) | 8.5/13.3 | |
| `1409.0586v1` | cs | 2014 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 7 | identical (ok/ok) | 1.0/1.8 | |
| `1409.0314v2` | cs | 2014 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 3 | 4 | identical (ok/ok) | 2.2/3.5 | |
| `1603.00162v2` | cs | 2016 | fail(1) | 0 | identical (ok/ok) | 0.6/0.8 | ok | 3 | 23 | identical (ok/ok) | 5.6/13.2 | fixed (`f31c611`, was broken) |
| `1603.00203v2` | cs | 2016 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 30 | identical (ok/ok) | 2.9/6.6 | |
| `1910.00159v1` | cs | 2019 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 9 | same-pixels (ok/ok) | 5.4/14.2 | fixed (`99c3a44`, `5765b8f`, was broken); Producer banner only |
| `1910.00216v2` | cs | 2019 | fail(1) | 0 | identical (ok/ok) | 0.9/1.5 | fail(1) | 1 | 0 | identical (ok/ok) | 0.7/1.2 | |
| `2509.01052v2` | cs | 2025 | fail(1) | 0 | identical (ok/ok) | 0.6/1.0 | fail(1) | 1 | 32 | identical (ok/ok) | 2.1/5.0 | |
| `2509.01081v2` | cs | 2025 | fail(1) | 0 | identical (ok/ok) | 0.7/1.1 | fail(1) | 1 | 9 | identical (ok/ok) | 1.9/6.0 | |
| `1110.0145v1` | physics | 2011 | fail(1) | 0 | identical (ok/ok) | 0.5/0.5 | ok | 2 | 20 | identical (ok/ok) | 1.9/3.4 | |
| `1110.0134v1` | physics | 2011 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | fail(1) | 1 | 32 | identical (ok/ok) | 1.4/3.6 | |
| `1306.0064v1` | physics | 2013 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.4/0.5 | |
| `1306.0191v2` | physics | 2013 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | ok | 2 | 9 | identical (ok/ok) | 1.7/2.7 | |
| `1805.00277v3` | physics | 2018 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 10 | identical (ok/ok) | 2.0/3.7 | |
| `1805.00243v4` | physics | 2018 | fail(1) | 0 | identical (ok/ok) | 0.7/1.3 | ok | 3 | 44 | identical (ok/ok) | 7.3/16.8 | |
| `2103.00765v1` | physics | 2021 | ok | 26 | identical (ok/ok) | 2.4/4.9 | ok | 2 | 26 | identical (ok/ok) | 2.4/5.2 | |
| `2103.00754v1` | physics | 2021 | fail(1) | 10 | identical (ok/ok) | 1.0/2.2 | fail(1) | 1 | 10 | identical (ok/ok) | 0.9/2.0 | |
| `2212.00270v2` | physics | 2022 | fail(1) | 0 | identical (ok/ok) | 0.6/1.0 | fail(1) | 1 | 0 | identical (ok/ok) | 0.6/1.0 | |
| `2212.00425v2` | physics | 2022 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | ok | 3 | 10 | identical (ok/ok) | 4.0/8.3 | |
| `1102.2987v1` | stat | 2011 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.4/0.5 | |
| `1102.0630v1` | stat | 2011 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.4/0.4 | |
| `1401.0304v2` | stat | 2014 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 3 | 34 | identical (ok/ok) | 3.8/7.2 | fixed (`f31c611`, was broken) |
| `1401.1403v1` | stat | 2014 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | fail(1) | 1 | 0 | identical (ok/ok) | 0.6/0.9 | |
| `1806.02375v4` | stat | 2018 | fail(1) | 0 | identical (ok/ok) | 0.5/0.8 | ok | 3 | 24 | identical (ok/ok) | 5.5/10.5 | fixed (`0e83755`, was term/log diff) |
| `1806.01145v2` | stat | 2018 | fail(1) | 7 | identical (ok/ok) | 0.6/0.9 | fail(1) | 1 | 7 | identical (ok/ok) | 0.5/0.7 | |
| `2105.00672v2` | stat | 2021 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.5/0.6 | |
| `2105.00619v2` | stat | 2021 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | sig(6) | 1 | 0 | broken (diff/diff) | 0.9/2.0 | upstream LuaTeX `vfovf.c:823` SIGABRT |
| `2310.00646v2` | stat | 2023 | fail(1) | 0 | identical (ok/ok) | 0.6/1.0 | ok | 3 | 37 | identical (ok/ok) | 7.1/16.5 | |
| `2310.00861v1` | stat | 2023 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | fail(1) | 1 | 23 | identical (ok/ok) | 2.1/4.2 | |
| `1804.02348v2` | econ | 2018 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | fail(1) | 1 | 32 | identical (ok/ok) | 1.1/2.3 | |
| `1805.12102v1` | econ | 2018 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.4/0.5 | |
| `2006.02846v1` | econ | 2020 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | fail(1) | 1 | 42 | identical (ok/ok) | 1.9/4.1 | |
| `2006.03718v1` | econ | 2020 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 2 | 18 | identical (ok/ok) | 2.7/5.9 | |
| `2109.03882v1` | econ | 2021 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | fail(1) | 1 | 41 | identical (ok/ok) | 3.4/7.3 | fixed (`f31c611`, was broken) |
| `2109.00446v2` | econ | 2021 | fail(1) | 0 | identical (ok/ok) | 0.5/0.6 | fail(1) | 1 | 33 | identical (ok/ok) | 1.2/2.6 | |
| `2310.03692v3` | econ | 2023 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 3 | 18 | identical (ok/ok) | 7.2/15.6 | |
| `2310.03435v1` | econ | 2023 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | ok | 3 | 9 | identical (ok/ok) | 3.8/8.0 | |
| `2503.00883v1` | econ | 2025 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 0 | identical (ok/ok) | 0.4/0.6 | |
| `2503.00391v3` | econ | 2025 | ok | 13 | identical (ok/ok) | 2.0/3.6 | ok | 2 | 13 | identical (ok/ok) | 1.9/3.5 | |
| `1108.1635v1` | q-bio | 2011 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | ok | 3 | 29 | identical (ok/ok) | 5.6/15.3 | |
| `1108.0530v1` | q-bio | 2011 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 11 | identical (ok/ok) | 1.1/2.5 | |
| `1401.1863v1` | q-bio | 2014 | fail(1) | 0 | identical (ok/ok) | 0.4/0.5 | fail(1) | 1 | 44 | identical (ok/ok) | 1.8/4.5 | |
| `1401.1129v2` | q-bio | 2014 | fail(1) | 0 | identical (ok/ok) | 0.4/0.6 | fail(1) | 1 | 3 | identical (ok/ok) | 0.7/1.1 | |
| `1603.01488v1` | q-bio | 2016 | fail(1) | 0 | identical (ok/ok) | 0.5/0.7 | fail(1) | 1 | 16 | identical (ok/ok) | 1.3/2.5 | |
| `1603.00904v2` | q-bio | 2016 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 16 | identical (ok/ok) | 0.7/1.1 | |
| `2004.00940v2` | q-bio | 2020 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 30 | identical (ok/ok) | 1.6/2.7 | |
| `2004.00777v1` | q-bio | 2020 | fail(1) | 0 | identical (ok/ok) | 0.4/0.4 | fail(1) | 1 | 9 | identical (ok/ok) | 1.2/2.2 | |
| `2509.01504v3` | q-bio | 2025 | fail(1) | 0 | identical (ok/ok) | 0.6/0.9 | ok | 2 | 28 | identical (ok/ok) | 3.4/7.1 | fixed (`0e83755`, was term/log diff) |
| `2509.02746v1` | q-bio | 2025 | fail(1) | 6 | identical (ok/ok) | 0.9/1.5 | ok | 3 | 6 | identical (ok/ok) | 2.5/4.6 | |

## Divergences found and fixed

Four engine/library divergences were found in the expanded-TeXLive runs, traced to the LuaTeX reference source, reduced to standalone programs, fixed in their owning modules, and pinned as tests that failed without the fix:

| # | Symptom & papers | Root cause in LuaTeX | Fix & commit | Pinned test |
|---|---|---|---|---|
| 1 | Subdirectory `\input{sub/part}` printed `(sub/part.tex` instead of `(./sub/part.tex` in terminal and `main.log` (`1806.02375v4`, `2509.01504v3`). | `reference/luatex/tex/texfileio.c:130` checks `!kpse_absolute_p(s, true)` (only `/`, `./`, `../` are absolute/explicitly relative) before prepending `./`. `find-input-file` in `src/engine/input.lisp` checked `(find #\/ candidate)`, skipping `./` for every relative subdirectory path. | `src/engine/input.lisp` (`0e83755`) | `tests/engine/programs/input-subdir-prefix.tex` |
| 2 | `\font\f=cmr10 at \maxdimen` printed `16383.99998pt` instead of `16383.99999pt` (`1910.00159v1`). | `reference/luatex/tex/texdeffont.c:54-92` (`scaled_to_string`) adds octal `050000` (`20480`, not decimal `50000`) at line 84 before converting fractional digits. `lisptex` used TeX's normal `print_scaled` rounding. | `src/engine/fonts.lisp` (`99c3a44`) | `tests/engine/programs/font-improper-at-size.tex` |
| 3 | `acmart.cls` + `hyperxmp.sty:1669` crashed on nil `fontloader` (`1910.00159v1`). | LuaTeX links `luafontloader` + `unilib` and registers the `fontloader` Lua global (`luaopen_ff`). `lisptex` had not compiled or linked `luafontloader` into `lualibs.so` and listed `fontloader` under `*foreign-tables*`. | `src/lualibs/modules.nix`, `src/lualibs/texhost.c`, `src/lualibs/libraries.lisp`, `tests/lualibs/keys.lisp`, `tests/main/cli.lisp` (`5765b8f`) | `tests/engine/programs/fontloader-info.tex` + `lisptex-lualibs` / `lisptex` key census (all 9 `fontloader` keys + 4 metatables verified against `texlua`/`luahbtex`) |
| 4 | Fatal `! error: (file bbm10) (type 3): font bbm10 at 657 not found` on METAFONT-only fonts (`1603.00162v2`, `1401.0304v2`, `2109.03882v1`). | `reference/luatex/pdf/pdfgen.c:976-986` enables `mktexpk` for `kpse_pk_format` unless `read_pk_file` callback is defined or `MKTEXPK` is set to a non-empty value other than `"1"`. `find-pk-font` in `src/engine/pdf.lisp` never ran `mktexpk`. | `src/engine/pdf.lisp`, `src/engine/pdf-state.lisp` (`f31c611`) | `tests/engine/programs/pdf-mktexpk.tex` + `pinned-mktexpk` in `tests/engine/pinned.lisp` |

One runner bug was also fixed in `harness/arxiv/runner.lisp` (`cea0455`): `dump-format` now strips `TEXMF`, `TEXMFDBS`, and `TEXFONTMAPS` so the dumped `lualatex.fmt` matches the reference's nixpkgs format tree instead of seeing overlay packages (`+2` control sequences).

## Packages missing in the flake

None of these were added to `flake.nix` or `flake.lock`.

### Runtime first-hit stops in the unmodified flake (55 papers)

51 papers stopped on a missing `.sty`/`.cls` file (33 distinct files), 4 more failed on missing font metrics (`phvb` from `helvetic` in 3 papers: `1910.00216v2`, `2103.00754v1`, `2509.02746v1`; `rsfs10` from `rsfs` in `1903.01282v3`), and 1 (`1806.01145v2`) failed on an undefined control sequence:

| Missing file | Papers | Missing file | Papers | Missing file | Papers |
|---|---:|---|---:|---|---:|
| `multirow.sty` | 6 | `JHEP3.cls` | 1 | `footnotebackref.sty` | 1 |
| `revtex4.cls` | 4 | `a4wide.sty` | 1 | `here.sty` | 1 |
| `revtex4-1.cls` | 3 | `acmart.cls` | 1 | `inconsolata.sty` | 1 |
| `xy.sty` | 3 | `appendix.sty` | 1 | `mathabx.sty` | 1 |
| `IEEEtran.cls` | 2 | `arydshln.sty` | 1 | `newunicodechar.sty` | 1 |
| `bbm.sty` | 2 | `cancel.sty` | 1 | `paralist.sty` | 1 |
| `elsarticle.cls` | 2 | `changepage.sty` | 1 | `placeins.sty` | 1 |
| `nicefrac.sty` | 2 | `dsfont.sty` | 1 | `srcltx.sty` | 1 |
| `soul.sty` | 2 | `epic.sty` | 1 | `subfigure.sty` | 1 |
| `texsort.sty` | 2 | `esint.sty` | 1 | `tkz-tab.sty` | 1 |
| `vmargin.sty` | 1 | `flushend.sty` | 1 | `xcolor-solarized.sty` | 1 |

### Complete static scan across all 60 papers (102 missing `.sty`/`.cls` files)

Scanning all non-commented `\documentclass`, `\usepackage`, `\RequirePackage`, and `\LoadClass` directives in the 60 paper trees against the flake's `ls-R` (21,518 entries) and local files reveals packages hidden behind earlier preamble halts (this static count also includes conditional loads inside paper-bundled journal classes):

- **6–18 papers:** `multirow.sty` (18), `appendix.sty` (6), `bbm.sty` (6), `xy.sty` (6).
- **3–5 papers:** `cancel.sty` (5), `soul.sty` (5), `subfigure.sty` (5), `citeref.sty` (4), `revtex4.cls` (4), `authblk.sty` (3), `dsfont.sty` (3), `footmisc.sty` (3), `makecell.sty` (3), `placeins.sty` (3).
- **2 papers (21 files):** `IEEEtran.cls`, `accents.sty`, `arydshln.sty`, `changepage.sty`, `elsarticle.cls`, `endnotes.sty`, `flushend.sty`, `mathtime.sty`, `mt11p.sty`, `mtpro2.sty`, `newtxmath.sty`, `nicefrac.sty`, `pbox.sty`, `physics.sty`, `revtex4-1.cls`, `stfloats.sty`, `stmaryrd.sty`, `subfiles.sty`, `tabu.sty`, `texsort.sty`, `tkz-tab.sty`.
- **1 paper (67 files):** `CJK.sty`, `IEEEconf.cls`, `JHEP3.cls`, `NJDapacite.sty`, `NJDnatbib.sty`, `a4wide.sty`, `acmart.cls`, `aistats2015.sty`, `arevmath.sty`, `balance.sty`, `blindtext.sty`, `boxhandler.sty`, `breakurl.sty`, `calrsfs.sty`, `cases.sty`, `chngpage.sty`, `comment.sty`, `cuted.sty`, `dblfloatfix.sty`, `easytable.sty`, `eepic.sty`, `endfloat.sty`, `epic.sty`, `esint.sty`, `floatflt.sty`, `floatpag.sty`, `floatrow.sty`, `footnotebackref.sty`, `framed.sty`, `fullpage.sty`, `fvextra.sty`, `here.sty`, `hypernat.sty`, `icml2016.sty`, `inconsolata.sty`, `lastpage.sty`, `lato.sty`, `lipsum.sty`, `manyfoot.sty`, `marvosym.sty`, `mathabx.sty`, `moreverb.sty`, `mwe.sty`, `neuralnetwork.sty`, `newunicodechar.sty`, `nips15submit_e.sty`, `numcompress.sty`, `optional.sty`, `paralist.sty`, `printlen.sty`, `pstricks.sty`, `pxfonts.sty`, `slashbox.sty`, `srcltx.sty`, `stix.sty`, `subeqnarray.sty`, `subfloat.sty`, `svjour3.cls`, `threeparttable.sty`, `tikz-network.sty`, `titling.sty`, `txfonts.sty`, `upgreek.sty`, `vmargin.sty`, `wasysym.sty`, `xcolor-solarized.sty`, `xypic.sty`.

## Gaps and known remaining differences

1. **Producer banner in `hyperxmp` (`1910.00159v1`, `same-pixels`):** All 9 rendered pages are pixel-identical and terminal/log agree cleanly; the only two structural PDF differences are `/Info/Producer` and XMP `<pdf:Producer>` because `hyperxmp.sty:1296` writes `\luatexbanner` directly (`lisptex, Version 0.0.1` vs `LuaHBTeX, Version 1.22.0`). `lisptex` keeps its own `\luatexbanner` by design.
2. **SyncTeX unimplemented (`1612.00315v2`):** The paper sets `\synctex=1`. `main.pdf` (16 pages) and `main.log` are byte-identical, but `lisptex` does not yet write `main.synctex.gz` or print `SyncTeX written on main.synctex.gz.` on the terminal (`docs/reports/m4-shipout.md`).
3. **Upstream LuaTeX `SIGABRT` (`2105.00619v2`):** When `arevmath`'s virtual font `zavm` references missing subfont `md-chb7t`, `reference/luatex/font/vfovf.c:823` hits `do_vf: Assertion 'k > 0' failed.` and aborts (`SIGABRT`, signal 6). `lisptex` reports the unloadable font cleanly and exits with code 1.
4. **LuaLaTeX incompatibility in older pdfLaTeX arXiv papers (35 failing in expanded TeX Live):** Even with the expanded TeX Live 2025 overlay, 35 of 60 papers fail in LuaLaTeX itself—from `xypdf` checking pdfTeX version (5), EPS figures requiring `epstopdf` blocked under `--no-shell-escape` (4), `inputenc` errors (3), Latin-1 invalid UTF-8 bytes (2), missing obsolete/unbundled packages (`texsort.sty`, `JHEP3.cls`, `slashbox.sty`, `numcompress.sty`, `upgreek.sty`, 6), missing font/encoding files (`uplb8a.pfb`, `cmr6.5`, `md-chb7t`, 3), and pdfTeX-only or old-class macros (12). All of these except the 3 items above agree identically between `lualatex` and `lisptex`.
5. **Speed:** Across the 60 papers in the expanded TeX Live run (49 PDFs, 994 pages), total wall time was 144.4 s for `lualatex` and 301.9 s for `lisptex` (~2.09×; ~1.45× on the unmodified flake).

## Final verification (on `f31c611`)

All commands ran through the machine-wide slot (`flock`, `JOBS=1`, `TMPDIR=/home/taylor/.cache/lisptex-tmp`).

- **ArXiv fetcher & manifest checks:**
  - `python3 -B harness/arxiv/test_fetch.py`: **9/9 passed** (0.011 s).
  - `scripts/test/arxiv.sh verify`: **60/60 verified**.
- **Whole 60-paper arXiv sample (post-fix, `--no-cache --accept=identical`):**
  - Unmodified flake: **60/60 `identical`**, 60/60 clean (ref 37.0 s, lisptex 53.6 s); `--self` on the 4 LuaLaTeX-ok papers: **4/4 `identical`**.
  - Expanded TeX Live 2025 (shards `1/2` + `2/2`): **25/25 LuaLaTeX-ok `identical` and clean**; overall **58/60 `identical`** (57/60 clean), 1 `same-pixels` (`1910.00159v1`), 1 `broken` (`2105.00619v2` upstream SIGABRT).
- **Changed module test suites (`JOBS=1 VERBOSE=1 scripts/test/run-all.sh lisptex-lualibs lisptex lisptex-pdfbackend lisptex-kpse`):**
  - `lisptex-lualibs`: **PASS** (45 s; Passed: 163, Failed: 0, Skipped: 0)
  - `lisptex`: **PASS** (16 s; Passed: 238, Failed: 0, Skipped: 0)
  - `lisptex-pdfbackend`: **PASS** (43 s; Passed: 672, Failed: 0, Skipped: 0)
  - `lisptex-kpse`: **PASS** (17 s; Passed: 297, Failed: 0, Skipped: 0)
- **Engine families near the fixes at 20 trials (`LISPTEX_ENGINE_TRIALS=20 LISPTEX_ENGINE_TIMEOUT=60`):**
  - `files,font-queries,font-errors,font-copies,lua-fonts,virtual-fonts` + `pinned-programs`, `pinned-mktexpk`, `otf-pinned-programs`, unit/plain/latex-ini tests: **PASS** (72 s; Passed: 362, Failed: 0, Skipped: 0).
  - `pdf-text,pdf-errors,pdf-virtual,pdf-document,otf-base,otf-errors,otf-pdf-base` + `pinned-programs`, `pinned-mktexpk`, `otf-pinned-programs`: **PASS** (131 s; Passed: 362, Failed: 0, Skipped: 0; all 7 families `programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0`).
- **Corpus (`--accept=identical --jobs=1`, isolated `LISPTEX_FORMAT_CACHE`):**
  - `scripts/test/corpus.sh --tag=plain --accept=identical --jobs=1`: **12/12 `identical`** (27 pages; ref 1.2 s, lisptex 1.2 s).
  - `scripts/test/corpus.sh --tag=latex --shard={1,2,3}/3 --accept=identical --jobs=1`: **115/115 `identical`** (39 + 38 + 38; 234 pages; ref 211.4 s, lisptex 302.4 s).
