# m10-vertical: Vertical Chinese and Japanese text and engine directions

Branch `w/m10-vertical` (branched from `1e6bd7e` on `w/m10a`, plus lead-authorized cherry-pick `fa82a9b` of `ae492de` pinning `chinese-jfm` and `type1cm`). All corpus documents, pinned programs, and cold/warm cache tests are compared against TeX Live 2025 (`lualatex`, `dvilualatex`, `luatex`, `ini-plain`) at level 3 with `--accept=identical` (terminal, log, auxiliary files, and PDF/DVI octets after `/ID` verification and masking).

## What is covered

### Corpus documents (10 `.tex` files, 13 manifest entries tagged `:vertical`)

Added in commit `77c6f8f` as a single contiguous block at the end of `harness/corpus/manifest.lisp`. All `luatexja` and OpenType entries pass `:environment ("TEXMFVAR=cache" "TEXMFCACHE=cache") :timeout 120` so each engine builds and reads its own isolated `luatex-cache/` inside its working directory (compatible with `openout_any=p`) while producing identical log paths.

| Document | Format(s) | Passes | Pages | Coverage |
|---|---|---:|---:|---|
| `plain/directions.tex` | `luatex` (PDF, DVI), `ini-plain` (DVI) | 1 | 8 | All 4 engine directions (`TLT`, `TRT`, `LTL`, `RTT`) across `\pagedir`, `\bodydir`, `\pardir`, `\textdir`, `\mathdir`, `\boxdir`; nested `\hbox`/`\vbox`/`\vtop` with `\raise`/`\lower`/`\moveright`, rules, `\leaders`/`\cleaders`/`\xleaders`/`\gleaders`, `\halign`/`\valign`, inline and display math (`\eqno`/`\leqno`, radicals, accents) |
| `latex/vertical-otf-dirs.tex` | `lualatex` (PDF), `dvilualatex` (DVI) | 2 | 4 | Direct `fontspec` OpenType vertical forms (`+vert`, `+vrt2`) on HaranoAji (Mincho/Gothic) and Fandol (Song/Hei/Kai/Fang) across `TLT`/`TRT`/`LTL`/`RTT` pages and nested boxes, including DVI output |
| `latex/ltjt-vertical.tex` | `lualatex` (PDF) | 2 | 4 | `ltjtarticle`, `luatexja-fontspec` (HaranoAji + Fandol `+vert`/`+vrt2`), `luatexja-ruby`, `luatexja-adjust` (`lineend=extended,priority=true,profile=true`), `lltjext`; vertical punctuation & kinsoku (`\ltjsetparameter`), `\rensuji` tate-chu-yoko, mixed Latin/digits, `\yoko`/`\dtou`/`\tate` nested boxes and `minipage<y/d/t>`, footnotes, `tabular<y/t>`, table/figure floats, display math, multi-page |
| `latex/ltjs-mixed.tex` | `lualatex` (PDF) | 2 | 3 | `ltjsarticle` horizontal Japanese main document with embedded `\tate` and `\dtou` vertical boxes, `lltjext` `minipage<t/d/y>`, HaranoAji and Fandol vertical Chinese insets (`zh_CN/{vert,quanjiao}`), `luatexja-ruby`, `luatexja-adjust`, footnotes, tables, and raw `\hbox dir` nesting |
| `latex/ltjt-twocolumn.tex` | `lualatex` (PDF) | 2 | 4 | `ltjtarticle[twocolumn]`, two-column vertical Japanese with `luatexja-ruby`, `luatexja-adjust`, `lltjext`, kinsoku, `\rensuji`, footnotes, `table*`/`figure*` spanning floats and column floats, `\yoko`/`\dtou` boxes across 4 pages |
| `latex/jlreq-tate.tex` | `lualatex` (PDF) | 3 | 2 | `jlreq[tate,hanging_punctuation]` with HaranoAji (`luatexja-preset`), `\tatechuyoko`, `\warichu`, `\jidori`, `luatexja-ruby`, footnotes, vertical/horizontal `tabular` inside floats, nested `\yoko`/`\dtou` boxes |
| `latex/jlreq-tate-twocol.tex` | `lualatex` (PDF) | 3 | 2 | `jlreq[tate,twocolumn,hanging_punctuation]` with HaranoAji, `\tatechuyoko`, `\warichu`, footnotes, spanning floats, multi-page two-column vertical layout |
| `latex/bxjs-pxrubrica.tex` | `lualatex` (PDF) | 2 | 2 | `bxjsarticle[lualatex,ja=standard]` using its default `magstyle=xreal` (requiring pinned `type1cm`), `pxrubrica` mono-ruby (`[m]`), group-ruby (`[g]`), jukugo-ruby (`[j]`), two-sided `\truby`, `\aruby`, `\kenten`, plus `lltjext` vertical `\tate`/`\dtou` boxes and footnotes |
| `latex/ctex-horizontal.tex` | `lualatex` (PDF) | 2 | 3 | `ctexart` with default `fontset=fandol` (Song/Hei/Kai/Fang), exercising all 4 `punct=` styles (`quanjiao`, `kaiming`, `banjiao`, `plain` via `\ctexset{punct=...}` and `\newCJKfontfamily`), mixed Latin/digits, footnotes, tables, floats, and multi-page sections |
| `latex/ctex-vertical.tex` | `lualatex` (PDF) | 2 | 3 | `ctexart` with default Fandol fonts and `chinese-jfm` vertical JFM (`jfm=zh_CN/{vert,quanjiao}`, `zh_CN/{vert,kaiming}`, `zh_CN/{vert,banjiao}` with `+vert;+vrt2`) in `\tate` and `\dtou` vertical boxes, mixed `\yoko` horizontal insets, footnotes, tables, and multi-page layout |

### Pinned engine programs (7 new programs in `tests/engine/programs/`)

- **Engine direction programs (`77c6f8f`):**
  - `dir-nested-boxes.tex`: nested `TLT`/`TRT`/`LTL`/`RTT` `\hbox`/`\vbox`/`\vtop`, `\boxdir`, `\raise`/`\lower`/`\moveright`, multi-page direction changes (PDF).
  - `dir-rules-leaders.tex`: horizontal/vertical rules and `\leaders`/`\cleaders`/`\xleaders`/`\gleaders` across all 4 directions (PDF).
  - `dir-align-math.tex`: `\halign`/`\valign` (with `\noalign`, `\span`, `\omit`) and inline/display math (`\mathdir`, `\eqno`, `\leqno`, radicals, accents) across all 4 directions (PDF).
  - `dir-pdf-annotations.tex`: PDF Form XObjects (`\saveboxresource`/`\useboxresource`), named destinations, links (`startlink`/`endlink`), and annotations inside `TLT`/`TRT`/`LTL`/`RTT` boxes (PDF).
- **Bug regression programs:**
  - `pack-filter-badness.tex` (`dd08066`): `hpack_filter`, `vpack_filter`, `pre_output_filter`, `ligaturing`, and `kerning` mutating `tex.hbadness`/`tex.vbadness`/`tex.hfuzz`/`tex.vfuzz`.
  - `pdf-font-identity-writingmode.tex` (`35ec7e5`): Lua-defined wide fonts covering all 4 combinations of `identity` and `writingmode` (`horizontal`/`vertical`) checking `/Encoding /Identity-H` vs `/Identity-V` and `/W` vs `/W2`.
  - `remove-after-vadjust.tex` (`4f4c865`): `node.direct.remove` on a node immediately following a migrated `\vadjust` inside `post_linebreak_filter` and `hpack_filter`.

### Cold and warm `luatexja` cache tests (`tests/engine/vertical.lisp`, `d371954`)

`VERTICAL-CACHE-COLD-AND-WARM` runs `lualatex` and `lisptex` in strictly separate directories (`run0/cache` vs `run1/cache`, `TEXMFVAR=cache TEXMFCACHE=cache`) across two sequential runs:
- **Cold run (Run 1, empty caches):** asserts level-3 `:identical` output, exit code 0, `(save cache:` in both logs, and byte-for-byte equality of every cache file written under `luatexja/` and `otl/` (comparing decompressed `.lua.gz` contents and raw `.luc`/`.lua` octets; excluding `luaotfload-names.*` which embeds a wall-clock creation timestamp).
- **Warm run (Run 2, reusing each engine's own Run 1 cache):** asserts level-3 `:identical` output, exit code 0, `(load cache:` in both logs, and no `(save cache:` in either log.
- Covers `ltjtarticle` (`luatexja-preset[haranoaji]`, `luatexja-ruby`, `luatexja-adjust`, `lltjext`), `jlreq[tate,hanging_punctuation]`, and `ctexart` (default Fandol + `chinese-jfm` vertical `\tfont`), plus 4 separate level-3 `:identical` class-option tests for `\documentclass[punct=quanjiao|kaiming|banjiao|plain]{ctexart}`.

### Generated family `VERTICAL-TEXT` (`tests/engine/vertical.lisp`, `d371954`)

Randomly generates programs across 6 modes (modes 0–1: `--ini` DVI/PDF with random `TLT`/`TRT`/`LTL`/`RTT` page/box nesting, `\boxdir`, rules, leaders, alignments, math, and PDF forms/links/annotations; mode 2: `ltjtarticle` single/two-column with `luatexja-adjust`, `luatexja-ruby`, `lltjext`, kinsoku, floats, math, nested `\yoko`/`\dtou`/`\tate`; mode 3: `ltjsarticle` mixed horizontal/vertical Japanese + Fandol vertical Chinese; mode 4: `jlreq` with random `tate`/`twocolumn`/`hanging_punctuation`, `\tatechuyoko`, `\warichu`, `\jidori`, floats; mode 5: `ctexart` with all 4 `punct=` styles + vertical `chinese-jfm` boxes, or `bxjsarticle` + `pxrubrica` + `lltjext`). Each `lualatex` trial runs with isolated per-engine caches initialized once from a verified cold run.

## Bugs found and fixed

### 1. Stale packer parameters after pack and shaper callbacks (`dd08066`)

- **Symptom:** `ctexart` emitted spurious `Underfull \hbox (badness 10000)` messages in `\output` that LuaLaTeX suppressed.
- **Root cause:** `ltj-direction.lua:adjust_badness` sets `tex.hbadness` and `tex.vbadness` to `10000` inside `hpack_filter` and `vpack_filter`. In LuaTeX (`reference/luatex/tex/packaging.c:876,946,979,1044-1061,1484-1490`), `hpack` and `vpackage` read `hbadness_par`/`vbadness_par`/`hfuzz_par`/`vfuzz_par` directly from `eqtb` after invoking callbacks, and `fire_up` (`reference/luatex/tex/buildpage.c:1024-1032`) writes `vbadness_par = inf_bad` and `vfuzz_par = max_dimen` directly into `eqtb` around `vpackage`. `lisptex` snapshotted `eqtb` into `packer` before callbacks, did not refresh `packer` after `pack-filter-hook`, `hyphenate`, `ligaturing`, `kerning`, or inside `lb:pack-line`, and `pack-output-box` mutated only `packer` slots instead of `eqtb`.
- **Fix:** Added `(setf pg:parameter)` on `engine-page-host` (`src/page/host.lisp`, `src/engine/page.lisp`) so `pack-output-box` (`src/page/output.lisp`) saves/updates/restores `eqtb` for `:vbadness` and `:vfuzz` without save-stack entries; refreshed `(current-packer)` after `pack-filter-hook` (`src/engine/nodelua.lisp`), `new-hyphenation`/`new-ligkern` (`src/engine/build.lisp`), and at the start of `lb:pack-line` (`src/engine/paragraph.lisp`).
- **Regression test:** `tests/engine/programs/pack-filter-badness.tex`.

### 2. Type0 `/Encoding /Identity-V` selected from `writingmode` instead of `identity` (`35ec7e5`)

- **Symptom:** Vertical `luatexja` PDFs emitted `/Encoding /Identity-V` in Type0 font dictionaries where LuaLaTeX emitted `/Encoding /Identity-H` (for fonts with `writingmode = "vertical"` and `identity = "horizontal"`).
- **Root cause:** In LuaTeX (`reference/luatex/font/writefont.c:1034`), Type0 `/Encoding` checks `font_identity(f) == vertical_identity`, independent of `font_writingmode(f)` (which controls `/W` vs `/W2` metrics). `src/pdfbackend/wide-fonts.lisp:168` checked `(font-details-writing-mode details)` instead, and `font-details` (`src/pdfbackend/host.lisp`, populated by `src/fontlib/uses.lisp`) did not carry `fonts:texfont-identity`.
- **Fix:** Added `identity` slot to `font-details` in `src/pdfbackend/host.lisp`, populated it from `fonts:texfont-identity` in `src/fontlib/uses.lisp`, and switched the `/Encoding` check in `src/pdfbackend/wide-fonts.lisp` to `font-details-identity`.
- **Regression tests:** `tests/pdfbackend/examples.lisp` (`wide-font` unit tests covering all 4 `writing-mode`/`identity` combinations) and `tests/engine/programs/pdf-font-identity-writingmode.tex`.

### 3. Freed `adjust_node` predecessor left with live `node-next` after `hpack` migration (`4f4c865`)

- **Symptom:** `jlreq[tate,hanging_punctuation]` with a paragraph ending in punctuation followed by a `table` float aborted at shipout with `WARNING: attempt to copy free kern node` and `lisptex: attempt to double-free kern node`.
- **Root cause:** When `hpack` migrates an `adjust_node` (`\vadjust`, emitted by a float inside a paragraph) and flushes it (`reference/luatex/tex/packaging.c:787-800`), the following node (a `LINEEND` kern appended by `ltj-adjust.lua`) still has its `alink` (`node-prev`) pointing to the freed `adjust_node`. In LuaTeX, `free_node` (`reference/luatex/tex/texnodes.c:2750`) overwrites `vlink(p)` with `free_chain[s]`, so `vlink(p) == current` becomes false; when `ltj-adjust.lua` subsequently calls `node.direct.remove(head, kern)` (`reference/luatex/lua/lnodelib.c:2240`), `lua_nodelib_direct_remove` sees `vlink(t) != current`, walks forward from `head` to find the true predecessor, and cleanly unlinks the kern before flushing it. In `lisptex`, `flush-node` left `(node-next node)` pointing to the kern and `find-previous` did not check `(node-freed previous)`, so `remove-node` mutated the freed `adjust_node` instead of the live hlist, leaving the flushed kern linked in the box until shipout.
- **Fix:** Cleared `(node-next node)` to `nil` in `flush-node` (`src/nodes/memory.lisp`) and ignored `(node-freed previous)` in `find-previous` and `remove-node` (`src/nodelib/lists.lisp`).
- **Regression tests:** `tests/nodes/pinned.lisp` (`freed-nodes-are-refused`), `tests/nodelib/unit.lisp` (`remove-and-insert-ignore-freed-prev`), and `tests/engine/programs/remove-after-vadjust.tex`.

### 4. Harness memory exhaustion on large CJK cache corpora (`f58b183`, `558350b`, `439f22b`)

- **Symptom:** Multi-document `luatexja` corpus runs (`--tag=vertical`) and `VERTICAL-CACHE-COLD-AND-WARM` exhausted the 1.5 GB SBCL heap (`SB-KERNEL::HEAP-EXHAUSTED-ERROR`) because each `outcome` retained full `run-files` (~150 MB of cached font tables per document) for the whole corpus run, and `text-divergence` ran `mask-directory`/`split-lines` on identical 4 MiB truncated `.lua` cache files.
- **Fix:** Added a `pages` slot to `outcome` and `trim-run` in `harness/corpus.lisp` so finished runs release `run-files` and `run-terminal` while preserving verdicts, divergences, timing, and page counts; added a strict `directory-absent-p` + identical non-transcript fast path in `harness/compare.lisp` (including identical truncated files whose raw contents contain neither run directory). Kept comparison strictness unchanged.
- **Regression tests:** `identical-nontranscript-fast-path-stays-strict` (including leaked-directory and truncated-file cases) and `corpus-outcome-trims-run-files-and-keeps-pages` in `harness/tests/engine.lisp`.

## Measured verification results

All builds, suites, and corpus runs executed through the machine-wide slot (`flock`, `JOBS=1`, `TMPDIR=/home/taylor/.cache/lisptex-tmp`) on `HEAD` (`439f22b`, `build/lisptex` built from `4f4c865`).

### Lint

```
scripts/test/lint.sh
✓ No problems found.
```

### Changed module suites and `lisptex-harness`

```
scripts/test/run-all.sh lisptex-nodes lisptex-nodelib lisptex-page lisptex-fontlib lisptex-pdfbackend
scripts/test/run-all.sh lisptex-harness
```

| Suite | Verdict | Duration |
|---|---|---:|
| `lisptex-nodes` | PASS | 12s |
| `lisptex-nodelib` | PASS | 33s |
| `lisptex-page` | PASS | 20s |
| `lisptex-fontlib` | PASS | 29s |
| `lisptex-pdfbackend` | PASS | 43s |
| `lisptex-harness` | PASS (222/222) | 22s |

### Engine unit, pinned, cold/warm cache, and `VERTICAL-TEXT` tests

| Test (`lisptex-engine/tests`) | Result | Duration |
|---|---|---:|
| `IN-PROCESS` | Passed: 57, Failed: 0, Skipped: 0 | 0.7s |
| `PINNED-PROGRAMS` (all 82 `tests/engine/programs/*.tex`) | Passed: 164, Failed: 0, Skipped: 0 | 13.1s |
| `PINNED-MKTEXPK` | Passed: 2, Failed: 0, Skipped: 0 | 1.0s |
| `PINNED-TEXCONFIG-INI` | Passed: 46, Failed: 0, Skipped: 0 | 6.5s |
| `PINNED-TEXCONFIG-FORMATS` | Passed: 11, Failed: 0, Skipped: 0 | 1.5s |
| `OTF-PINNED-PROGRAMS` | Passed: 14, Failed: 0, Skipped: 0 | 20.2s |
| `VERTICAL-CACHE-COLD-AND-WARM` | Passed: 44, Failed: 0, Skipped: 0 | 111.6s |
| `VERTICAL-TEXT` (`LISPTEX_ENGINE_TRIALS=200`) | `programs=200 agreed=200 transient=0 diverged=0 timed-out=0 crashed=0` | 779.5s |

### Vertical corpus (`--tag=vertical`) determinism and parity

- `scripts/test/corpus.sh --tag=vertical --self --jobs=1`: **13/13 `identical`** (51 pages, 0 pass remarks).
- `scripts/test/corpus.sh --tag=vertical --jobs=1`: **13/13 `identical`** (51 pages, 0 pass remarks):

| Document | Format | Passes | Pages | Ref s | Subj s | Verdict |
|---|---|---:|---:|---:|---:|---|
| `plain/directions.tex` | `luatex` | 1 | 8 | 0.1 | 0.1 | `identical` |
| `plain/directions.tex (dvi)` | `luatex` | 1 | 8 | 0.1 | 0.1 | `identical` |
| `plain/directions.tex (dvi, ini-plain)` | `ini-plain` | 1 | 8 | 0.1 | 0.1 | `identical` |
| `latex/vertical-otf-dirs.tex` | `lualatex` | 2 | 4 | 10.7 | 14.1 | `identical` |
| `latex/vertical-otf-dirs.tex (dvi)` | `dvilualatex` | 2 | 4 | 11.1 | 14.9 | `identical` |
| `latex/ltjt-vertical.tex` | `lualatex` | 2 | 4 | 12.9 | 18.8 | `identical` |
| `latex/ltjs-mixed.tex` | `lualatex` | 2 | 3 | 19.9 | 26.6 | `identical` |
| `latex/ltjt-twocolumn.tex` | `lualatex` | 2 | 4 | 13.0 | 18.3 | `identical` |
| `latex/jlreq-tate.tex` | `lualatex` | 3 | 2 | 19.4 | 28.1 | `identical` |
| `latex/jlreq-tate-twocol.tex` | `lualatex` | 3 | 2 | 16.6 | 25.2 | `identical` |
| `latex/bxjs-pxrubrica.tex` | `lualatex` | 2 | 2 | 12.4 | 17.5 | `identical` |
| `latex/ctex-horizontal.tex` | `lualatex` | 2 | 3 | 11.7 | 17.8 | `identical` |
| `latex/ctex-vertical.tex` | `lualatex` | 2 | 3 | 10.8 | 16.5 | `identical` |

### Full plain and LaTeX corpora

- `scripts/test/corpus.sh --tag=plain --jobs=1`: **15/15 `identical`** (51 pages; ref 1.4 s, subj 2.0 s).
- `scripts/test/corpus.sh --tag=latex --jobs=1` (run in 3 shards with isolated `LISPTEX_FORMAT_CACHE`):
  - Shard 1/3: **42/42 `identical`** (92 pages; ref 108.3 s, subj 169.1 s)
  - Shard 2/3: **42/42 `identical`** (92 pages; ref 120.4 s, subj 187.2 s)
  - Shard 3/3: **41/41 `identical`** (81 pages; ref 93.7 s, subj 135.2 s)
  - **Total LaTeX corpus:** **125/125 `identical`** (265 pages; ref 322.4 s, subj 491.5 s).
- **Combined plain + LaTeX corpus:** **140/140 `identical`** (0 `same-structure`, 0 `same-pixels`, 0 `different`, 0 `broken`).

## Known gaps and notes

- **No DVI output under `luatexja`:** `luatexja` itself aborts on DVI output (`! Package luatexja Error: DVI output is not supported in LuaTeX-ja.`). Vertical DVI parity is covered by `plain/directions.tex` (`luatex` DVI and `ini-plain` DVI), `latex/vertical-otf-dirs.tex` (`dvilualatex` + `fontspec` HaranoAji/Fandol `+vert`/`+vrt2` + engine directions), pinned direction programs, and `--ini` DVI trials in `VERTICAL-TEXT`.
- **Wall-clock fields in `luaotfload-names` and `.gz` headers:** During cold-run cache comparisons, `cache-trees-identical-p` compares decompressed `.lua.gz` contents and raw `.luc`/`.lua` files byte-for-byte across `luatexja/` and `otl/` caches, while skipping `luaotfload-names.*` because `luaotfload` embeds a wall-clock `["created"]` timestamp in the names index (and gzip headers record mtime).
- **`VERTICAL-TEXT` uses pre-warmed isolated caches at level 1:** To fit 200 generated trials inside the 870 s job timeout (actual runtime 779.5 s), `VERTICAL-TEXT` initializes one verified cold cache pair (`ref` and `sub`), hardlinks read-only cache files per trial, and runs 1 pass at level 1 (`:same-structure` + `same-opaque-files-p`). Full cold-vs-warm cache generation and multi-pass level-3 `:identical` parity are verified by `VERTICAL-CACHE-COLD-AND-WARM` and the 13 `:vertical` corpus entries.
- **Vertical Chinese setting in `ctexart`:** `ctexart` is a horizontal Chinese document class; `latex/ctex-vertical.tex` tests vertical Chinese by pairing `ctexart` (default Fandol fonts) with `chinese-jfm` vertical JFM (`jfm=zh_CN/{vert,quanjiao|kaiming|banjiao}`) inside `\tate` and `\dtou` boxes rather than a dedicated vertical Chinese class.
- **Format cache isolation:** Because `~/.cache/lisptex-formats/` retains only 3 build hashes, the multi-shard `--tag=latex` run used an isolated `LISPTEX_FORMAT_CACHE` directory so concurrent workers could not prune formats mid-shard.
