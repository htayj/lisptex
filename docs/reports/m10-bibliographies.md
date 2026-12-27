# m10-bibliographies: real bibliography, index, and glossary tools

Branch `w/m10-bibliographies` (from `1e6bd7e`, commits `a82792c`, `8e67656`, `9c972f6`, `b10d366`, cherry-picked `e005d74`/`ce5f469`, and `22907c6`). Extends the comparison harness so documents run real external tools (`biber`, `bibtex`, `bibtex8`, `makeindex`, `makeglossaries`) between TeX passes inside each engine's own isolated run directory, strictly compares every auxiliary and tool artifact against TeX Live 2025 `lualatex`/`dvilualatex`, fixes the two engine divergences exposed by `--output-directory` and spaces in `--jobname`, adds 37 corpus documents and 2 pinned engine tests, and exercises a 10-paper sample of locally cached arXiv papers with `.bib` files regenerated from scratch.

## What is covered

### 1. Harness support for between-pass tools (`a82792c`)

- **Tool execution (`harness/engine.lisp`, `harness/package.lisp`)**:
  - Whitelisted `*allowed-tools*`: `"biber"`, `"bibtex"`, `"bibtex8"`, `"makeindex"`, `"makeglossaries"`. Unknown tool names signal an error; missing executables signal `tool-not-found`.
  - Non-blocking `:engine` / `:tool` state machine inside `step-job`: each engine runs in its own isolated temporary directory and invokes its own tools on its own files between passes, subject to a per-tool wall-clock timeout (`:tool-timeout`, default 60 s) with process-group `SIGKILL` on expiration.
  - Input-digest gating: a tool runs after a TeX pass only when its trigger files exist and changed since the previous invocation (`biber`: `.bcf` + `.bib`; `bibtex`/`bibtex8`: all `.aux` under output dir + `.bib` + `.bst`; `makeindex`: `.idx` + `.ist`; `makeglossaries`: `.aux`, `.ist`/`.xdy`, and glossary extensions parsed from `\@newglossary`).
  - Non-zero tool exit codes (e.g. `biber` exit 2 on malformed `.bib`, `bibtex` exit 2 on missing entries/warnings) do not abort the TeX rerun loop; each `tool-run` records pass, tool name, status, exit code, and captured output, all compared strictly between reference and subject.
  - Added `"blg"`, `"ilg"`, `"glg"`, and `"alg"` to `*result-types*` (excluded from the stability rerun diff so tool logs do not loop forever, while still collected and strictly compared).
  - Pinned `PERL_HASH_SEED=0` and `PERL_PERTURB_KEYS=NO` in `*pinned-environment*` so Perl 5.42 tools (`biber` `UCollate.pm` locale override messages, `makeglossaries`) iterate hashes deterministically across runs.
  - Added `:jobname`, `:output-directory`, `:tools`, `:tool-timeout`, and manifest `:arguments` across `harness/engine.lisp`, `harness/corpus.lisp`, `harness/cache.lisp` (`*cache-version*` bumped to `2`), `harness/compare.lisp`, and `harness/cli.lisp` (`diff.sh` flags `--tool=NAME`, `--tool-timeout=SEC`, `--jobname=NAME`, `--output-directory=DIR`, `--shell-escape`, `--shell-restricted`, `--no-shell-escape`).
  - Output-directory handling: creates `<rundir>/<outdir>` before pass 1; passes `--output-directory=<dir>` to `biber`, runs `bibtex`/`bibtex8` in `<rundir>/<outdir>` with `BIBINPUTS` and `BSTINPUTS` prepended with `.:<rel-up>:` so source `.bib`/`.bst` files in `<rundir>` resolve, passes `<dir>/<target>` to `makeindex`, and passes `-d <dir>` to `makeglossaries`.
- **Strict masks (`harness/normalize.lisp`) and tests (`harness/tests/normalize.lisp`, `harness/tests/tools.lisp`)**:
  - Every output file (`.aux`, `.bcf`, `.bbl`, `.blg`, `.run.xml`, `.idx`, `.ind`, `.ilg`, `.glo`, `.gls`, `.glg`, `.acn`, `.acr`, `.alg`, `.toc`, `.out`, `.log`, `.pdf`/`.dvi`) is compared strictly between engines.
  - `mask-biber-elapsed` (`:biber-log t` only, i.e. `.blg` files): masks leading `[<digits>]` to `[<MS>]` strictly on lines matching Log4perl's `[%r] %F{1}:%L> <LEVEL> - ` header. Leaves `bibtex` `.blg` and non-header lines untouched. Tested in `biber-elapsed-time-mask-is-scoped-to-biber-logs`.
  - `mask-biber-timestamp` (`:biber-log t` only): masks exact `strftime "%a %b %e, %Y, %H:%M:%S"` on `biber:<line>> INFO - === <ts>` lines to `<TIMESTAMP>`. Tested in `biber-timestamp-mask-matches-only-biber-date-line`.
  - `mask-biber-temp-paths` (`:biber-log`, `:tool-output`, `:transcript`): masks `<abs-dir>/biber_tmp_<rand>` to `<BIBER_TMP>`, `<32-hex>_<pid>.utf8` to `<32-hex>_<PID>.utf8` (preserving the 32-hex MD5 file hash and line number), and `biber_Text_BibTeX_STDERR_<rand>` / `biber_remote_data_source_<rand>` suffixes. Tested in `biber-temp-path-mask-preserves-file-hash-and-line`.
  - Harness tool tests (`harness/tests/tools.lisp`): `tools-run-isolated-per-engine-and-compare-strictly`, `every-bibliography-and-index-file-is-compared-strictly`, `hanging-tool-times-out-and-is-never-clean`, `unknown-and-missing-tools-signal-errors`, `nonzero-tool-exit-continues-passes-and-compares-status`, `tools-support-all-five-names-output-dir-and-spaces`, `tool-reruns-when-pass-updates-its-input`, `cache-records-tools-jobname-and-output-directory`.

### 2. Corpus documents (`b10d366`, `22907c6`)

Appended one self-contained block of 37 entries (all tagged `:latex :bibliographies`) to `harness/corpus/manifest.lisp`, backed by 31 files under `harness/corpus/latex/bib-*`:

- **`biblatex` + `biber` (8 documents)**:
  - `bib-biber-numeric.tex`: numeric style, `hyperref` links.
  - `bib-biber-authoryear.tex`: authoryear style, `sorting=ydnt`, `extradate` disambiguation (`2020a`/`2020b`).
  - `bib-biber-apa.tex`: `babel[american]` + `style=apa` (APA 7th edition).
  - `bib-biber-refsections.tex`: multiple `refsection` environments with different sorting (`none`, `ydnt`, `nyt`) plus global references.
  - `bib-biber-full.tex`: two `.bib` files (`bib-full-a.bib`, `bib-full-b.bib`), 20+ entry types (`article`, `book`, `mvbook`, `incollection`, `collection`, `inproceedings`, `proceedings`, `inbook`, `phdthesis`, `mastersthesis`, `techreport`, `report`, `manual`, `online`, `unpublished`, `misc`, `booklet`, `patent`, `dataset`, `software`, `periodical`), Unicode author names and name particles, `crossref` and `xref` inheritance.
  - `bib-biber-unresolved.tex`: unresolved citation keys and missing-key warnings.
  - `bib-biber-malformed.tex`: syntax errors in `bib-malformed.bib` causing `biber` exit 2 and temp-file diagnostics in `.blg` and tool stdout.
  - `bib-biber-multipass.tex`: 5-page document with TOC, `hyperref`, `backref=true`, and `\pageref` into the bibliography, converging across 4 passes.
- **`biblatex` + `bibtex` backend (2 documents)**:
  - `bib-biblatex-bibtex.tex` in both `lualatex` (PDF) and `dvilualatex` (DVI).
- **Plain `\bibliography` + `bibtex` and `natbib` (3 documents)**:
  - `bib-plain-bibtex.tex` in both `lualatex` (PDF) and `dvilualatex` (DVI), and `bib-natbib-bibtex.tex` (`plainnat`).
- **`\include` multi-file documents (2 documents)**:
  - `bib-include-bibtex.tex` (`alpha` style, `\include{bib-inc-chap1}`, `\include{bib-inc-chap2}`) and `bib-include-biber.tex`.
- **`--output-directory` (3 documents)**:
  - `bib-outdir-biber`, `bib-outdir-include-bibtex` (`\include` + `out/` + `bibtex`), and `bib-outdir-plain-dvi` (`dvilualatex` + `out/` + `bibtex`).
- **Job names with spaces (3 documents)**:
  - `bib-spaces-biber` (`:jobname "my paper"`), `bib-spaces-bibtex`, and `bib-spaces-outdir-biber` (`:jobname "my paper" :output-directory "out"`).
- **`\write18` shell escape from the document (5 documents)**:
  - `bib-write18-bibtex-restricted` (`--shell-restricted`, `bibtex` allowed by TeX Live's `shell_escape_commands`), `bib-write18-bibtex-full` (`--shell-escape`), `bib-write18-bibtex-spaces-restricted` (`:jobname "my paper"` + `--shell-restricted`), `bib-write18-biber-restricted` (`--shell-restricted`, verifies `biber` is rejected identically by `shell_escape = p`), and `bib-write18-biber-full` (`--shell-escape`, `biber` runs from `\write18` and resolves citations).
- **`makeindex` and `makeglossaries` (4 documents)**:
  - `bib-makeindex.tex`, `bib-imakeidx-multi.tex` (`imakeidx[noautomatic]` with two indices `concepts` and `names`), `bib-makeglossaries.tex` (Glossary + Acronyms), and `bib-biber-makeindex.tex` (`:tools (:biber :makeindex)`).
- **`bibtex8` with 8-bit ISO-8859-1 names and `.csf` sorting (7 documents, `22907c6`)**:
  - Verified `bibtex8` 0.99d-x4.02 (Release 4.02) and its `.csf` files (`88591lat.csf`, `88591sca.csf`, `ascii.csf`, etc.) resolve via `BSTINPUTS` (`.../bibtex/{bst,csf}//`, checked with `kpsewhich -format=bst 88591lat.csf`), including inside `--output-directory` where `BSTINPUTS` is prepended with `.:..:`.
  - Uses genuine single-byte ISO-8859-1 `bib-8bit-latin1.bib` (`Aberg`, `Ångström`, `Ärzt`, `Évariste`, `Müller` & `Østergaard`, `Österreich`, `Ziegler`) with an `open_read_file` callback decoding `.bbl` lines from ISO-8859-1 to UTF-8 so `bibtex8` exercises true 8-bit case-folding (`Ä`->`ä`, `Ö`->`ö` in `plain.bst`), 8-bit `familyi`/`sortinit` (`biblatex.bst`), and distinct `88591lat.csf` (Latin alphabetical) vs `88591sca.csf` (Scandinavian, `Å`/`Ä`/`Ö` after `Z`) sorting.
  - Plain `\bibliography` + `bibtex8`: `bib-plain-bibtex8.tex` in `lualatex` (PDF) and `dvilualatex` (DVI) with default `88591lat.csf`, plus `bib-plain-bibtex8-sca` (`-c 88591sca.csf`).
  - `biblatex` with `backend=bibtex8`: `bib-biblatex-bibtex8.tex` in `lualatex` (PDF) and `dvilualatex` (DVI) with `-W` (`--wolfgang`), `bib-biblatex-bibtex8-sca` (`-W -c 88591sca.csf`), and `bib-outdir-bibtex8` (`:output-directory "out"`, `-W -c 88591lat.csf`).

## Bugs found and fixed in `src/`

### 1. `--output-directory` invisible to `kpse.find_file` (`8e67656`)

- **Symptom**: Any LaTeX document compiled with `--output-directory=out` diverged from `lualatex` on pass 2+: `expl3` (`\file_if_exist:n` in `expl3.lua`) and `pdftexcmds` (`pdftexcmds.filemdfivesum`) query `kpse.find_file(...)` before reading `.aux`, `.bbl`, `.toc`, and `.out`, and `lisptex` failed to find them in `out/`.
- **LuaTeX C cause**: In `reference/luatex/lua/luainit.c` (lines 428, 1240-1244) and `reference/luatex/lua/lkpselib.c` (lines 216, 235, 279, 298), LuaTeX sets `output_directory` from `--output-directory` or `TEXMF_OUTPUT_DIRECTORY` and checks `output_directory` directly inside `kpse.find_file`. In `lisptex`, `src/engine/lua.lisp` initialized `init-kpse` via `make-configured-kpse` without passing `:output-directory (job-output-directory job)` and before `finalize-startup-security` exported `TEXMF_OUTPUT_DIRECTORY`, leaving `(%kpse-output-directory inst)` as `NIL`.
- **Fix**: Pass `:output-directory (job-output-directory job)` in `make-configured-kpse` and sync `(%kpse-output-directory inst)` (reading `TEXMF_OUTPUT_DIRECTORY` when CLI `--output-directory` is unset) in `finalize-startup-security` (`src/engine/lua.lisp`).
- **Pinned tests**: `pinned-output-directory-kpse` in `tests/engine/pinned.lisp` (covers both `--output-directory` and `TEXMF_OUTPUT_DIRECTORY` env var) plus corpus entries `bib-outdir-biber`, `bib-outdir-include-bibtex`, `bib-outdir-plain-dvi`, and `bib-spaces-outdir-biber`.

### 2. `\jobname` unconditionally quoted spaces when `process_jobname` is unset (`9c972f6`)

- **Symptom**: In plain/initex or any format without a `process_jobname` callback, `--jobname="my paper"` expanded `\jobname` to `"my paper"` in `lisptex` instead of `my paper` as in `luatex`.
- **LuaTeX C cause**: In `reference/luatex/tex/textoken.c` (lines 2504-2520), `print_job_name` invokes the `process_jobname` callback if registered and otherwise calls `tprint(s)` directly without quoting. LuaLaTeX's quoting of spaces in `\jobname` comes from the format's `lualatexquotejobname.lua` callback, not from the engine primitive. `src/engine/convert.lisp` was calling `(print-file-name job-name)` (which quotes names containing spaces) instead of `(tprint job-name)`.
- **Fix**: Call `(tprint job-name)` in `print-job-name` when `process_jobname` is unset or returns nil (`src/engine/convert.lisp`).
- **Pinned tests**: `pinned-jobname-with-spaces` in `tests/engine/pinned.lisp` (verifies raw unquoted `\jobname` without callback, custom `process_jobname` callback override, and quoted `\jobname` under LuaLaTeX) plus corpus entries `bib-spaces-biber`, `bib-spaces-bibtex`, `bib-spaces-outdir-biber`, and `bib-write18-bibtex-spaces-restricted`.

## Exact verification results

All builds, tests, and corpus runs executed inside `nix develop` through the machine-wide slot wrapper (`flock`, `JOBS=1`, `TMPDIR=/home/taylor/.cache/lisptex-tmp`). Full-repo engine/LaTeX checks ran on `b10d366`; after cherry-picking `ae492de` (`e005d74`) and `2fe208d` (`ce5f469`) and adding the 7 live `bibtex8` entries (`22907c6`, no `src/` or harness code changes), lint, `lisptex-harness`, all 37 `:bibliographies` entries, `bibtex8` self-determinism, and the plain corpus were re-run on `22907c6`.

### Suites and lint

| Check | Commit | Result | Details |
|---|---|---|---|
| `scripts/test/lint.sh` | `22907c6` | PASS | Mallet: `No problems found.` |
| `lisptex-harness` | `22907c6` | PASS | 271 passed, 0 failed, 0 skipped (22 s) |
| `lisptex` | `b10d366` | PASS | 348 passed, 0 failed, 0 skipped (23 s) |
| `lisptex-engine` (`TRIALS=10`, `TIMEOUT=60`) | `b10d366` | PASS | 504 passed, 0 failed, 0 skipped (631 s); includes all `tests/engine/programs/*.tex`, `pinned-output-directory-kpse`, `pinned-jobname-with-spaces`, and all property families |

### Corpus runs (`--accept=identical`, `--no-cache`)

| Corpus slice | Commit | Docs | Pages | identical | clean | ref s | lisptex s |
|---|---|---:|---:|---:|---:|---:|---:|
| Plain corpus (`--tag=plain`) | `22907c6` | 12 | 27 | 12/12 | 12/12 | 1.0 | 1.4 |
| Bibliography corpus (`--tag=bibliographies`) | `22907c6` | 37 | 57 | 37/37 | 37/37 | 139.3 | 226.1 |
| `bibtex8` self-determinism (`--self --tag=bibtex8`) | `22907c6` | 7 | 7 | 7/7 | 7/7 | 20.7 | 20.6 |
| Bibliography self-determinism (`--self --tag=bibliographies`) | `b10d366` | 30 | 50 | 30/30 | 30/30 | 112.5 | 112.4 |
| Full LaTeX corpus shard 1/2 (`--tag=latex --shard=1/2`) | `b10d366` | 73 | 141 | 73/73 | 73/73 | 146.8 | 231.4 |
| Full LaTeX corpus shard 2/2 (`--tag=latex --shard=2/2`) | `b10d366` | 72 | 143 | 72/72 | 72/72 | 153.8 | 247.7 |
| **Full LaTeX corpus total (`--tag=latex`)** | `b10d366` | **145** | **284** | **145/145** | **145/145** | **300.6** | **479.1** |

Zero `[the manifest says ...]` pass-count mismatches across all corpus runs (12 plain + 152 LaTeX entries).

#### Per-document breakdown of the 37 `:bibliographies` corpus entries (`22907c6`)

| Document | Format | Passes | Pages | Verdict | Clean | ref s | lisptex s |
|---|---|---:|---:|---|---|---:|---:|
| `latex/bib-biber-numeric.tex` | lualatex | 4 | 1 | identical | yes | 6.56 | 10.51 |
| `latex/bib-biber-authoryear.tex` | lualatex | 4 | 1 | identical | yes | 5.05 | 9.01 |
| `latex/bib-biber-apa.tex` | lualatex | 4 | 1 | identical | yes | 6.43 | 10.98 |
| `latex/bib-biber-refsections.tex` | lualatex | 4 | 1 | identical | yes | 5.62 | 9.66 |
| `latex/bib-biber-full.tex` | lualatex | 4 | 2 | identical | yes | 6.87 | 11.16 |
| `latex/bib-biber-unresolved.tex` | lualatex | 4 | 1 | identical | yes | 5.05 | 8.69 |
| `latex/bib-biber-malformed.tex` | lualatex | 3 | 1 | identical | yes | 3.79 | 6.56 |
| `latex/bib-biber-multipass.tex` | lualatex | 4 | 5 | identical | yes | 6.55 | 10.71 |
| `latex/bib-biblatex-bibtex.tex` | lualatex | 4 | 1 | identical | yes | 4.55 | 8.30 |
| `latex/bib-biblatex-bibtex.tex (dvi)` | dvilualatex | 4 | 1 | identical | yes | 4.16 | 8.43 |
| `latex/bib-plain-bibtex.tex` | lualatex | 3 | 1 | identical | yes | 1.50 | 1.52 |
| `latex/bib-plain-bibtex.tex (dvi)` | dvilualatex | 3 | 1 | identical | yes | 1.27 | 1.48 |
| `latex/bib-natbib-bibtex.tex` | lualatex | 3 | 1 | identical | yes | 1.49 | 1.50 |
| `latex/bib-include-bibtex.tex` | lualatex | 3 | 4 | identical | yes | 1.53 | 1.59 |
| `latex/bib-include-biber.tex` | lualatex | 4 | 4 | identical | yes | 5.17 | 9.02 |
| `latex/bib-outdir-biber` | lualatex | 4 | 1 | identical | yes | 6.80 | 11.41 |
| `latex/bib-outdir-include-bibtex` | lualatex | 3 | 4 | identical | yes | 1.61 | 1.70 |
| `latex/bib-outdir-plain-dvi (dvi)` | dvilualatex | 3 | 1 | identical | yes | 1.45 | 1.66 |
| `latex/bib-spaces-biber` | lualatex | 4 | 1 | identical | yes | 6.64 | 11.04 |
| `latex/bib-spaces-bibtex` | lualatex | 3 | 1 | identical | yes | 1.49 | 1.49 |
| `latex/bib-spaces-outdir-biber` | lualatex | 4 | 1 | identical | yes | 6.60 | 11.24 |
| `latex/bib-write18-bibtex-restricted` | lualatex | 3 | 1 | identical | yes | 1.60 | 1.61 |
| `latex/bib-write18-bibtex-full` | lualatex | 3 | 1 | identical | yes | 1.54 | 1.51 |
| `latex/bib-write18-bibtex-spaces-restricted` | lualatex | 3 | 1 | identical | yes | 1.52 | 1.51 |
| `latex/bib-write18-biber-restricted` | lualatex | 3 | 1 | identical | yes | 3.10 | 5.85 |
| `latex/bib-write18-biber-full` | lualatex | 4 | 1 | identical | yes | 7.00 | 10.84 |
| `latex/bib-makeindex.tex` | lualatex | 3 | 3 | identical | yes | 1.38 | 1.42 |
| `latex/bib-imakeidx-multi.tex` | lualatex | 3 | 4 | identical | yes | 1.88 | 2.58 |
| `latex/bib-makeglossaries.tex` | lualatex | 3 | 1 | identical | yes | 2.49 | 4.36 |
| `latex/bib-biber-makeindex.tex` | lualatex | 4 | 2 | identical | yes | 6.66 | 10.48 |
| `latex/bib-plain-bibtex8.tex` | lualatex | 3 | 1 | identical | yes | 1.52 | 1.56 |
| `latex/bib-plain-bibtex8.tex (dvi)` | dvilualatex | 3 | 1 | identical | yes | 1.35 | 1.56 |
| `latex/bib-plain-bibtex8-sca` | lualatex | 3 | 1 | identical | yes | 1.56 | 1.59 |
| `latex/bib-biblatex-bibtex8.tex` | lualatex | 4 | 1 | identical | yes | 4.49 | 8.37 |
| `latex/bib-biblatex-bibtex8.tex (dvi)` | dvilualatex | 4 | 1 | identical | yes | 4.22 | 8.41 |
| `latex/bib-biblatex-bibtex8-sca` | lualatex | 4 | 1 | identical | yes | 4.35 | 8.32 |
| `latex/bib-outdir-bibtex8` | lualatex | 4 | 1 | identical | yes | 4.46 | 8.46 |

### Locally cached arXiv `.bib` sample (no downloads)

Following `docs/reports/m10-arxiv.md`, 10 papers shipping `.bib` files were selected from the local cache `/home/taylor/.cache/lisptex-tmp/arxiv/` and compiled under the existing read-only TeX Live 2025 overlay `/home/taylor/.cache/lisptex-tmp/arxiv-extra-tl` with shipped `.bbl`, `.blg`, `.bcf`, and `.run.xml` stripped so each engine ran real `bibtex` or `biber` on its own `.aux`/`.bcf` and `.bib` files (level 3 `--accept=identical --no-cache`, `--no-shell-escape`, max 6 passes).

**Result: 10/10 clean, 10/10 `identical` PDFs (201 pages total), 9/10 LuaLaTeX exit 0, 8/10 regenerated non-empty `.bbl` from `.bib`.**

| Paper | Field | Tool | Ref exit | Passes | Pages | Tool runs (exit) | Generated `.bbl` | Verdict | Clean | ref s | lisptex s | Note |
|---|---|---|---:|---:|---:|---|---:|---|---|---:|---:|---|
| `1805.00243v4` | physics | `bibtex` | 0 | 3 | 44 | `bibtex(0), bibtex(0)` | 2,256 B | identical | yes | 7.6 | 17.2 | |
| `2006.03718v1` | econ | `bibtex` | 0 | 3 | 18 | `bibtex(2), bibtex(2)` | 9,562 B | identical | yes | 4.3 | 8.9 | |
| `2210.00353v2` | math | `bibtex` | 0 | 3 | 7 | `bibtex(0), bibtex(0)` | 5,444 B | identical | yes | 3.4 | 5.9 | |
| `2212.00425v2` | physics | `bibtex` | 0 | 4 | 10 | `bibtex(0) x3` | 41,870 B | identical | yes | 5.7 | 11.2 | |
| `2310.00646v2` | stat | `bibtex` | 0 | 4 | 37 | `bibtex(0) x3` | 16,572 B | identical | yes | 8.4 | 19.5 | |
| `2310.00861v1` | stat | `biber` | 1 | 1 | 21 | none | 0 B | identical | yes | 1.9 | 4.1 | Upstream `xypdf` pdfTeX version error on pass 1 |
| `2310.03435v1` | econ | `bibtex` | 0 | 3 | 9 | `bibtex(0), bibtex(0)` | 7,850 B | identical | yes | 3.9 | 7.7 | |
| `2310.03692v3` | econ | `bibtex` | 0 | 3 | 16 | `bibtex(2), bibtex(2)` | 0 B | identical | yes | 6.1 | 13.7 | Missing unbundled journal style `te.bst` |
| `2509.01504v3` | q-bio | `bibtex` | 0 | 3 | 33 | `bibtex(0), bibtex(0)` | 12,055 B | identical | yes | 4.1 | 9.2 | Shipped no `.bbl`; grew 28 p -> 33 p with refs |
| `2509.02746v1` | q-bio | `bibtex` | 0 | 4 | 6 | `bibtex(0) x3` | 4,830 B | identical | yes | 3.2 | 5.7 | |

## Known gaps

1. ~~`bibtex8` missing from `flake.nix`~~ (**resolved** in `ce5f469`, cherry-picked from `2fe208d` after `ae492de` -> `e005d74`): `bibtex8` 0.99d-x4.02 and all TeX Live `.csf` tables (`88591lat.csf`, `88591sca.csf`, etc., resolved via `BSTINPUTS` / `kpsewhich -format=bst`) are now present in `nix develop`, and 7 live `bibtex8` corpus entries (`22907c6`) pass 7/7 `identical` against `lualatex`/`dvilualatex`.
2. **`xindy` is not installed in `flake.nix`**: `makeglossaries` runs with `makeindex` by default (covered by `bib-makeglossaries.tex`), which does not need `xindy`.
3. **arXiv `biber` paper in local cache**: Only one cached `.bib`-shipping arXiv paper (`2310.00861v1`) uses `biblatex`/`biber`, and it halts on pass 1 in upstream `lualatex` due to `xypdf` checking pdfTeX version primitives (producing an identical 21-page partial PDF in both engines without reaching `biber`). Full real-`biber` parity is covered extensively by the 14 `biber` entries in the corpus manifest.
