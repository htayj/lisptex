# x-synctex: SyncTeX port from LuaTeX 1.22

## What exists

`lisptex-synctex` (package `lisptex.synctex`, `src/synctex/`, `lisptex-synctex.asd`) ports `synctex.c` and `synctex-luatex.h` of LuaTeX 1.22.0 (TeX Live svn74917) and wires all callers in `tex/`, `lua/`, `pdf/`, `shipout/`, `nodes/`, `nodelib/`, `tokens/`, `print/`, `texlib/`, and CLI/main. Branch `w/x-synctex` starts from `w/night` (`88ab29c`); `flake.lock` is untouched.

| File / area | Contents |
|---|---|
| `src/synctex/package.lisp` | Package `lisptex.synctex` and exported API |
| `src/synctex/gzip.lisp` | CFFI bindings to `libz` (`gzopen`, `gzwrite`, `gzread`, `gzclose`), 16 KB buffered `sync-writer` for plain and gzip output, POSIX `unlink` and `rename`, `read-gzip-octets` |
| `src/synctex/context.lisp` | `synctex-host` protocol, `simple-host`, `synctex-context`, Lua `tex.*synctex*` state (`anyway-mode`, `line-field`, `no-files`, `forced-tag`, `forced-line`), node tagging helpers |
| `src/synctex/records.lisp` | Faithful port of `synctex.c`: `synctexinitcommand`, `synctexstartinput`, `synctexterminate`, busy-file creation/renaming (`.synctex(busy)` / `.synctex.gz(busy)`), `--output-directory` and quoted names, preamble/inputs/sheets/content/postamble/postscriptum, magnification and offsets, DVI/PDF coordinate transforms, hlist/vlist/void-box/kern/glue/rule/math/char/node/current records, `SyncTeX written on ...` |
| `src/nodes/{package,model,memory}.lisp` | Packed 64-bit `(synctex 0 (unsigned-byte 64))` slot on `glue`, `math`, `kern`, `box`, `rule`, `glyph`; NIL-by-default hooks `*synctex-new-node*`, `*synctex-new-glyph*`, `*synctex-copy-node*` |
| `src/nodelib/{accessors,data}.lisp` | `get_synctex_fields` and `set_synctex_fields` backed directly by the node slots (replacing side-table stubs) |
| `src/tokens/{package,input}.lisp` | `level-synctex-tag` inherited in `push-level`, zeroed in `push-file`; `:before-read` hook in `push-file` so `synctexstartinput` runs before reading line 1 |
| `src/shipout/{package,backend,host,ship,lists}.lisp` | Optional `synctex-hooks` struct on `shipper` (NIL when off), `:mag` parameter, `pdfshipout.c` / `pdflistout.c` hooks including the `synctex doesn't support math node with not zero glue` warning |
| `src/print/files.lisp` | Optional `(override-silent override-p)` in `finish-output-file` matching `mainbody.c`'s `finish_synctex` callback suppression of `Transcript written on` |
| `src/engine/{synctex,package,state,main,input,lua,assign,shipout,errors}.lisp` | `engine-synctex-host`, lazy activation of node/shipout hooks when `--synctex` or `\synctex` becomes non-zero, `initialize-synctex`, `finish-synctex`, `find-in-output-directory`, quote-stripping matching `pack_file_name`, `finish_synctex` callback |
| `src/texlib/{tex.lua,tex.lisp,status.lisp}` | `tex.setsynctexmode`, `tex.getsynctexmode`, `tex.setsynctexnofiles`, `tex.getsynctexnofiles`, `tex.setsynctextag`, `tex.getsynctextag`, `tex.setsynctexline`, `tex.getsynctexline`, `tex.forcesynctextag`, `tex.forcesynctexline`; `status.output_directory` |
| `src/main/engine.lisp` | Passes `:synctex` and `TEXMF_OUTPUT_DIRECTORY` fallback into `make-job` |
| `harness/{compare,engine,cli,corpus,pdf}.lisp` | Captures `.synctex` and `.synctex.gz` outputs, adds `--synctex=N` to `diff.sh` and `corpus.sh`, compares decompressed SyncTeX content octet-for-octet masking only the run directory, fixes `--output-directory` log and PDF `/ID` matching |

## Exported API (`lisptex.synctex`)

- **Host protocol**: `synctex-host`, `host-synctex-value`, `host-output-mode`, `host-page-height`, `host-total-pages`, `host-current-tag`, `host-current-line`, `host-job-name`, `host-full-log-name`, `host-output-directory`, `host-current-input-name`, `host-work-directory`, `host-pos-h`, `host-pos-v`, `host-write-stdout`, `host-write-stderr`, `simple-host`, `simple-host-stdout`, `simple-host-stderr`.
- **Lifecycle**: `synctex-context`, `make-synctex-context`, `synctex-active-p`, `synctex-init-command`, `synctex-abort`, `synctex-start-input`, `synctex-terminate`.
- **Lua / node tagging**: `synctex-set-mode`, `synctex-get-mode`, `synctex-set-no-files`, `synctex-get-no-files`, `synctex-set-tag`, `synctex-get-tag`, `synctex-set-line`, `synctex-get-line`, `synctex-force-tag`, `synctex-force-line`, `synctex-tag-new-node`, `synctex-tag-glyph`, `synctex-tag-copy-node`.
- **Shipout records**: `synctex-sheet`, `synctex-teehs`, `synctex-pdfxform`, `synctex-mrofxfdp`, `synctex-pdfrefxform`, `synctex-vlist`, `synctex-tsilv`, `synctex-void-vlist`, `synctex-hlist`, `synctex-tsilh`, `synctex-void-hlist`, `synctex-math`, `synctex-horizontal-rule-or-glue`, `synctex-kern`, `synctex-char`, `synctex-node`, `synctex-current`.
- **Utility**: `read-gzip-octets`.

## Zero-overhead path when SyncTeX is off

When neither `--synctex` nor `\synctex` is enabled (`\synctex = 0`), `*synctex-new-node*`, `*synctex-new-glyph*`, and `*synctex-copy-node*` remain `NIL` and `shipper-synctex` remains `NIL`. Node allocation, copying, and shipout traversal execute only a single `NIL` check with no closures, allocations, or foreign calls. Hooks are installed lazily on the first non-zero `--synctex` or `\synctex` assignment (or `tex.setsynctexmode`).

## LuaTeX 1.22 behaviour reproduced

- **`new_kern(w)` tagging (`b99d804`)**: in LuaTeX's `texnodes.c`, `new_kern(w)` allocates via `new_node(kern_node, normal)` (subtype 0, so untagged when `synctex_anyway_mode == 0`) and mutates `subtype` afterwards; only Lua's `node.new("kern", non_zero)` and `copy_node` tag kerns in mode 0. An initial implementation passed the non-zero subtype directly into `new-node` and diverged on `synctex-basic.tex`; fixing `new-kern` in `src/nodes/memory.lisp` resolved it.
- **Forms (`SYNCTEX_SUPPORT_PDF_FORM = 0`)**: LuaTeX 1.22 compiles `synctex.c` with `SYNCTEX_SUPPORT_PDF_FORM = 0`, so `SHIPPING_FORM` (`\saveboxresource`) emits `{total_pages+1 ... }total_pages` via `synctexsheet(1000)` / `synctexteehs()` rather than `<form ... >` / `f` records.
- **Coordinates and offsets**: `SYNCTEX_CURVV = \pageheight - pos.v` (using `\pageheight`, not `pdf->page_size.v`); DVI mode subtracts `4736287` (`1in`) from both `curh` and `curv` and writes `X Offset:4736287` and `Y Offset:4736287`.
- **`synctexcurrent()`**: emitted once at the end of a glyph run, writing `ctx.tag,ctx.line` without incrementing `ctx.count`.
- **Flags and compression**: `SYNCTEX_NO_GZ` is set only by a negative `--synctex=-N`; `options & 2` writes gzipped data into `.synctex` (no `.gz` suffix); `options & 8` enables V-compression (`=`).
- **`finish_synctex` callback**: in `mainbody.c`, `finish_synctex` overwrites `callback_id` when `synctex_get_mode() > 0`, suppressing `Transcript written on ...` when the callback is registered.

## Harness comparison

`harness/compare.lisp` compares `.synctex` and `.synctex.gz` files strictly:
- Compression must match (both gzip or both plain, checked by magic bytes `0x1f 0x8b`).
- Gzipped files are decompressed with `gzip -dc` as raw `:latin-1` octets.
- Only literal occurrences of the run directory are replaced with `<DIR>` (no line-wrapping, banner, address, or stats masking).
- The resulting octet strings must satisfy `string=`.

## Benchmark: `latex/beamer.tex` before and after (without SyncTeX)

Measured on `latex/beamer.tex` (2 passes, 6 pages, no SyncTeX) with binaries built from `88ab29c` (pre-SyncTeX `w/night`) and `b99d804` (`HEAD` of `w/x-synctex`), 1 warmup + 7 interleaved rounds (`88ab29c` vs `b99d804` in each round) inside the repo flake via slot 1:

| Metric | Baseline (`88ab29c`, off) | `HEAD` (`b99d804`, off) | Delta |
|---|---:|---:|---:|
| Min | 4.1973 s | 4.1402 s | -1.36% |
| Median | 4.2586 s | 4.2886 s | +0.70% |
| Mean | 4.3089 s | 4.2723 s | -0.85% |

Per-round deltas (`(HEAD - base) / base`): `-2.11%`, `+0.25%`, `+2.46%`, `-3.02%`, `-2.69%`, `-2.78%`, `+2.18%`. No measurable slowdown without SyncTeX (within ~1% run-to-run noise).

For reference, `HEAD` (`b99d804`) on `latex/beamer.tex` with `--synctex=1` over 3 runs measured `4.3466 s`, `4.1691 s`, `4.2150 s` (median `4.2150 s`).

## Verification results

All checks below ran on commit `b99d804` inside `nix develop` through slot `/home/taylor/worktrees/.lisptex-slot.1` with `TMPDIR=/home/taylor/.cache/lisptex-tmp` and `JOBS=1` (`--jobs=1`).

### Lint

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.1 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  /home/taylor/worktrees/.lisptex-hold.sh agent-job -- timeout --kill-after=10 870 \
  nix develop -c scripts/test/lint.sh
```

Result: `✓ No problems found.` (Mallet 0.10.1, 0 warnings, 0 errors).

### Module suites, `lisptex-harness`, and `lisptex`

```
JOBS=1 scripts/test/run-all.sh lisptex-synctex lisptex-nodes lisptex-nodelib \
  lisptex-tokens lisptex-shipout lisptex-print lisptex-texlib lisptex-harness lisptex
```

| Suite | Result | Time | Notes |
|---|---|---:|---|
| `lisptex-synctex` | PASS | 1 s | 6 unit tests (gzip writer, modes/options, forms, DVI/PDF offsets, `synctex-char`/`synctex-node`) |
| `lisptex-nodes` | PASS | 13 s | |
| `lisptex-nodelib` | PASS | 33 s | |
| `lisptex-tokens` | PASS | 1 s | |
| `lisptex-shipout` | PASS | 9 s | |
| `lisptex-print` | PASS | 16 s | |
| `lisptex-texlib` | PASS | 16 s | |
| `lisptex-harness` | PASS | 23 s | Includes `synctex-files-compare-decompressed-octets-masking-only-run-directory` |
| `lisptex` | PASS | 21 s | Includes `synctex-cli-options-and-modes`, `synctex-output-directory-and-quoted-names`, `synctex-cli-view-and-edit-match` |

### Pinned programs and generated `SYNCTEX` family (200 programs)

```
LISPTEX_ENGINE_FAMILIES=SYNCTEX LISPTEX_ENGINE_TRIALS=200 JOBS=1 scripts/test/run-all.sh lisptex-engine
```

- `PASS lisptex-engine` (89 s): 440 passed, 0 failed, 0 skipped.
- All 75 pinned programs clean and identical (including new `synctex-basic.tex`, `synctex-dvi-mag.tex`, `synctex-forms.tex`, `synctex-lua.tex`).
- `GATE SYNCTEX: programs=200 agreed=200 transient=0 diverged=0 timed-out=0 crashed=0` — exercises boxes, void boxes, shifted boxes, rules and leaders, kerns and glues, inline and display math, `\mathsurround`/`\mathsurroundskip`, `\halign`/`\valign`, `\insert` with custom `\output`, PDF `saveboxresource`/`useboxresource` (immediate, deferred, nested forms), `\input`/`\scantokens`/`tex.print`/subdirectory/empty input files, Lua `tex.*synctex*` modes 0–4 and `node.direct.*synctex_fields`, and CLI `--synctex` values `1`, `-1`, `2`, `8`, `9`, `-8`, `0`.
- `PINNED-SYNCTEX-LATEX-AND-CLI`: 58/58 passed (multi-page LaTeX with math, tabular, footnote, `\input{part.tex}`, `--synctex=1` and `--synctex=-1`, level-3 identical PDF + `.synctex(.gz)`, plus pinned TeX Live `synctex view` and `synctex edit` identical).

### Engine families near the change (20 trials each)

```
LISPTEX_ENGINE_FAMILIES="HBOX-MATERIAL,VBOX-MATERIAL,PARAGRAPHS,LUA-NODE-ACCESS,HALIGN,VALIGN,PAGE-BREAKING,INSERTIONS,OUTPUT-ROUTINES,MATH-INLINE,MATH-DISPLAYS,PDF-TEXT,PDF-RULES,PDF-FORMS,PDF-DOCUMENT,LATEX-CLASSES,LATEX-PDF-TEXT,SYNCTEX" \
  LISPTEX_ENGINE_TRIALS=20 JOBS=1 scripts/test/run-all.sh lisptex-engine
```

- `PASS lisptex-engine` (148 s): 440 passed, 0 failed, 0 skipped; 0 diverged across all 18 × 20 = 360 generated programs.

### Corpus documents with `--synctex=1`

```
scripts/test/corpus.sh --level=3 --accept=identical --synctex=1 --jobs=1 --no-cache \
  plain/story.tex plain/math.tex plain/tables.tex \
  latex/minimal.tex latex/sections.tex latex/amsmath.tex latex/beamer.tex
```

- **18/18 clean, 18/18 `identical`** (44 pages total; ref 13.3 s, lisptex 19.1 s):
  `plain/story.tex`, `plain/math.tex`, `plain/tables.tex` (PDF, DVI, ini-plain), `latex/minimal.tex` (lualatex, lualatex-dev, dvilualatex), `latex/sections.tex` (lualatex 9p, dvilualatex 9p), `latex/amsmath.tex` (lualatex, dvilualatex), `latex/beamer.tex` (lualatex 6p, dvilualatex 6p).

### arXiv paper `1612.00315v2` and pinned TeX Live `synctex` CLI

1. **Unmodified repo flake**:
   ```
   scripts/test/arxiv.sh --accept=identical --jobs=1 --no-cache 1612.00315v2
   ```
   Result: **1/1 clean (`identical`)**, both fail with exit code 1 and 0 pages (`! LaTeX Error: File 'srcltx.sty' not found.`, ref 0.405 s, lisptex 0.469 s).
2. **Expanded TeX Live overlay** (`/home/taylor/.cache/lisptex-tmp/arxiv-extra-tl` providing `srcltx.sty` and `xy`):
   Result: **1/1 clean (`identical`)**, both exit 1 (`! Package xypdf Error: pdfTeX version 1.40.0 or higher is needed for the xypdf`) and produce 16 pages (ref 1.810 s, lisptex 2.573 s). `main.pdf`, `terminal` (`SyncTeX written on main.synctex.gz.`), `main.log`, and `main.synctex.gz` (742,659 decompressed octets, 172,411 compressed octets) all match byte-for-byte.
3. **Pinned TeX Live `synctex` CLI** (`version 1.5`, client `1.21`) on the 16-page `1612.00315v2` outputs (and also checked in `synctex-cli-view-and-edit-match` and `pinned-synctex-latex-and-cli`):
   - `synctex view`: 5/5 identical — lines 183 (Page 1), 263 (Page 3), 413 (Page 7), 563 (Page 12), 763 (Page 15).
   - `synctex edit`: 4/4 identical — `1:200:300` (Line 173), `5:200:300` (Line 357), `10:200:300` (Line 521), `16:200:300` (Line 847).

### Full corpus `plain` and `latex`

```
scripts/test/corpus.sh --tag=plain --jobs=1
scripts/test/corpus.sh --tag=latex --shard=1/3 --jobs=1
scripts/test/corpus.sh --tag=latex --shard=2/3 --jobs=1
scripts/test/corpus.sh --tag=latex --shard=3/3 --jobs=1
```

| Corpus | Clean | Verdict | Pages | Ref time | lisptex time |
|---|---|---|---:|---:|---:|
| `plain` | 12/12 | 12/12 `identical` | 27 | 1.2 s | 1.4 s |
| `latex` (shard 1/3) | 39/39 | 39/39 `identical` | 83 | 73.4 s | 109.4 s |
| `latex` (shard 2/3) | 38/38 | 38/38 `identical` | 80 | 71.8 s | 107.6 s |
| `latex` (shard 3/3) | 38/38 | 38/38 `identical` | 71 | 66.3 s | 85.8 s |
| `latex` total | 115/115 | 115/115 `identical` | 234 | 211.5 s | 302.8 s |

## Known gaps

- **`synctex-char` and `synctex-node`**: implemented and unit-tested in `lisptex-synctex` to match `synctex.c`, and (just as in LuaTeX 1.22's `pdflistout.c`) not called during shipout.
- **PDF form record markers (`synctex-pdfxform`, `synctex-mrofxfdp`, `synctex-pdfrefxform`)**: implemented as no-ops matching LuaTeX 1.22 (`SYNCTEX_SUPPORT_PDF_FORM = 0`), where forms use `synctexsheet`/`synctexteehs`.
- **`tex.run_boot`**: Lua-driven boot is not yet implemented in `lisptex`, so it does not call `synctexinitcommand`.
- **Non-SyncTeX `--output-directory` callers**: `--recorder` (`.fls` placement in `src/main/recorder.lisp`) and `finish-pdf-run` empty-PDF cleanup (`src/engine/pdf.lisp`) were left untouched as outside SyncTeX scope.
- **`TEXMF_OUTPUT_DIRECTORY` propagation**: `lisptex` reads `TEXMF_OUTPUT_DIRECTORY` as fallback when `--output-directory` is unset, but does not call `setenv("TEXMF_OUTPUT_DIRECTORY", ...)` into the process-global environment so in-process test runs remain isolated.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, Mallet 0.10.1, zlib (`libz`), TeX Live `synctex` 1.5 (client 1.21), parachute, check-it.
