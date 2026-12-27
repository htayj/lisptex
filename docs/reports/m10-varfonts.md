# m10-varfonts: Variable fonts (glyf+gvar, CFF2, CFF2 TTC)

Branch `w/m10-varfonts` (engine changes in `f5fff6a`, tests and corpus in `d16b1c1` and `70e8cee`).
Covers OpenType and TrueType variable fonts in `lisptex` against TeX Live 2025 `lualatex` and
`luahbtex` (`luaotfload` 3.29, `fontspec`) at parity level 3 (corpus) and level 2 plus
octet-for-octet `main.pdf` (pinned programs and the `VARIABLE-FONTS` generated family).

## What is covered

### Variable font set (`$LISPTEX_VARIABLE_FONTS`)

| Font | Format | Axes | Named instances |
| --- | --- | --- | --- |
| `InterVariable.ttf` | TrueType (`glyf`+`gvar`) | `wght` 100..900 (def 400), `opsz` 14..32 (def 14) | 9 (`Thin`..`Black`) |
| `InterVariable-Italic.ttf` | TrueType (`glyf`+`gvar`) | `wght` 100..900 (def 400), `opsz` 14..32 (def 14) | 9 (`Thin Italic`..`Black Italic`) |
| `RobotoFlex[GRAD,...,wght].ttf` | TrueType (`glyf`+`gvar`) | 13 axes (`wght`, `wdth`, `slnt` -10..0, `opsz`, `GRAD` -200..150, `XOPQ`, `YOPQ`, `XTRA`, `YTUC`, `YTLC`, `YTAS`, `YTDE` -305..-98, `YTFI`) | 20 (`Thin`..`ExtraBlack Italic`) |
| `SourceSerif4Variable-Roman.otf` | CFF2 | `wght` 200..900 (def 400), `opsz` 8..60 (def 20) | 30 (`Caption`/`SmText`/(plain)/`Subhead`/`Display` × weights) |
| `SourceSerif4Variable-Italic.otf` | CFF2 | `wght` 200..900 (def 400), `opsz` 8..60 (def 20) | 30 italic instances |
| `SourceHanSans-VF.otf.ttc` | CFF2 TTC (5 faces, 65,535 glyphs) | `wght` 250..900 (def 250) | 7 (`ExtraLight`..`Heavy`), faces 0=JP, 1=KR, 2=SC, 3=TC, 4=HC |

### Corpus documents (`harness/corpus/manifest.lisp`, tag `:variable-fonts`)

All 5 documents are compared at level 3 (exit status, terminal, log, `.aux`, and PDF structure/octets):

| Document | Format | Coverage |
| --- | --- | --- |
| `plain/variable-fonts.tex` | `luahbtex` (PDF) | Plain `luaotfload` across all 6 files; `base`, `node`, and `harf` modes; `axis={...}` (including `opsz=auto`) and `instance=...`; OpenType features (`+kern`, `+liga`, `+tnum`, `+zero`, `+onum`, `+smcp`), letterspacing, expansion/protrusion; RGB and RGBA `color=`; all 5 TTC subfonts `(0)`..`(4)` of Source Han Sans VF |
| `latex/variable-fonts-ttf.tex` | `lualatex` | `fontspec` on Inter Variable (Roman + Italic); `Renderer=Node` and `Renderer=HarfBuzz`; default, `Weight=`, `OpticalSize=`, `RawAxis=`, `Instance=`; multiple instances and shared instance at different sizes in one document; kerning, ligatures, features (`+tnum`, `+zero`, `+ss01`, `+cv01`, `+frac`, `-kern`, `-liga`), accented composites and combining marks; `Colour=` (RGB/RGBA) and `xcolor` `\textcolor` |
| `latex/variable-fonts-axes.tex` | `lualatex` | `fontspec` on Roboto Flex (13 axes); `Renderer=Node` and `Renderer=HarfBuzz`; `Weight=`, `Width=`, `Slant=`, optical size and all 9 parametric axes; named instances; out-of-range clamping below min and above max; features and colour |
| `latex/variable-fonts-cff2.tex` | `lualatex` | `fontspec` on Source Serif 4 Variable (Roman + Italic, CFF2); `Renderer=Node` and `Renderer=HarfBuzz`; default, `Instance=`, `Weight=` + `RawAxis={opsz=...}`, out-of-range clamping; `Numbers=OldStyle`, `+smcp`, `+frac`, `+dlig`; Latin/Greek/Cyrillic/combining marks; multiple instances in one document; colour |
| `latex/variable-fonts-cjk.tex` | `lualatex` | `fontspec` on Source Han Sans VF (`.otf.ttc`, `Renderer=HarfBuzz`); default, `Instance=` (`Light`, `Regular`, `Heavy`), `Weight=550`, out-of-range `Weight=1200`; CJK/Kana/Latin text; colour |

### Pinned regression programs and unit tests

- `tests/pdffont-sfnt/properties.lisp` (`glyph-stream-provider-and-cff2-fallbacks`): unit tests for
  `subset-truetype-cid` (`streamprovider` 2 and 3), `subset-cff-from-sfnt` (`streamprovider` 1),
  CFF2 `Private` dictionary preservation when `pdict` is `NIL`, and CFF2 `blend`/`setvsindex`
  warning and `endchar` fallback.
- `tests/engine/programs/pdf-glyph-stream-provider.tex`: direct Lua `glyph_stream_provider` callback
  in modes 1 (CFF charstring), 2 (TrueType `glyf`), and 3 (TrueType metrics + `glyf`).
- `tests/engine/otf-programs/pdf-varfont-ttf-provider.tex`: Inter and Roboto Flex (`glyf`+`gvar`) in
  Node and HarfBuzz modes.
- `tests/engine/otf-programs/pdf-varfont-cff2-provider.tex`: Source Serif 4 (CFF2) in Node and
  HarfBuzz modes.
- `tests/engine/otf-programs/pdf-varfont-ttc-harf.tex`: Source Han Sans VF `.otf.ttc` subfonts `(0)`,
  `(1)`, `(2)` in HarfBuzz mode.
- `tests/engine/otf-programs/pdf-varfont-ttc-node-error.tex`: Source Han Sans VF `.otf.ttc` in Node
  mode matching LuaTeX's fatal `(ttf): loca table not found` failure (exit code 1).
- `tests/engine/otf-programs/pdf-varfont-cff2-noprovider.tex`: CFF2 variable font with
  `glyph_stream_provider` removed, matching LuaTeX's `warning  (cff2): unsupported blend operator`
  and `endchar` fallback.

### Generated family `VARIABLE-FONTS` (`tests/engine/otf.lisp`)

Placed alongside the OpenType families in `tests/engine/otf.lisp`. Each program defines four fonts
(`\f0`..`\f3`) under `luahbtex` with PDF output, frequently reusing one primary variable font across
multiple slots with different axes, instances, sizes, and modes. Randomly varies:

- all 6 variable font files and TTC subfont indices `(0)`..`(4)` plus out-of-range subfonts;
- axis values at minimum, default, maximum, interior integers, fractional values, below-minimum and
  above-maximum out-of-range values, both 4-char tags and full axis names (`weight`, `width`,
  `slant`, `opticalsize`), and unknown axis tags (`ZZZZ`);
- named instances (valid, unknown `NoSuchInstance`, and `instance=` combined with `axis=`);
- modes (`node`, `harf`, `base`, default), biasing `SourceHanSans-VF.otf.ttc` toward `harf` while
  keeping ~17% `node`/`base` to exercise failure parity;
- OpenType features (`+kern`/`-kern`, `+liga`/`-liga`, `+smcp`, `+onum`, `+lnum`, `+tnum`, `+pnum`,
  `+zero`, `+frac`, `+ss01`, `+ss02`, `+dlig`, `+calt`, `+case`, `+sups`, `+subs`, `+mark`,
  `letterspace`, `kernfactor`, `embolden`, `slant`) and RGB/RGBA `color=`;
- kerning pairs, ligatures, digits/fractions, accented composites, combining marks, Greek/Cyrillic,
  CJK/Kana/Hangul, discretionaries, `\showbox3`, `glyphs(3)`, and compact Lua `varfontinfo`
  (checking `streamprovider`, parameters, and sample character metrics).

Compared at level 2 (exit code, terminal, `main.log`, `main.nodes`) plus octet-for-octet `main.pdf`
(with `/ID` masked).

**Cache isolation note.** `fontloader-2023-12-28.lua:14752` (`reorderfeatures`) iterates
`for script,languages in next,scripts do`, whose string-key traversal order depends on Lua 5.3's
per-process random hash seed (`luai_makeseed`). In `SourceSerif4Variable-{Roman,Italic}.otf`, GSUB
lookup `s_s_10` belongs to both `locl` and `ss01`, so consecutive `luahbtex` runs against themselves
alternate between `["order"]={ "ss01", "locl" }` and `["order"]={ "locl", "ss01" }` inside
`otl/sourceserif4variable-*.lua`. `varfont-verdict` therefore gives both engines the same external
temporary `TEXMFCACHE`/`TEXMFVAR` directory (seeded with the pre-warmed names database and cleared
of `luatex-cache/generic/fonts/` between the reference and subject runs), so both engines parse
every variable font cold from scratch and record the exact same cache path in `main.log` without
diffing `otl/*.lua` cache files.

## Bugs found and fixed

All engine fixes are in commit `f5fff6a`.

### 1. `glyph_stream_provider` callback not wired (`streamprovider` 1, 2, 3)

- **Symptom**: `InterVariable.ttf` and `RobotoFlex` embedded unvaried base `glyf` outlines
  (`FontFile2` mismatch at level 3); `SourceSerif4Variable-*.otf` aborted with an unhandled Lisp
  error `Unsupported Type 2 operator 16`.
- **Cause (LuaTeX C reference)**: `luaotfload` handles variable font outlining by setting
  `streamprovider` (`1` for CFF2, `2` for TrueType in Node mode, `3` for TrueType in HarfBuzz mode)
  and registering the `glyph_stream_provider` callback (`lua/lcallbacklib.c`). In
  `font/tt_glyf.c:164-452`, `streamprovider == 3` calls `glyph_stream_provider(id, gid, 3, ogid)`
  for `(advw, lsb, advh, tsb)` metrics and `streamprovider` 2/3 calls
  `glyph_stream_provider(id, gid, 2)` for varied `glyf` bytes (growing the `glyf` buffer as needed
  while keeping the short-`loca` decision tied to the original `glyf_table_size` with
  `(off >> 1) & 0xFFFF`). In `font/writecff.c:2784-2807, 2929-3048`, `streamprovider == 1` calls
  `glyph_stream_provider(id, gid, 1)` to obtain Type 2 charstring bytes directly. `lisptex` read
  `streamprovider` into `texfont` in `fontlib`, but never passed it to `pdfbackend` or invoked the
  callback.
- **Fix**:
  - `src/fontlib/uses.lisp`: pass `:stream-provider (fonts:texfont-stream-provider font)` to
    `pdf:make-font-details`.
  - `src/pdfbackend/package.lisp`, `src/pdfbackend/host.lisp`, `src/engine/pdf.lisp`: add
    `stream-provider` slot to `font-details` and `glyph-stream-provider` host generic invoking
    `run-callback "glyph_stream_provider"` (`"dddd"` for mode 3, `"L"` for modes 1 and 2).
  - `src/pdfbackend/wide-fonts.lisp`: thread `tex-font`, `stream-provider`, and
    `glyph-stream-provider` into `subset-cff-from-sfnt` and `subset-truetype-cid`.
  - `src/pdffont-sfnt/tt-glyf.lisp`: implement modes 2 and 3 in `tt-build-tables` /
    `subset-truetype-cid` with growable `glyf` `octet-buf`, matching `tt_glyf.c:164-452`.
  - `src/pdffont-sfnt/cff.lisp`: implement mode 1 in `subset-cff` / `subset-cid-cff` /
    `subset-cff-from-sfnt`, matching `writecff.c:2784-2807, 2929-3048`.

### 2. TTC outline format check diverged from LuaTeX `has_ttf_outlines`

- **Symptom**: `SourceHanSans-VF.otf.ttc` in HarfBuzz mode failed in `lisptex` with
  `! error:  (ttf): loca table not found`, whereas `lualatex` and `luahbtex` succeeded and embedded
  the CFF2 subset cleanly.
- **Cause (LuaTeX C reference)**: `font/writefont.c:756-771` (`has_ttf_outlines`) checks
  `fopen(fm->ff_name, "rb")`: if `fopen` returns `NULL`, it returns `0` (not TrueType); otherwise it
  returns `1` unless the first 4 bytes are `"OTTO"`. In HarfBuzz mode, `luaotfload-harf-define.lua`
  sets `filename = "harfloaded:" .. path`, so `fopen` returns `NULL`, `has_ttf_outlines` returns
  `0`, and the font stays `:opentype` and embeds via `writetype0` (`CFF2`). In Node/Base mode,
  `filename` is the real path, so `fopen` reads `"ttcf"` (`!= "OTTO"`), switches the font to
  `:truetype`, and `writetype2` (`make_tt_subset`, which checks `"CFF "` but not `"CFF2"`) aborts
  with `(ttf): loca table not found`. `lisptex`'s `outline-format` inspected the loaded font
  octets directly, so it saw `"ttcf"` in HarfBuzz mode too.
- **Fix**: Added `pb:file-header-octets` (`src/pdfbackend/package.lisp`, `src/pdfbackend/host.lisp`,
  `src/engine/pdf.lisp`) opening `(native-path name)` directly without `harfloaded:` stripping or
  kpse fallback, and replaced `outline-format` in `src/pdfbackend/wide-fonts.lisp` with
  `has-ttf-outlines-p` and `effective-wide-format`. HarfBuzz mode now embeds `SourceHanSans-VF.otf.ttc`
  identically to LuaTeX, and Node/Base mode fails with the exact same `(ttf): loca table not found`
  error.

### 3. CFF2 `Private` dictionary removal when `pdict` is `NIL`

- **Symptom**: Found by auditing `src/pdffont-sfnt/cff.lisp` against `font/writecff.c:2579-2585`.
- **Cause (LuaTeX C reference)**: `writecff.c:2579-2585` only removes `"Private"` from `fdarray[i]`
  when `cff->private[i]` is non-NULL and serializes to `< 1` byte; when `cff->private[i]` is `NULL`
  (as in CFF2), `"Private" 0 0` is kept. `cff-write-fontfile` removed `"Private"` unconditionally
  when `pdict` was `NIL`.
- **Fix**: Guarded `cff-dict-remove` on `(and pdict (< priv-len 1))` in `cff-write-fontfile`
  (`src/pdffont-sfnt/cff.lisp`).

### 4. CFF2 `gsubr` count size, `blend`/`setvsindex` warnings, and stack-overflow fallback

- **Symptom**: When `glyph_stream_provider` was removed on `SourceSerif4Variable-Roman.otf`,
  `lisptex` exited with `(cff): Type 2 stack overflow`, while `luahbtex` printed
  `warning  (cff2): unsupported blend operator` and embedded the font.
- **Cause (LuaTeX C reference)**:
  - `writecff.c:933` reads `gsubr` using 2-byte `cff_get_index` (`:cff2-p nil`), not 4-byte CFF2
    count.
  - `writecff.c:1730-2414` recognizes Type 2 operators `15` (`cs_setvsindex`, warning
    `"cff2"` / `"unsupported setvindex operator"`) and `16` (`cs_blend`, warning
    `"cff2"` / `"unsupported blend operator"`), sets `CS_STACK_ERROR` / `CS_PARSE_ERROR` in state
    instead of throwing immediately, and in CFF2 mode writes `endchar` (byte 14) rather than
    signaling a fatal error.
  - `writetype0.c` maps `cff-error`, `sfnt-missing-table`, and `sfnt-error` to LuaTeX fatal error
    modules (`"cff"`, `"ttf font"`, `"type 0"`).
- **Fix**: Updated `cff-read-subrs`, `cs2-do-operator1`, `cs2-do-operator2`, and `cs2-exec` in
  `src/pdffont-sfnt/cff.lisp`, threaded `:warn` from `src/pdfbackend/wide-fonts.lisp`, and wrapped
  `subset-cff-from-sfnt` in `handler-case` in `src/pdfbackend/wide-fonts.lisp`.

## Exact results

All checks below ran on commit `70e8cee` (with `build/lisptex` built from `f5fff6a`) through the
machine-wide slot and wrapper:

### Lint and module suites

| Check | Result | Time |
| --- | --- | --- |
| `scripts/test/lint.sh` | `✓ No problems found.` | — |
| `lisptex-pdffont-sfnt` | PASS | 6 s |
| `lisptex-pdfbackend` | PASS | 43 s |
| `lisptex-fontlib` | PASS | 34 s |
| `lisptex-harness` | PASS | 23 s |

### Engine unit and pinned suites (`lisptex-engine/tests`)

| Suite | Passed | Failed | Skipped | Time |
| --- | ---: | ---: | ---: | ---: |
| `in-process` | 57 | 0 | 0 | 0.7 s |
| `pinned-programs` (76 programs) | 152 | 0 | 0 | 11.2 s |
| `pinned-mktexpk` | 2 | 0 | 0 | 0.9 s |
| `pinned-texconfig-ini` | 46 | 0 | 0 | 6.1 s |
| `pinned-texconfig-formats` | 11 | 0 | 0 | 1.5 s |
| `otf-pinned-programs` (19 programs) | 19 | 0 | 0 | 61.3 s |
| `pinned-synctex-latex-and-cli` | 58 | 0 | 0 | 6.1 s |

### `VARIABLE-FONTS` generated family (200 programs)

Run with `LISPTEX_ENGINE_FAMILIES=VARIABLE-FONTS LISPTEX_ENGINE_TRIALS=40 LISPTEX_ENGINE_TIMEOUT=60`
across 5 shards (`LISPTEX_OTF_SHARD=0..4`):

```
shard 0: GATE VARIABLE-FONTS: programs=40 agreed=40 transient=0 diverged=0 timed-out=0 crashed=0 (548.2 s)
shard 1: GATE VARIABLE-FONTS: programs=40 agreed=40 transient=0 diverged=0 timed-out=0 crashed=0 (382.8 s)
shard 2: GATE VARIABLE-FONTS: programs=40 agreed=40 transient=0 diverged=0 timed-out=0 crashed=0 (461.0 s)
shard 3: GATE VARIABLE-FONTS: programs=40 agreed=40 transient=0 diverged=0 timed-out=0 crashed=0 (425.9 s)
shard 4: GATE VARIABLE-FONTS: programs=40 agreed=40 transient=0 diverged=0 timed-out=0 crashed=0 (429.3 s)
total:   programs=200 agreed=200 transient=0 diverged=0 timed-out=0 crashed=0
```

### Corpus (`scripts/test/corpus.sh`, level 3)

| Selection | Documents | Clean | Verdicts |
| --- | ---: | ---: | --- |
| `--self --tag=variable-fonts` | 5 | 5 | 5 `identical` |
| `--no-cache --tag=variable-fonts` | 5 | 5 | 5 `identical` |
| `--tag=plain` | 13 | 13 | 13 `identical` |
| `--tag=latex --shard=1/3` | 40 | 40 | 40 `identical` |
| `--tag=latex --shard=2/3` | 40 | 40 | 40 `identical` |
| `--tag=latex --shard=3/3` | 39 | 39 | 39 `identical` |
| **Plain + LaTeX total** | **132** | **132** | **132 `identical`** |

Individual variable-font corpus timings (all `identical` at level 3):

| Document | Format | Passes | Pages | Ref s | Subj s | Verdict |
| --- | --- | ---: | ---: | ---: | ---: | --- |
| `plain/variable-fonts.tex` | `luahbtex` | 1 | 1 | 4.1 | 4.7 | `identical` |
| `latex/variable-fonts-ttf.tex` | `lualatex` | 2 | 1 | 3.5 | 4.2 | `identical` |
| `latex/variable-fonts-axes.tex` | `lualatex` | 2 | 1 | 2.4 | 3.4 | `identical` |
| `latex/variable-fonts-cff2.tex` | `lualatex` | 2 | 1 | 2.3 | 2.9 | `identical` |
| `latex/variable-fonts-cjk.tex` | `lualatex` | 2 | 1 | 5.4 | 8.1 | `identical` |

## Known gaps

- **CFF2 TTC in Node/Base mode**: LuaTeX itself fails with `fatal error (ttf): loca table not found`
  on `SourceHanSans-VF.otf.ttc` in Node/Base mode (because `has_ttf_outlines` reads `"ttcf"` on the
  real path and `make_tt_subset` does not handle `"CFF2"`). `lisptex` matches this failure
  verbatim; HarfBuzz mode embeds all 5 subfonts cleanly.
- **`fontspec` `FontIndex=` on `.otf.ttc`**: `fontspec` emits a warning if `FontIndex=` is passed
  when `Extension=.otf.ttc` (it checks `extension == ".ttc"` literally). Multi-subfont TTC
  selection (`(0)`..`(4)`) is therefore covered through plain `luaotfload`
  (`plain/variable-fonts.tex`, `pdf-varfont-ttc-harf.tex`, and `VARIABLE-FONTS`), while
  `latex/variable-fonts-cjk.tex` tests `fontspec` with `Extension=.otf.ttc`.
- No changes were made to `flake.nix`, `flake.lock`, or `harness/` code.
