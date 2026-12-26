# m10-packages: LaTeX package corpus, stress documents, and level-3 parity

Branch `w/m10-packages` (merged with `master` at `0d9884a`, including performance work, date/`--utc` fixes, and OpenType PDF output). All corpus documents are compared against TeX Live 2025 (`lualatex`, `lualatex-dev`, `dvilualatex`, `luatex`) at level 3 with `--accept=identical` (terminal, log, auxiliary files, and PDF/DVI octets after `/ID` verification and masking).

## Packages and Nix closure size

Commits `0238e85` and `3dcb79a` added 63 TeX Live package entries (`ps.*`) to `texliveOracle` in `flake.nix` (`flake.lock` unchanged), covering 26 widely used LaTeX packages plus their transitive dependencies:

- **26 target packages:** `biblatex` (with `biber`), `siunitx`, `enumitem`, `pgfplots`, `tcolorbox`, `cleveref`, `luacode`, `luamplib`, `piton`, `chemfig`, `algorithm2e`, `algorithmicx` (with `algorithms`), `todonotes`, `tabularray`, `circuitikz`, `csquotes`, `glossaries`, `imakeidx`, `standalone`, `wrapfig`, `titlesec`, `mhchem`, `tikz-cd`, `forest`, and `fandol` (CJK OpenType fonts).
- **Transitive/supporting entries in `flake.nix`:** `logreq`, `xstring`, `translations`, `environ`, `trimspaces`, `pdfcol`, `tikzfill`, `verbatimbox`, `listingsutf8`, `marginalia`, `transparent`, `simplekv`, `ifoddpage`, `relsize`, `ninecolors`, `varwidth`, `glossaries-english`, `mfirstuc`, `tracklang`, `datatool`, `xfor`, `fp`, `substr`, `supertabular`, `adjustbox`, `collectbox`, `currfile`, `filemod`, `gincltex`, `luatex85`, `preview`, `svn-prov`, `chemgreek`, `elocalloc`, `inlinedef`, `pgfopts`.

Measured with `nix path-info -S` against the exact pre-`0238e85` `texliveOracle` closure:

| Environment | Store path | Closure size |
|---|---|---|
| Before (`0238e85^`) | `/nix/store/hgxnkniyzj7kzfma2yimy9xzkxw758yq-texlive-2025-r78234-final-env` | 1,266,082,048 B (1207.43 MiB) |
| After `0238e85` | `/nix/store/as7d0q8q9apsq8nm9ygvxiw6fwqpmy6b-texlive-2025-r78234-final-env` | 1,391,232,704 B (1326.78 MiB) |
| Final (`3dcb79a` / `HEAD`) | `/nix/store/rs1dzgqj5s4zpn9z7bs7hcir4a14faw3-texlive-2025-r78234-final-env` | 1,391,326,336 B (1326.87 MiB) |
| **Total delta** | 184 added store paths (4 top-level env/texmf/fonts.conf replaced) | **+125,244,288 B (+119.44 MiB)** |

This confirms the earlier `+119.4 MiB` estimate. Breakdown of the `+119.44 MiB` increase:

- `biber` and its Perl/XML runtime dependencies (118 store paths, led by `DateTime-Locale` 19.03 MiB, `Encode-HanExtra` 11.51 MiB, `DateTime-TimeZone` 6.26 MiB, `Encode-JIS2K` 2.41 MiB, `libxml2` 1.46 MiB, `biber` 1.26 MiB): **54.30 MiB**
- `fandol-0.3-tex` (CJK OpenType fonts): **33.29 MiB**
- `circuitikz-1.8.5-tex`: **15.57 MiB**
- All remaining added TeX packages (`pgfplots` 3.37 MiB, `glossaries` 2.35 MiB, `mhchem` 2.21 MiB, `biblatex` 2.20 MiB, `datatool` 1.58 MiB, `tabularray`, `siunitx`, `tcolorbox`, `forest`, etc.): **16.28 MiB**

## Corpus documents added and strengthened

Commit `5d0299c` added 27 `.tex` documents (52 manifest entries: 27 PDF + 25 DVI; `luamplib` and `piton` are PDF-only). Commit `ee0f95d` strengthened `luamplib.tex`, `tcolorbox.tex`, `pgfplots.tex`, and `piton.tex`, and added a PDF-only `tikz-fadings.tex` stress document, bringing this milestone to 28 `.tex` documents (53 manifest entries) and `--tag=packages` to 83 manifest entries in total (out of 127 total non-`lvt` corpus entries: 115 `:latex` + 12 `:plain`).

### Stress documents (verified with `--self` and `--keep --accept=identical`)

- `harness/corpus/latex/luamplib.tex` (PDF, 2 pages): `double` and `decimal` number systems (`\mplibnumbersystem`), textual labels via `\mplibtextextlabel{enable}` and `btex ... etex` in both number systems, Lua `runscript` data plot, linear shading and multi-step stitched circular shading (`FunctionType 3`), transparency and multiply blend mode (`withtransparency`), rectangular/circular/star clipping (`start_clip`/`stop_clip`) and `evenodd` fills, tiling patterns (`mppattern` / `withmppattern`), isolated Form XObject groups (`mplibgroup` / `\usemplibgroup`), CMYK colors and transformed elliptical pens, OpenType glyph outlines (`mplibdrawglyph`, `mplibstrokeglyph`, `mplibfillandstrokeglyph` on `lmroman10-regular.otf`), and native MetaPost `infont` text objects (`\mplibtextextlabel{disable}` with `cmr10`, `cmbx10`, `cmtt10`).
- `harness/corpus/latex/tcolorbox.tex` (PDF and DVI, 3 pages): `skins`, `breakable`, `theorems`, `listings`, and `raster` libraries; `enhanced`, `bicolor`, `widget`, `tile`, `beamer`, and `freelance` skins; `drop shadow`, `drop fuzzy shadow`, `drop lifted shadow`, `drop small lifted shadow`, and `fuzzy halo`; attached boxed title, inline `\tcbox`, `watermark text`, shaded `interior style`, dashed `borderline`, custom TikZ `overlay`, side-by-side `tcblisting`, equal-height `tcbitemize` raster, and multi-page `breakable` box.
- `harness/corpus/latex/pgfplots.tex` (PDF and DVI, 2 pages): `lua backend=true`, external Lua-generated table (`lissajous.dat`), `fillbetween` (`soft clip` and `split` with alternating segments), classic TikZ `patterns` (`north east lines`, `north west lines`, `crosshatch dots`) and `patterns.meta` (`Lines`), grouped `ybar`, error bars, 3D `surf` with `colormap/viridis` + `colorbar`, 3D `surf` with `shader=interp` mesh shading, and `pgfplotstabletypeset` derived columns.
- `harness/corpus/latex/tikz-fadings.tex` (PDF, 1 page): `fadings`, `shadings`, `patterns`, `patterns.meta`, and `shadows` libraries; axial/angled/custom vertical/radial/ball shadings; functional shadings (`bilinear interpolation`, `color wheel`, `color wheel white center`, `Mandelbrot set`); built-in path fadings (`east`, `south`, `circle with fuzzy edge 20 percent`, `fuzzy ring 15 percent`), custom `\tikzfading`, `scope fading`, `\begin{tikzfadingfrompicture}` text mask over a shading; `drop shadow`, `circular drop shadow`, `transparency group`, and `blend group=multiply`.
- `harness/corpus/latex/piton.tex` (PDF, 2 pages): Lua/LPEG syntax highlighting across Python, C, OCaml, and SQL; inline `\piton`, `comment-latex=##`, `begin-escape`/`end-escape`, `detected-commands={textbf}`, `break-lines` + `indent-broken-lines`, TikZ `rounded-corners`, alternating `background-color` stripes, `width=min` + `auto-gobble`, `show-spaces`, `all-line-numbers`, and a multi-page `splittable` listing.

### Remaining 23 package documents

| Document | Format(s) | Coverage |
|---|---|---|
| `biblatex-bibtex.tex` | PDF, DVI | `biblatex` (`backend=bibtex`, `authoryear`), `csquotes`, fixed `.bbl` |
| `biblatex-biber.tex` | PDF, DVI | `biblatex` (`backend=biber`, `alphabetic`, `backref`, Unicode authors), `hyperref`, fixed `.bbl` |
| `siunitx.tex` | PDF, DVI | `\num`, `\qty`, `\unit`, uncertainty, `S` table alignment columns |
| `enumitem.tex` | PDF, DVI | custom labels/refs, `series`/`resume*`, inline `enumerate*`, `description`, custom list |
| `cleveref.tex` | PDF, DVI | `amsthm` theorems/lemmas, equations, figures/tables, `hyperref` + `\cref`/`\Cref` |
| `luacode.tex` | PDF, DVI | `luacode` and `luacode*` environments, verbatim escaping, Lua-generated table |
| `chemfig.tex` | PDF, DVI | organic ring/branch structures, reaction schemes, polymers |
| `algorithm2e.tex` | PDF, DVI | `ruled,vlined,linesnumbered` pseudocode algorithm |
| `algorithmicx.tex` | PDF, DVI | `algorithm` + `algpseudocode` merge sort |
| `todonotes.tex` | PDF, DVI | margin/inline todo notes and `\listoftodos` across 2 pages |
| `tabularray.tex` | PDF, DVI | `tblr` styled spans/colors and multi-page `longtblr` |
| `circuitikz.tex` | PDF, DVI | American circuit schematics with `siunitx` labels |
| `csquotes.tex` | PDF, DVI | `babel` English/German/French auto-styled inline and display quotes |
| `glossaries.tex` | PDF, DVI | acronyms + glossary entries sorted in TeX via `\makenoidxglossaries` / `\printnoidxglossary` |
| `imakeidx.tex` | PDF, DVI | two named indices (`concepts`, `names`) built inline via restricted `makeindex` (4 pages) |
| `standalone.tex` / `standalone-fig.tex` | PDF, DVI | standalone TikZ figure compiled alone and included with `subpreambles=true` |
| `wrapfig.tex` | PDF, DVI | right-wrapped `wrapfigure` and left-wrapped `wraptable` |
| `titlesec.tex` | PDF, DVI | framed `\titleformat` section headings and `titletoc` |
| `mhchem.tex` | PDF, DVI | chemical formulas, isotopes, and aligned reaction equilibria |
| `tikz-cd.tex` | PDF, DVI | pullback, naturality, and 3D cube commutative diagrams with `crossing over` |
| `forest.tex` | PDF, DVI | linguistics syntax tree and annotated expression tree |
| `cjk-fandol.tex` | PDF, DVI | Simplified Chinese + English via `babel` and Fandol OpenType fonts (harf shaping, CID subsetting) |

## Divergence found and fixed

### Empty Lua string attributes/resources in `tex.saveboxresource` (`61b3153`)

- **Symptom:** Adding `\begin{mppattern}` to `harness/corpus/latex/luamplib.tex` produced `same-structure` instead of `identical` in `main.pdf`. Inside object stream 3, the pattern's `/Resources` dictionary (object 2) differed by one space: LuaLaTeX emitted `<<  /ProcSet [ /PDF ] >>` while `lisptex` emitted `<< /ProcSet [ /PDF ] >>`.
- **Root cause in LuaTeX:** `luamplib.registerpattern` calls `tex.saveboxresource(boxid, attr, optres, true, 1)` with `optres = ""` (an empty Lua string, not `nil`). In `reference/luatex/lua/ltexlib.c:3244-3251` (`tex_save_box_resource`), any `LUA_TSTRING` argument (including `""`) is stored in `obj_xform_attr_str` / `obj_xform_resources_str`. When shipping out the form (`reference/luatex/pdf/pdfgen.c:1694` and `1983`), LuaTeX prints those fields via `lua_pdf_literal(pdf, ref, 1)` (`reference/luatex/lua/luanode.c:332-347`), which unconditionally executes `pdf_check_space(pdf); pdf_out_block(pdf, s, l); pdf_set_space(pdf);` even when `l == 0`. By contrast, TeX token-list attributes/resources (`\saveboxresource attr{...} resources{...}`) go through `pdf_print_toks` (`pdfgen.c:907`), which checks `if (len > 0)` and emits nothing for empty token lists. `lisptex` routed both through `add-tokens` (`add-data`), which skipped empty byte vectors.
- **Fix:** Added `add-literal-tokens` (`add-raw`) in `src/pdfbackend/backend.lisp`, separated `:attributes-string` and `:resources-string` on `form` in `src/pdfbackend/forms.lisp` and `src/pdfbackend/pages.lisp`, and updated `"saveboxresource"` in `src/texlib/pdf.lisp` to pass Lua string arguments via those slots.
- **Regression test:** Added `tests/engine/programs/pdf-saveboxresource-empty-strings.tex` covering immediate and deferred `tex.saveboxresource` with `""`/`nil` attributes and resources alongside `\immediate\saveboxresource attr{} resources{}`. Confirmed it diverged (`same-structure`) before `61b3153` and passes `identical` by octets after `61b3153`.

## Measured gate results

All builds and tests ran through the machine-wide slot (`flock`, `JOBS=1`, `TMPDIR=/home/taylor/.cache/lisptex-tmp`) on `ee0f95d` (`61b3153` engine binary).

### Determinism (`--self`) on stress documents

```
scripts/test/corpus.sh --self --jobs=1 luamplib tcolorbox pgfplots tikz-fadings piton
```

All 7 entries (`luamplib`, `tcolorbox` PDF+DVI, `pgfplots` PDF+DVI, `tikz-fadings`, `piton`): **7/7 `identical`**.

### Level-3 corpus gates (`--accept=identical`, PDF and DVI by octets)

- `scripts/test/corpus.sh --tag=plain --accept=identical --jobs=1`: **12/12 `identical`** (27 pages; ref 1.2 s, lisptex 1.5 s).
- `scripts/test/corpus.sh --tag=packages --shard=1/2` and `--shard=2/2` (`--accept=identical --jobs=1`): **83/83 `identical`** (42/42 + 41/41; 166 pages; ref 161.1 s, lisptex 265.3 s).
- `scripts/test/corpus.sh --tag=latex --shard=1/3`, `--shard=2/3`, and `--shard=3/3` (`--accept=identical --jobs=1`, isolated `LISPTEX_FORMAT_CACHE` on shard 3/3): **115/115 `identical`** (39/39 + 38/38 + 38/38; 234 pages; ref 211.5 s, lisptex 324.5 s).
- Total across the non-`lvt` corpus: **127/127 `identical`** (0 `same-structure`, 0 `same-pixels`, 0 `different`, 0 `broken`).

Note: on the initial `packages` shard 1/2 run, `cjk-fandol.tex (dvi)` showed a stale `~/.cache/lisptex-ref` entry from before `~/.texlive2025/texmf-var/luatex-cache/generic/names/luaotfload-names.luc.gz` was rebuilt (the cached `dvilualatex` run had the `texmfdist` symlink path while live `lisptex` read the resolved `fandol-0.3-tex` path from the updated names DB). Running `corpus.sh --refresh cjk-fandol` refreshed the cache and both PDF and DVI were `identical`. Also, during shard 3/3 of `--tag=latex`, concurrent builds pruned `~/.cache/lisptex-formats/` (`*kept-builds* = 3`); re-running shard 3/3 with `LISPTEX_FORMAT_CACHE` isolated passed 38/38 `identical`.

### Changed module suites

```
JOBS=1 VERBOSE=1 scripts/test/run-all.sh lisptex-pdfbackend lisptex-texlib
```

```
PASS      lisptex-pdfbackend         50s   (Passed: 672, Failed: 0, Skipped: 0)
PASS      lisptex-texlib             16s   (Passed:  25, Failed: 0, Skipped: 0)
```

### Engine families and pinned programs

```
JOBS=1 LISPTEX_ENGINE_TRIALS=20 LISPTEX_ENGINE_TIMEOUT=60 \
  LISPTEX_ENGINE_FAMILIES="pdf-forms,pdf-objects,pdf-document,pdf-compression,otf-base,otf-harf" \
  scripts/test/run-all.sh lisptex-engine
```

```
PASS      lisptex-engine            121s   (Passed: 304, Failed: 0, Skipped: 0)
PINNED-PROGRAMS: passed (including pdf-saveboxresource-empty-strings.tex)
OTF-PINNED-PROGRAMS: passed
GATE PDF-OBJECTS: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-FORMS: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-DOCUMENT: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-COMPRESSION: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-BASE: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-HARF: programs=20 agreed=20 transient=0 diverged=0 timed-out=0 crashed=0
```

## Gaps and limitations

- **External bibliography tools not executed:** `biblatex-bibtex.tex` and `biblatex-biber.tex` supply pre-generated `.bbl` files (`main.bbl`) in the manifest, just like `bibliography.tex`. Neither `bibtex` nor `biber` is invoked during corpus runs, even though `biber` is installed in `texliveOracle` and accounts for 54.30 MiB of the closure increase.
- **External glossary tools not executed:** `glossaries.tex` uses `\makenoidxglossaries` / `\printnoidxglossary` (pure TeX sorting); `makeglossaries` / `xindy` are not invoked. (`imakeidx.tex` does invoke `makeindex` inline under restricted shell escape.)
- **PDF-only documents:** `luamplib.tex`, `piton.tex`, and `tikz-fadings.tex` have PDF manifest entries only, not `dvilualatex` entries (`luamplib` and `piton` target PDF output, and `tikz-fadings` exercises PDF `/SMask` soft masks and transparency/blend groups).
- **Lua registry references for deferred `tex.saveboxresource`:** In LuaTeX (`ltexlib.c:3244-3251`), `tex.saveboxresource` holds `luaL_ref` slots for string `attr`/`resources` until the form is shipped out (`pdfgen.c:1695`, `1984`). `lisptex` now matches LuaTeX's exact PDF octet output for both empty and non-empty strings, but does not allocate/free Lua registry slots for deferred forms; a program inspecting raw `luaL_ref` numbers via `\showbox` between a deferred `tex.saveboxresource(..., "str", ...)` and shipout could see shifted reference numbers.
- **Shared host caches:** Corpus runs share `~/.texlive2025/texmf-var/luatex-cache/` (font names DB) and `~/.cache/lisptex-ref` (reference cache), and `~/.cache/lisptex-formats/` keeps only 3 build hashes. As observed with `cjk-fandol.tex (dvi)` and shard 3/3, rebuilding the font names DB invalidates cached DVI font-path outputs until `--refresh`, and concurrent builds can prune a running shard's formats unless `LISPTEX_FORMAT_CACHE` is isolated.
- **No `luatexja` / vertical CJK:** `cjk-fandol.tex` exercises horizontal Simplified Chinese through `babel` + Fandol OpenType fonts (`mode=harf`), not `luatexja` or vertical CJK typesetting.
