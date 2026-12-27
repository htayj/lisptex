# Plan: LuaLaTeX-parity TeX engine in Common Lisp (lisptex)

## Goal
- Complete parity with LuaLaTeX: any document that compiles with `lualatex` from TeX Live compiles with lisptex and produces the same pages.
- Common Lisp on SBCL; repo is empty, so greenfield.
- LaTeX itself is not rewritten: the unmodified LaTeX kernel, `ltluatex`, `luaotfload`, `fontspec` and packages run on the new engine.

## Consequences of the parity target
- The reference is LuaTeX, not Knuth's TeX82. The source of truth is the LuaTeX C sources and manual; TRIP is not a gate.
- Embedded Lua is mandatory, with LuaTeX's libraries reproduced exactly.
- Byte-identical PDF is not a target (object numbering, timestamps, subsetting order).

## Parity definition (needs your sign-off)
- Level 1: identical log, `\showlists`/`\showbox` output and `.aux` files.
- Level 2: identical shipped-out node lists (every glyph, glue, kern and position in scaled points), compared via a node dumper run in both engines.
- Level 3: PDF pages rasterize pixel-identical, and structure (links, outlines, metadata, embedded fonts) matches.

## Open decisions (my recommendation first)
- Lua runtime: bind the real Lua 5.3 C library through CFFI and implement LuaTeX's libraries in Lisp behind it, not a Lua interpreter written in Lisp.
- `mplib`, `fontloader`, `zlib`, `lpeg`: bind the C libraries rather than port them.
- Pin one TeX Live release as the oracle (nix dev shell) so parity is measured against a fixed target.

## Property-based testing
- `check-it` for generators and shrinking on a `parachute` runner; custom structured generators so failing TeX programs shrink to a few tokens.
- Oracle properties: random input through both engines under `agent-job`, assert equality at the level the milestone has reached.
- Model-free properties: scaled arithmetic rounding and overflow, group save and restore, `\detokenize`/`\scantokens` round-trip, hpack glue set reproduces the requested width, line breaks are demerit-optimal against brute force on short paragraphs, DVI and PDF writers round-trip through a parser, format dump then load preserves engine state.
- Every divergence found is kept as a pinned, shrunk regression example.

## Roadmap
Sizes are relative (S, M, L, XL), not calendar promises; each milestone ends at an exit gate that is a measured number, not a judgment call.

```
M0 -> M1 -> M2 -> M3 -+-> M4 -> M5 -> M6 -+-> M8 -> M9 -> M10
                      |                   |
                      +-> M7 (Lua libs) --+
```

### M0 Harness (S)
- ASDF system, nix shell with pinned TeX Live, `agent-job` test wrappers.
- Differential runner: same input to `luatex` and lisptex, diff at level 1.
- Node dumper Lua script for the reference side, to be reused at level 2.
- Gate: harness reports a clean diff of `luatex` against itself and a red diff against a stub engine.

### M1 Macro processor (L)
- Scaled arithmetic, eqtb and save stack, hash, UTF-8 input, catcode tables, tokenizer.
- Macros, conditionals, registers, assignments, `\csname`, `\the`, expression primitives, `\scantokens`, `\write`/`\read`, error recovery and interaction modes.
- Generators: byte streams with random catcode tables, macro definitions with call sites, expression trees.
- Gate: expansion-only programs (output via `\message`, `\showthe`, `\write`) match at level 1 across a fixed generator budget with zero open counterexamples.

### M2 Lua bridge (M)
- Embedded Lua, `\directlua`, `\luaescapestring`, `tex`, `token`, `lua`, `status`, `texio`, `kpse`, callback registry.
- Generators: random Lua scripts reading and writing registers, tokens and catcode tables.
- Gate: Lua-driven expansion programs match at level 1; file lookup agrees with `kpsewhich` on the whole TeX Live tree.

### M3 Boxes and paragraphs (XL)
- Node types with attributes, `node` library, hpack and vpack, TFM and virtual fonts, `font` library and Lua-defined fonts.
- LuaTeX's paragraph pipeline: hyphenation, ligaturing, kerning, line breaking, with every callback hook.
- Generators: paragraphs with random glue, penalties, discretionaries, `\parshape`, and callback-mutated node lists.
- Gate: `\showbox` of generated paragraphs matches at level 1; demerit-optimality property holds.

### M4 Pages (L)
- Page builder, insertions, marks, output routine, `\vsplit`, `\shipout`, `\latelua`, whatsits; DVI writer.
- Gate: level 2 parity on generated multi-page vertical material, plus DVI round-trip property.

### M5 Alignments and math (L)
- `\halign`, `\valign`; math lists, styles, mlist-to-hlist, traditional and OpenType math parameters.
- Gate: level 2 parity on generated alignments and math lists; plain-format parity on a plain TeX corpus (The TeXbook source, `story.tex`, `gentle.tex`).

### M6 LaTeX format (M)
- Format dump and load, `lualatex.ini` built from the unmodified kernel, `ltluatex` allocation and callbacks.
- Gate: format builds; documents restricted to TFM fonts (`article`, `amsmath`, `tabularx`, `hyperref` in DVI mode) reach level 2; kernel `l3build` suite pass rate recorded as the baseline number.

### M7 Remaining Lua libraries (L, parallel with M4-M6)
- `lpeg`, `unicode`, `utf8`, `zlib`, `lfs`, `md5`, `sha2`, `fontloader`, `img`, `pdfe`, `mplib`, `socket` stubs as LuaTeX ships them.
- Gate: each library passes generated call sequences against the reference; `luaotfload` loads and builds its font name database.

### M8 OpenType text (L)
- `luaotfload` end to end: font loading, feature application in node mode, `fontspec`, `unicode-math`; HarfBuzz binding for `harf` mode.
- Gate: level 2 parity on generated paragraphs over a font matrix (Latin Modern, a CJK font, an Arabic font, a color emoji font).

### M9 PDF backend (XL)
- Page streams, font embedding and subsetting (Type1, TrueType, CFF), images, annotations, outlines, `\pdfextension` and `\pdfvariable` families, `pdf` library.
- Gate: level 3 parity on the M5 and M6 corpora; writer round-trip property; output validates with `qpdf --check`.

### M10 Ecosystem parity (open-ended)
- Corpus-driven: full `l3build` suites for the kernel and required packages, TikZ and beamer documents, an arXiv sample.
- Published pass rates: `docs/reports/m10-lvt.md`, `m10-packages.md`, `m10-arxiv.md`.
- M10 ends when the gates of M10a and M10b are both met.

#### M10a Missing coverage (M)
Before the performance work, so that it is checked against these features too.
- **Variable fonts:** weight, width and named instances through `fontspec`, in node and HarfBuzz mode, with the embedded font in the PDF.
- **Vertical text:** `luatexja` with vertical Japanese classes, vertical Chinese, ruby, mixed horizontal and vertical boxes.
- **Bibliographies:** whole runs of engine, `biber` or `bibtex`, and engine again; `.bcf`, `.aux` and `.bbl` are compared as well as the PDF.
- Generated tests for fonts and vertical boxes; missing fonts and packages are added to the pinned environment.
- Gate: all new documents are clean, and every divergence found is fixed and pinned.

#### M10b Performance (XL)
Target: at least 5% less wall time and at least 5% less peak memory than LuaLaTeX, with unchanged output and features. Needs a quiet machine; starts only when the user says so.
- **Benchmark:** the 16 documents of `docs/reports/x-perf.md`, the slowest corpus documents, about 10 arXiv papers that compile, and the documents of M10a. Both engines run in turn; wall time, CPU time, instructions and peak memory are recorded. The noise is measured first, by comparing a build with itself. Some documents are kept from the workers.
- **Memory feasibility:** peak of an empty SBCL program, of lisptex at start-up, after the format load and after a document; why the program file is large and varies in size. If SBCL's minimum leaves no room for the target, the user decides before work goes on.
- **Hill climb:** one worker profiles, makes one change, checks, measures, and keeps or reverts it; every attempt is logged. A second worker on a different model reviews each accepted batch.
- **Rules:** every kept change passes lint, the nearest suites, the pinned programs and a sample of documents; every batch passes the full check before master. No divergence is accepted for speed or hidden in the comparison. No removed feature, lowered safety setting or raw memory write without the user's approval.
- Gate: geometric mean of the ratios to LuaLaTeX at most 0.95 for wall time and, separately, for peak memory; no document above 1.10 on either; the hidden documents meet the same mean; the full check is clean.
- Ten rounds in a row without a gain end the climb with a report.

### Bonus, after M10: MetaPost and METAFONT in Common Lisp

Not needed for parity: `mplib` is LuaTeX's C library, linked, and METAFONT is not part of LuaTeX.
The aim is Lisp libraries that can be used and taken apart outside TeX, in private repositories of
their own: `cl-metapost` and `cl-metafont`, created when their work starts, after the gate of M10b.

- **B1 MetaPost (XL).** Number systems (scaled, double, decimal), the path solver, pens and
  envelopes, pictures, the language, PostScript and figure output, each usable alone. Oracle: the
  linked C `mplib` and `mpost`. lisptex's `mplib` Lua library can then sit on the port.
- **B2 METAFONT (XL).** After B1, with which it shares numbers, paths and the equation solver.
  Adds edge structures and the rasterizer, GF and TFM output, and GF to PK. Oracle: `mf` of the
  pinned TeX Live, GF, TFM and log compared by octets.

## Risks
- Size: LuaTeX is roughly 150k lines of C plus bundled libraries; M3 and M9 are each comparable to the whole of TeX82.
- Parity with undocumented behaviour means reading C; error recovery paths are the worst case.
- M6 is the first point where real LaTeX runs, and it sits behind five milestones; nothing user-visible exists before then except generator pass rates.
- Differential runs are slow; small budgets locally, large budgets as background jobs.

## First concrete step once approved
- M0 complete, then M1 starting with scaled arithmetic and grouping properties written before the code.
