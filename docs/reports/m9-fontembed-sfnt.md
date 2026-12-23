# Module Report: `m9-fontembed-sfnt` (`lisptex-pdffont-sfnt`)

## What exists

- `lisptex-pdffont-sfnt.asd` — defines `lisptex-pdffont-sfnt` (depends on `lisptex-pdfobj`) and test system `lisptex-pdffont-sfnt/tests` (using `parachute` + `check-it`).
- `src/pdffont-sfnt/package.lisp` — package `lisptex.pdffont-sfnt`, condition hierarchy (`sfnt-error`, `sfnt-parse-error`, `cff-error`, `tounicode-error`), typed octet-vector/big-endian I/O and growable `octet-buf`.
- `src/pdffont-sfnt/sfnt.lisp` — SFNT/TTC container reader and writer matching LuaTeX's `sfnt.c`: signature detection (`0x00010000`, `true`, `OTTO`, `ttcf`), TTC offset directory reading, table directory parsing/selection, table checksums (`sfnt-calc-checksum`), `head.checkSumAdjustment` computation (`0xB1B0AFBA - sum`), `sfnt-serialize` (matching `sfnt_create_FontFile_stream`), and `sfnt-build-from-tables`.
- `src/pdffont-sfnt/tt-tables.lisp` — TrueType/OpenType table parsers and packers matching `tt_table.c` and `writettf.c`: `head`, `hhea`, `vhea`, `maxp` (v0.5 and v1.0), `OS/2` (versions 0–5), `post` (1.0/2.0/3.0 + italic angle + Mac glyph names), `PCLT`, `VORG`, `hmtx`/`vmtx`, `loca` (short and long), `name` (Mac Roman / Windows Unicode PS fontname), `cmap` format 4, and `ttf-funit` scaling.
- `src/pdffont-sfnt/tt-glyf.lisp` — TrueType glyph subsetting matching `tt_glyf.c`, `writetype2.c`, and `writettf.c`: transitive composite glyph dependency closure (with component GID remapping and `find-empty-slot`), `dw` estimation, `hhea.numberOfHMetrics` compaction, short/long `loca` selection (`< 0x20000`), 4-byte padded `glyf`, `OS/2` `StemV` calculation, CIDFontType2 `subset-truetype-cid` (with `:cff-in-ttc` detection and `/CIDSet` generation), and compact non-CID `subset-truetype-simple`.
- `src/pdffont-sfnt/cff.lisp` — CFF 1.0/CFF2 parser, Type 2 charstring interpreter/subroutine inliner, and CID-keyed subsetter matching `writecff.c` and `writetype0.c`: 391 standard strings, INDEX reader/packer, DICT unpacker/packer (including `ROS`-first ordering, 5-byte `29` offset encoding, `%1.14g` real packing, and LuaTeX's `FontMatrix` `[0]/[3] = 0.001` rule), charsets (formats 0/1/2), FDSelect (formats 0/3), FDArray/Private/Subrs reading, full Type 2 charstring execution (`callsubr`, `callgsubr`, `hintmask`/`cntrmask`, flex, arithmetic/logic/stack/transient ops), name-keyed -> CID-keyed `subset-cff`, CID-keyed `subset-cid-cff`, and SFNT/OTC wrapper `subset-cff-from-sfnt`.
- `src/pdffont-sfnt/tounicode.lisp` — ToUnicode CMap generator matching `tounicode.c`: `utf16be-hex` (BMP + UTF-16BE surrogate pairs), `parse-glyph-unicode` (dot stripping, `_` ligature splitting, `uniXXXX`, `uXXXX[X[X]]`), 16-bit `generate-cid-tounicode-cmap` (`bfrange` 256-entry low-byte boundary + 100-entry chunking + `bfchar` chunking), and 8-bit `generate-simple-tounicode-cmap`.
- `src/pdffont-sfnt/pdf-embed.lisp` — LuaTeX-compatible PDF font embedding (`writefont.c`, `utils.c`, `pdfglyph.c`): `divide-scaled`/`divide-scaled-n`, MD5 6-letter `make-cid-subset-tag` and `make-simple-subset-tag`, `preset-font-metrics`/`apply-sfnt-metrics`/`fix-font-metrics`, `/W` array builder (`build-cid-widths-array`), `/CIDSet` builder, `/FontDescriptor` builder, and end-to-end `embed-cid-sfnt-font` emitting `/W`, `/CIDSet`, `/FontFile2`/`/FontFile3`, `/FontDescriptor`, `/ToUnicode`, `/Type0`, and `/CIDFontType0`/`/CIDFontType2` objects via `lisptex.pdfobj:pdf-writer`.
- `tests/pdffont-sfnt/package.lisp`, `tests/pdffont-sfnt/generators.lisp`, `tests/pdffont-sfnt/properties.lisp` — structured `check-it` generators with shrinking and `parachute` suite covering SFNT directory round-trips, TrueType tables, TrueType composite subsetting round-trips, CFF INDEX/DICT/charset/FDSelect round-trips, Type 2 subroutine inlining, multi-FD CID CFF round-trip, ToUnicode CMap decoding round-trips, `qpdf --check`, and byte-for-byte `luatex` 1.22.0 oracle comparisons across 7 OpenType CFF fonts (Latin Modern Roman/Italic/Bold/Sans/Mono, Latin Modern Math, Philokalia), `mpchessfont.ttf`, and synthetic nested-composite TrueType fonts.

## Exported API (`lisptex.pdffont-sfnt`)

- Conditions & helpers: `sfnt-error`, `sfnt-parse-error`, `cff-error`, `tounicode-error`, `octet`, `octet-vector`, `make-octet-vector`, `read-file-octets`
- SFNT container: `+sfnt-truetype+`, `+sfnt-mac-true+`, `+sfnt-postscript+`, `+sfnt-ttc+`, `sfnt-table` (+ accessors), `sfnt-font` (+ accessors), `sfnt-open`, `ttc-count`, `ttc-read-offset`, `sfnt-read-table-directory`, `sfnt-find-table`, `sfnt-find-table-pos`, `sfnt-find-table-len`, `sfnt-table-bytes`, `sfnt-set-table`, `sfnt-require-table`, `sfnt-calc-checksum`, `sfnt-calc-head-checksum-adjustment`, `sfnt-serialize`, `sfnt-build-from-tables`
- TrueType tables: `tt-head` (`tt-read-head`, `tt-pack-head`), `tt-hhea` (`tt-read-hhea`, `tt-pack-hhea`), `tt-vhea` (`tt-read-vhea`, `tt-pack-vhea`), `tt-maxp` (`tt-read-maxp`, `tt-pack-maxp`), `tt-os2` (`tt-read-os2`), `tt-post` (`tt-read-post`), `tt-pclt` (`tt-read-pclt`), `tt-vorg` (`tt-read-vorg`), `tt-long-metric` (`tt-read-long-metrics`), `tt-read-loca`, `tt-get-name`, `tt-get-ps-fontname`, `tt-read-cmap-format4`, `ttf-funit`
- TrueType glyph subsetting: composite flag constants (`+arg-1-and-2-are-words+` .. `+use-my-metrics+`), `tt-glyph-desc`, `tt-glyphs`, `tt-build-init`, `tt-add-glyph`, `tt-find-glyph`, `tt-get-index`, `tt-build-tables`, `subset-truetype-cid`, `subset-truetype-simple`
- CFF & Type 2 charstrings: `+cff-stdstr+`, `cff-index` (`cff-new-index`, `cff-index-size`, `cff-pack-index`, `cff-read-index`, `cff-read-index-header`, `cff-index-entry-bytes`), `cff-dict` (`cff-new-dict`, `cff-dict-known`, `cff-dict-get`, `cff-dict-set`, `cff-dict-add`, `cff-dict-remove`, `cff-dict-unpack`, `cff-dict-pack`), `cff-charsets` (`cff-read-charsets`, `cff-pack-charsets`, `cff-charset-gid-to-sid`), `cff-fdselect` (`cff-read-fdselect`, `cff-pack-fdselect`, `cff-fdselect-lookup`), `cff-font` (`read-cff`, `cff-is-cidfont-p`, `cff-get-string`, `cff-get-sid`, `cff-add-string`, `cff-update-string`, `cff-read-fdarray`, `cff-read-private`, `cff-read-subrs`), `cs-copy-charstring`, `subset-cff`, `subset-cid-cff`, `subset-cff-from-sfnt`
- ToUnicode: `utf16be-hex`, `parse-glyph-unicode`, `generate-cid-tounicode-cmap`, `generate-simple-tounicode-cmap`
- PDF embedding: `divide-scaled`, `divide-scaled-n`, `make-cid-subset-tag`, `make-simple-subset-tag`, `font-descriptor-metrics` (`preset-font-metrics`, `apply-sfnt-metrics`, `fix-font-metrics`), `format-cid-charwidth`, `build-cid-widths-array`, `build-cidset-octets`, `build-font-descriptor-dict`, `cid-glyph-entry`, `cid-font-spec`, `embedded-cid-font`, `embed-cid-sfnt-font`

## Environment & Test Verification

Environment: repo `flake.nix` (`nix develop`, SBCL 2.6.8 with `parachute`, `check-it`, `cffi`, `qpdf` 12.4.2, TeX Live 2025 `luatex` 1.22.0).

Commands:
```bash
agent-job -- nix develop -c make test SYSTEMS="lisptex-pdffont-sfnt"
agent-job -- nix develop -c sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-pdffont-sfnt")'
```

Real output (`make test`):
```text
env JOBS=4 scripts/test/run-all.sh lisptex-pdffont-sfnt
=== summary ===
PASS      lisptex-pdffont-sfnt        5s
```

Real output (`asdf:test-system`, exit code 0, zero compiler warnings in `lisptex-pdffont-sfnt` and `lisptex-pdffont-sfnt/tests`):
```text
  0.020 ✔   LISPTEX.PDFFONT-SFNT.TESTS::SFNT-DIRECTORY-ROUND-TRIP
  0.016 ✔   LISPTEX.PDFFONT-SFNT.TESTS::TT-TABLES-ROUND-TRIP
  0.018 ✔   LISPTEX.PDFFONT-SFNT.TESTS::TRUETYPE-SUBSET-COMPOSITE-ROUND-TRIP
  0.008 ✔   LISPTEX.PDFFONT-SFNT.TESTS::CFF-INDEX-ROUND-TRIP
  0.015 ✔   LISPTEX.PDFFONT-SFNT.TESTS::CFF-DICT-ROUND-TRIP
  0.009 ✔   LISPTEX.PDFFONT-SFNT.TESTS::CFF-CHARSET-AND-FDSELECT-ROUND-TRIP
  0.085 ✔   LISPTEX.PDFFONT-SFNT.TESTS::TOUNICODE-CMAP-ROUND-TRIP
  3.236 ✔   LISPTEX.PDFFONT-SFNT.TESTS::LUATEX-ORACLE-CFF-BYTE-FOR-BYTE
  0.498 ✔   LISPTEX.PDFFONT-SFNT.TESTS::LUATEX-ORACLE-TTF-BYTE-FOR-BYTE
  0.066 ✔   LISPTEX.PDFFONT-SFNT.TESTS::EMBEDDED-PDF-QPDF-VALID
  0.258 ✔   LISPTEX.PDFFONT-SFNT.TESTS::LUATEX-ORACLE-BFRANGE-AND-FULL-EMBED
  0.004 ✔   LISPTEX.PDFFONT-SFNT.TESTS::CS-TYPE2-SUBR-INLINING
  0.050 ✔   LISPTEX.PDFFONT-SFNT.TESTS::CFF-CID-MULTI-FD-SUBSET-ROUND-TRIP
  0.009 ✔   LISPTEX.PDFFONT-SFNT.TESTS::TRUETYPE-SIMPLE-SUBSET-ROUND-TRIP
  0.023 ✔   LISPTEX.PDFFONT-SFNT.TESTS::TOUNICODE-HELPERS-AND-CHUNKING
  4.318 ✔ LISPTEX.PDFFONT-SFNT.TESTS::PDFFONT-SFNT-SUITE
;; Summary:
Passed:   514
Failed:     0
Skipped:    0
```

## Known Gaps

- TeX Live in the pinned nix environment ships Latin Modern (`lm`, `lm-math`), `Philokalia-Regular.otf`, and `mpchessfont.ttf`, not TeX Gyre; oracle tests exercise all 7 shipped OTF/TTF families plus synthetic nested-composite TrueType fonts directly against `luatex` 1.22.0.
- LuaTeX's `glyph_stream_provider_callback` (custom Lua-provided glyph outline streams for virtual/variable fonts) and CFF2 `vsindex`/`blend` variation operators are not implemented (LuaTeX itself rejects `vsindex`/`blend` in `writecff.c:2001-2017`).
- Non-CID legacy 8-bit `writettf.c` `.enc`-reencoded TrueType `cmap`/`OS/2`/`post`/`name` rewriting is simplified in `subset-truetype-simple` (the primary LuaTeX CIDFontType2 `writetype2.c` path is implemented and oracle-verified byte-for-byte).
- Vertical `/W2` / `/DW2` arrays for vertical CID writing mode are not emitted (matching LuaTeX's `writefont.c`, which emits only `/W` and `/Encoding /Identity-V`).
