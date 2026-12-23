# Module Report: `m9-images` (`lisptex-pdfimage`)

## What exists

- `lisptex-pdfimage.asd` — defines `lisptex-pdfimage` (depends on `lisptex-pdfobj`) and test system `lisptex-pdfimage/tests` (`parachute` + `check-it`).
- `src/pdfimage/package.lisp` — package `lisptex.pdfimage`, condition hierarchy (`image-error`, `image-read-error`, `image-write-error`, `image-format-error`), and LuaTeX image/procset/suppression constants.
- `src/pdfimage/binary.lisp` — typed big/little-endian binary readers, `ext-xn-over-d`, `do-zround`, `bp-to-sp`/`sp-to-bp`, and PDF `attr` dictionary-fragment parsing.
- `src/pdfimage/image.lisp` — `image-context` (PDF backend settings and per-context caches), `image-dict` and `image` structures matching LuaTeX's `image.h` and `lua/limglib.c` (`width`/`height`/`depth`, `bbox`, `transform`, `colorspace`, `page`, `pagebox`, `attr`, `objnum`, `index`, `xsize`/`ysize`, `xorig`/`yorig`, `xres`/`yres`, `rotation`, `orientation`, `colordepth`, `procset`, `state`, `keepopen`, `nolength`, `notype`, `nobbox`, `stream`), read-only enforcement after scan, `tex-scale`, `scale-image`, `compute-image-placement` (matching `pdf/pdfimage.c:place_img`), and magic-header / file-extension detection (`detect-image-type`).
- `src/pdfimage/png.lisp` — pure-Lisp PNG parser and PDF XObject writer (matching `writepng.c` + libpng 1.6 via `lisptex.pdfobj:zlib-decompress`):
  - Exact LuaTeX direct-copy fast path (`png-can-direct-copy-p` + contiguous `IDAT` pass-through with `/Filter /FlateDecode` and `/DecodeParms << /Colors ... /Columns ... /BitsPerComponent ... /Predictor 10 >>`).
  - Full re-encode path: scanline unfiltering (filters 0..4), Adam7 de-interlacing, all color types (0 Gray, 2 RGB, 3 Palette, 4 Gray+Alpha, 6 RGB+Alpha) and bit depths (1/2/4/8/16), `pHYs` resolution, `tRNS` expansion to alpha (Gray, RGB, Palette), PDF < 1.4 alpha stripping, 16-bit to 8-bit stripping (`imagehicolor = 0` or PDF < 1.5), gamma correction (`imageapplygamma`, `gamma`, `imagegamma`, `gAMA`), `/Indexed` palette lookup stream emission, and alpha splitting to `/SMask` (including 16-bit main image + 8-bit MSB SMask when `imagehicolor = 1`).
- `src/pdfimage/jpeg.lisp` — JPEG marker scanner and `/DCTDecode` XObject writer (matching `writejpg.c` plus Adobe APP14 marker parsing): `SOF0`/`SOF1`/`SOF2` (rejects `SOF2` on PDF <= 1.2 and unsupported lossless/differential/arithmetic `SOF`s), `APP0` JFIF density (dpi & dpcm), `APP1` EXIF TIFF/IFD parser (big/little-endian, orientation tag 274, rational tags 282/283/296, MS meter tags `0x5110`..`0x5112`), `APP14` Adobe marker (`adobe-marker-p`, `adobe-color-transform`), resolution symmetry fixup, and CMYK `/Decode [1 0 1 0 1 0 1 0]` array.
- `src/pdfimage/jp2.lisp` — JPEG 2000 box scanner (`jP  `, `ftyp`, `jp2h`, `ihdr`, `res`/`resc`/`resd`, `jp2c`, 64-bit extended `LBox = 1`) and `/JPXDecode` XObject writer (matching `writejp2.c`).
- `src/pdfimage/jbig2.lisp` — JBIG2 parser and writer (matching `writejbig2.c`): sequential and random-access file organizations, multi-page files, page striping (`EndOfStripe`), page association rewriting (`segpage > 0` -> `1`), transitive `page0` global segment dependency marking (omitting unreferenced globals), and deferred shared `JBIG2Globals` stream flushing (`flush-jbig2-page0-objects`).
- `src/pdfimage/epdf.lisp` — PDF page and object inclusion using `lisptex.pdfobj` parser/writer (matching `pdftoepdf.c` + `write_pdfstream`): page tree traversal with inherited `/MediaBox`/`/CropBox`/`/Resources`/`/Rotate`, all 5 pageboxes (`:media`, `:crop`, `:bleed`, `:trim`, `:art`) with fallback chain, PDF version checking (`errorlevel`), single and array `/Contents` (space-concatenated), per-(document, writer) object-number mapping table deduplicating shared indirect objects across pages, BFS transitive object-graph copying with cycle safety, `write-epdf-object`, in-memory PDFs (`register-pdf-memstream`), and raw Form XObjects (`write-pdfstream`).
- `src/pdfimage/dispatch.lisp` — high-level lifecycle (`read-image-info`, `scan-image`, `prepare-image`, `write-image`, `write-image-object`, `flush-image`, `flush-pending-images`).
- `tests/pdfimage/package.lisp`, `tests/pdfimage/generators.lisp`, `tests/pdfimage/properties.lisp` — structured `check-it` tree generators with shrinking (`png-spec-gen`, `jpeg-spec-gen`, `jp2-spec-gen`, `jbig2-spec-gen`, `epdf-spec-gen`) and `parachute` suite with `qpdf --check` validation and real `luatex` 1.22.0 oracle comparisons via `\saveimageresource` + `\useimageresource`.

## Exported API (`lisptex.pdfimage`)

- Conditions: `image-error`, `image-error-message`, `image-read-error`, `image-write-error`, `image-format-error`
- Constants & arithmetic: `+null-flag+`, `+one-hundred-inch+`, `+one-hundred-bp+`, `+procset-image-b+`, `+procset-image-c+`, `+procset-image-i+`, `+suppress-ptex-filename+`, `+suppress-ptex-pagenumber+`, `+suppress-ptex-infodict+`, `ext-xn-over-d`, `do-zround`, `bp-to-sp`, `sp-to-bp`
- Context: `image-context`, `image-context-p`, `make-image-context` and slot accessors (`image-context-gamma`, `image-context-image-gamma`, `image-context-image-apply-gamma`, `image-context-image-hicolor`, `image-context-image-resolution`, `image-context-image-add-filename`, `image-context-suppress-optional-info`, `image-context-recompress`, `image-context-ptex-prefix`, `image-context-pdf-major-version`, `image-context-pdf-minor-version`, `image-context-inclusion-error-level`, `image-context-ignore-unknown-images`, `image-context-pagebox`, `image-context-find-file-hook`, `image-context-ximage-count`)
- Image & dictionary state: `scaled-whd`, `make-scaled-whd`, `scaled-whd-wd`, `scaled-whd-ht`, `scaled-whd-dp`, `running-dimension-p`, `image-dict`, `image-dict-p`, `new-image-dict`, all `image-dict-*` accessors, `image`, `image-p`, `new-image`, `copy-image`, `image-width`, `image-height`, `image-depth`, `image-transform`, `image-dict-of`, `image-effective-xsize`, `image-effective-ysize`, `image-effective-bbox`, `image-set-field`, `image-get-field`, `image-valid-types`, `image-valid-boxes`, `image-valid-fields`
- Scaling & placement: `tex-scale`, `scale-image`, `compute-image-placement`
- Lifecycle: `detect-image-type-by-header`, `detect-image-type-by-extension`, `detect-image-type`, `read-image-info`, `scan-image`, `prepare-image`, `write-image`, `write-image-object`, `flush-image`, `flush-pending-images`, `register-pdf-memstream`
- Format APIs: `png-info`, `png-info-p`, `png-info-*`, `png-can-direct-copy-p`, `read-png-info`, `write-png`, `jpeg-info`, `jpeg-info-p`, `jpeg-info-*`, `read-jpg-info`, `write-jpg`, `jp2-info`, `jp2-info-p`, `jp2-info-length`, `read-jp2-info`, `write-jp2`, `jbig2-file-info`, `jbig2-file-info-p`, `jbig2-file-info-sequential-p`, `jbig2-file-info-num-pages`, `read-jbig2-info`, `write-jbig2`, `flush-jbig2-page0-objects`, `epdf-document`, `epdf-document-p`, `read-pdf-info`, `write-epdf`, `write-epdf-object`, `write-pdfstream`, `flush-pdf-info`, `epdf-free`

## Environment & Test Verification

Environment: repo `flake.nix` (`nix develop`, SBCL 2.6.8 with `cffi`, `parachute`, `check-it`, `zlib` 1.3.2, `qpdf` 12.4.2, LuaTeX 1.22.0 / TeX Live 2025).

Commands:
```bash
agent-job -- nix develop -c make test SYSTEMS="lisptex-pdfimage"
agent-job -- nix develop -c sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-pdfimage")'
```

Real output summary (exit code 0, zero compilation warnings/notes in `lisptex-pdfimage` and `lisptex-pdfimage/tests`):
```text
env JOBS=4 scripts/test/run-all.sh lisptex-pdfimage
=== summary ===
PASS      lisptex-pdfimage            8s
```
```text
  0.033 ✔   LISPTEX.PDFIMAGE.TESTS::SCALING-AND-IMG-STATE       (150 check-it trials + img state/placement checks)
  0.398 ✔   LISPTEX.PDFIMAGE.TESTS::PNG-ROUND-TRIP-PROPERTY     (60 check-it trials + 15 qpdf checks)
  3.281 ✔   LISPTEX.PDFIMAGE.TESTS::PNG-LUATEX-ORACLE           (29 PNG cases vs reference luatex)
  0.774 ✔   LISPTEX.PDFIMAGE.TESTS::JPEG-PROPERTY-AND-ORACLE    (80 check-it trials + 6 luatex oracle cases + error/colorspace checks)
  0.157 ✔   LISPTEX.PDFIMAGE.TESTS::JP2-PROPERTY-AND-ORACLE     (40 check-it trials + luatex oracle)
  0.338 ✔   LISPTEX.PDFIMAGE.TESTS::JBIG2-PROPERTY-AND-ORACLE   (40 check-it trials + 2 luatex oracle cases + qpdf checks)
  0.690 ✔   LISPTEX.PDFIMAGE.TESTS::EPDF-INCLUSION-AND-ORACLE   (25 check-it trials + 2 luatex oracle cases + cyclic/memstream/pdfstream/write-image-object/qpdf)
  5.675 ✔ LISPTEX.PDFIMAGE.TESTS::PDFIMAGE-SUITE

;; Summary:
Passed:   133
Failed:     0
Skipped:    0
```

## Known Gaps & Reference Notes

- Encrypted input PDFs (`userpassword`/`ownerpassword`) are not decrypted (`lisptex-pdfobj` does not implement PDF encryption handlers).
- Recompression of copied streams inside included PDFs (`recompress = 1` or `compress-level = 0`) currently recompresses `/FlateDecode` streams (matching `lisptex-pdfobj:decode-pdf-stream`); other PDF filters (`/ASCIIHexDecode`, `/ASCII85Decode`, `/LZWDecode`, `/RunLengthDecode`) are copied verbatim with their original `/Filter`.
- LuaTeX 1.22.0 upstream quirks observed during oracle testing:
  - `writeimg.c:738` emits duplicate key `/PTEX.InfoDict` instead of `/PTEX.FileName` when `imageaddfilename = 1` and `ptex_prefix = 0`; `lisptex-pdfimage` emits `/PTEX.FileName` (or `/PTEX_FileName` when `ptex-prefix` is true) to produce valid non-duplicate PDF dictionaries.
  - `writejbig2.c:580` (`checkseghdr`) does not seek to `sip->hdrstart` or save/restore `fip->file` when recursively marking chained `page0 -> page0` segment references, corrupting the enclosing segment header's length field in LuaTeX 1.22.0. `lisptex-pdfimage` resolves transitive `page0` dependencies in memory without corrupting segment headers; direct `page -> page0` globals match LuaTeX byte-for-byte.
  - `writepng.c:232` allocates non-zeroed row buffers (`xtalloc`), leaving uninitialized bits in ignored trailing padding bits of non-byte-aligned sub-8-bit rows; `lisptex-pdfimage` zeroes unused trailing bits per ISO 32000-1 8.9.3.
- Dimension-string parsing (e.g., `"10pt"` passed to `img.width`/`img.bbox` from Lua) and Lua userdata bindings belong in the Lua bridge / `limglib` layer (`lisptex.pdfimage` operates on integer scaled points and Lisp structures).
