# Module Report: `m9-pdfobj` (`lisptex-pdfobj`)

## What exists

- `lisptex-pdfobj.asd` — defines `lisptex-pdfobj` and test system `lisptex-pdfobj/tests` (using `parachute` + `check-it`).
- `src/pdfobj/package.lisp` — package `lisptex.pdfobj` and condition hierarchy (`pdf-error`, `pdf-parse-error`, `pdf-write-error`, `pdf-zlib-error`).
- `src/pdfobj/buffer.lisp` — typed growable octet buffer (`byte-buffer`) for exact byte-offset tracking and serialization.
- `src/pdfobj/zlib.lisp` — CFFI bindings to `libz` (`compress2`/`compressBound` for levels 0..9, streaming `inflateInit_`/`inflate`/`inflateEnd` for arbitrary-size decompression).
- `src/pdfobj/md5.lisp` — typed RFC 1321 MD5 implementation for trailer `/ID` generation.
- `src/pdfobj/numbers.lisp` — LuaTeX-compatible real number formatting (`format-pdf-real-scaled` matching `pdf_print_real(m, d)` and `format-pdf-real` matching fixed-point `decimaldigits` formatting: no scientific notation, no `-0`, leading `0` for `|x| < 1`, trailing fractional zeros and bare `.` stripped, half-away-from-zero rounding).
- `src/pdfobj/objects.lisp` — PDF object model (`pdf-null`, `pdf-bool`, `pdf-int`, `pdf-real`, `pdf-name`, `pdf-string` literal/hex, `pdf-array`, `pdf-dict`, `pdf-stream`, `pdf-ref`) and structural equality (`pdf-equal`).
- `src/pdfobj/writer.lisp` — object serializer (name `#XX` escaping, literal string escapes/octals, hex strings), incremental object allocation matching LuaTeX (`pdf-new-objnum`, `pdf-reserve-objnum`, `pdf-begin-obj`, `pdf-write-obj-value`, `pdf-write-raw-bytes`, `pdf-end-obj`), stream compression (`compress-level` 0..9), object streams (`/Type /ObjStm`) + cross-reference streams (`/Type /XRef`) when `obj-compress-level > 0` or classic 20-byte `xref` tables + `trailer` when `obj-compress-level = 0`, linked free-object lists for reserved-but-unwritten objects, and `/ID`.
- `src/pdfobj/parser.lisp` — tolerant PDF object and document parser supporting comments, balanced parens/octals/continuations/CRLF normalization in literal strings, odd-length/whitespace hex strings, `#XX` name unescaping, `N G R` lookahead, indirect `/Length` resolution, `/FlateDecode` with PNG (10..15) and TIFF (2) predictors, classic `xref` tables, `/Type /XRef` streams, `/ObjStm` caching, `/Prev` and `/XRefStm` chains, leading/trailing file junk, and full-file object-scanning recovery when `startxref`/xref is missing or corrupted.
- `tests/pdfobj/package.lisp`, `tests/pdfobj/generators.lisp`, `tests/pdfobj/properties.lisp` — structured `check-it` tree generators with shrinking and `parachute` test suite covering zlib, MD5, LuaTeX real formatting, standalone object round-trip, full PDF graph round-trip, `qpdf --check` validation, `qpdf`-reencoded PNG-predicted XRef parsing, incremental allocation, `/Prev` chains, tolerant recovery, and real `luatex` oracle PDFs.

## Exported API (`lisptex.pdfobj`)

- Conditions: `pdf-error`, `pdf-parse-error`, `pdf-write-error`, `pdf-zlib-error`
- Zlib & MD5: `zlib-version`, `zlib-compress`, `zlib-decompress`, `md5-octets`, `md5-string`, `octets-to-hex`
- Numbers: `format-pdf-real-scaled`, `format-pdf-real`
- Objects: `pdf-object`, `pdf-object-p`, `pdf-null`, `+pdf-null+`, `pdf-null-p`, `pdf-bool`, `+pdf-true+`, `+pdf-false+`, `pdf-bool-p`, `pdf-bool-value`, `pdf-int`, `pdf-int-p`, `pdf-int-value`, `pdf-real`, `pdf-real-p`, `pdf-real-value`, `pdf-real-digits`, `pdf-name`, `pdf-name-p`, `pdf-name-value`, `pdf-name-bytes`, `pdf-string`, `pdf-string-p`, `pdf-string-bytes`, `pdf-string-hex-p`, `pdf-string-text`, `pdf-array`, `pdf-array-p`, `pdf-array-elements`, `make-pdf-array`, `pdf-dict`, `pdf-dict-p`, `pdf-dict-entries`, `make-pdf-dict`, `pdf-dict-get`, `pdf-dict-set`, `pdf-dict-remove`, `pdf-dict-keys`, `pdf-dict-count`, `pdf-stream`, `pdf-stream-p`, `pdf-stream-dict`, `pdf-stream-data`, `pdf-stream-compress`, `pdf-ref`, `pdf-ref-p`, `pdf-ref-num`, `pdf-ref-gen`, `pdf-equal`
- Writer: `write-pdf-object-to-octets`, `write-pdf-object-to-string`, `pdf-writer`, `make-pdf-writer`, `pdf-writer-major-version`, `pdf-writer-minor-version`, `pdf-writer-compress-level`, `pdf-writer-obj-compress-level`, `pdf-writer-decimal-digits`, `pdf-writer-id`, `pdf-new-objnum`, `pdf-reserve-objnum`, `pdf-begin-obj`, `pdf-write-obj-value`, `pdf-write-raw-bytes`, `pdf-end-obj`, `pdf-write-indirect-object`, `pdf-write-stream-object`, `pdf-flush-objstm`, `pdf-set-root`, `pdf-set-info`, `pdf-set-trailer-entry`, `pdf-finish`, `pdf-write-to-file`
- Parser: `parse-pdf-object`, `xref-entry`, `xref-entry-type`, `xref-entry-offset`, `xref-entry-gen`, `xref-entry-objstm`, `xref-entry-index`, `parsed-pdf`, `parsed-pdf-p`, `parsed-pdf-major-version`, `parsed-pdf-minor-version`, `parsed-pdf-trailer`, `parsed-pdf-xref`, `parsed-pdf-id`, `parsed-pdf-recovered-p`, `parse-pdf`, `parse-pdf-file`, `parsed-pdf-object-numbers`, `parsed-pdf-get-object`, `parsed-pdf-resolve`, `decode-pdf-stream`

## Environment & Test Verification

Environment: repo `flake.nix` (`nix develop`, SBCL 2.6.8 with `cffi`, `parachute`, `check-it`, `zlib` 1.3.2, `qpdf` 12.4.2, TeX Live `luatex`).

Command:
```bash
agent-job -- nix develop -c sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-pdfobj")'
```

Real output summary (exit code 0, zero compilation warnings in `lisptex-pdfobj` and `lisptex-pdfobj/tests`):
```text
  0.016 ✔   LISPTEX.PDFOBJ.TESTS::ZLIB-ROUND-TRIP          (100 check-it trials + 50KB payload + error check)
  0.004 ✔   LISPTEX.PDFOBJ.TESTS::MD5-VECTORS
  0.020 ✔   LISPTEX.PDFOBJ.TESTS::LUATEX-REAL-FORMATTING   (200 check-it trials + scaled/float vectors)
  0.347 ✔   LISPTEX.PDFOBJ.TESTS::OBJECT-ROUND-TRIP-PROPERTY (200 check-it trials on recursive trees)
  0.002 ✔   LISPTEX.PDFOBJ.TESTS::OBJECT-EDGE-CASES
  0.195 ✔   LISPTEX.PDFOBJ.TESTS::DOCUMENT-ROUND-TRIP-PROPERTY (120 check-it trials across compress 0..9 & objcompress 0..3)
  0.840 ✔   LISPTEX.PDFOBJ.TESTS::QPDF-VALIDATION-PROPERTY (40 check-it trials validated under qpdf --check)
  0.027 ✔   LISPTEX.PDFOBJ.TESTS::QPDF-PREDICTED-XREF-ROUND-TRIP (qpdf --object-streams=generate -> parse-pdf)
  0.033 ✔   LISPTEX.PDFOBJ.TESTS::INCREMENTAL-ALLOCATION
  0.031 ✔   LISPTEX.PDFOBJ.TESTS::TOLERANT-PARSER-CASES
  0.037 ✔   LISPTEX.PDFOBJ.TESTS::STREAM-AND-WRITER-EDGE-CASES
  0.005 ✔   LISPTEX.PDFOBJ.TESTS::PREV-CHAIN-INCREMENTAL-UPDATE
  0.212 ✔   LISPTEX.PDFOBJ.TESTS::LUATEX-ORACLE-PDF-PARSING (classic xref + ObjStm/XRef stream real LuaTeX PDFs)
  1.652 ✔ LISPTEX.PDFOBJ.TESTS::PDFOBJ-SUITE

;; Summary:
Passed:    99
Failed:     0
Skipped:    0
```

## Known Gaps

- Stream decoding in `decode-pdf-stream` currently implements `/FlateDecode` (including PNG predictors 10..15 and TIFF predictor 2); other PDF stream filters (`/ASCIIHexDecode`, `/ASCII85Decode`, `/LZWDecode`, `/RunLengthDecode`, `/DCTDecode`, `/CCITTFaxDecode`) pass raw bytes through untouched.
- PDF encryption (`/Encrypt` / Standard Security Handler) is not implemented (out of scope for LuaTeX's PDF writer).
- Writer builds complete PDFs in memory (`byte-buffer`) rather than streaming directly to an unbuffered file descriptor; for typical TeX outputs this is fast and keeps exact byte-offset calculation simple, though very large multi-hundred-MB PDFs could later benefit from a streaming file sink.
- Incremental-update *writing* (appending a second revision with `/Prev` to an existing PDF) is not implemented on the writer side; the parser fully supports reading `/Prev` and `/XRefStm` chains.
