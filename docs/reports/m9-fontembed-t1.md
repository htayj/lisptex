# Module report: `m9-fontembed-t1` (`lisptex-pdffont-t1`)

Type 1 embedding as LuaTeX 1.22.0 does it (`writet1.c`, `writeenc.c`, `mapfile.c`, `make_subset_tag`, the Type 1 parts of `writefont.c`). For the same used glyphs, the `/FontFile` stream, its `/Length1..3`, the subset tag, the `/FontDescriptor` and the `/Encoding` object are byte-identical to the reference on every font tried.

## What exists

| File in `src/pdffont-t1/` | Contents |
| --- | --- |
| `conditions.lisp` | `pdffont-error` (LuaTeX stops), `pdffont-warning` (LuaTeX warns); category and text as in the log |
| `scan.lisp` | C-style scanning (`sscanf` subsets), `append_char_to_buf` |
| `map.lisp` | Map lines and files, `+` `=` `-` and unprefixed items, lazy default map, used-entry protection |
| `encoding.lisp` | `.enc` files, `/Differences` object |
| `descriptor.lisp` | Marked glyphs, metrics fallback and fixing, flags, subset tag, `/FontDescriptor` |
| `reader.lisp` | PFA/PFB reading, eexec and charstring encryption, line reader, key scanning |
| `charstring.lisp` | Charstring interpreter that marks subrs and `seac` parts |
| `embed.lisp` | Built-in encoding, subset and whole-font output |

## API (`lisptex.pdffont-t1`)

```lisp
(make-map-table :reader (lambda (name) octets-or-nil) :default-file "pdftex.map")
(process-map-item table "=cmr10 CMR10 <cmr10.pfb" :line)      ; or :file
(find-map-entry table "cmr10")                                ; marks the entry as used
(parse-map-line string)

(parse-encoding octets name)  (mark-encoding-codes encoding codes)  (encoding-dict encoding)

(make-descriptor map-entry :full-name name)
(preset-metrics descriptor size :h-height .. :cap-h-height .. :y-depth .. :period-width ..
                :x-height .. :quad ..)                        ; scaled points
(mark-encoded-glyphs descriptor encoding codes)               ; font has an .enc file
(mark-builtin-codes descriptor codes)                         ; font uses its own encoding
(mark-cids descriptor '((glyph-id . width) ...))              ; wide fonts

(embed-type1 descriptor octets :tags registry)                ; -> font-program
(font-program-stream program)                                 ; -> pdf-stream for /FontFile
(descriptor-dict descriptor :font-file ref :omit-charset nil :major-version 1)
(descriptor-base-font descriptor)                             ; "ABCDEF+Name" for /BaseFont
```

What the caller must do, because LuaTeX does it at document level:

- Call `embed-type1` before `descriptor-dict`, `descriptor-base-font` and any use of `descriptor-builtin-names` (needed for ToUnicode). Embedding fills in the name, tag, metrics and accent parts.
- Use one descriptor per font **file** (LuaTeX keys them by `ff_name`) and one `encoding` per `.enc` name, shared by all TeX fonts that use them.
- Use one `make-tag-registry` per document, and embed in font file name order. The order matters only for tag collisions and the order of warnings.
- Find files. This module only takes octets.
- Apply `map-entry-slant` and `map-entry-extend` (thousandths) in the page's text matrix. LuaTeX does not change the font program for them.

## Reference behaviour worth knowing

- Unused subrs are not renumbered. Each one up to the last used subr is replaced by a bare `return`; those after it are dropped. Subrs 0-3 are always kept.
- The subset tag is computed before accent parts are added, so `/CharSet` can list glyphs the tag does not cover.
- A map line `-name` alone does not delete an entry: it fails validation first. It needs a PostScript name or a font file.
- `0.85ExtendFont` without a space is ignored, although a comment in `mapfile.c` says it works: the oracle's C library rejects the dangling exponent in `0.85E`. This module follows the oracle binary.

## Tests

```
agent-job -- nix develop -c make test SYSTEMS="lisptex-pdffont-t1"
```

Model properties use generated Type 1 fonts (PFA and PFB, `lenIV` 0-6, both token styles, three encoding forms, nested subrs, hint replacement, `seac`, missing `return`, synthetic fonts) and a separate Type 1 reader in the tests. Oracle tests run the reference `luatex` and compare whole outputs, including warnings:

| Test | Compared with LuaTeX |
| --- | --- |
| `installed-fonts-embed-byte-for-byte` | every font file in `pdftex.map` that is installed with a TFM and no VF, random codes |
| `computer-modern-subsets-and-whole-fonts` | `cmr10`, `cmmi10`, `cmsy10` subset and `cmtt10` whole, 25 random code sets |
| `generated-fonts-embed-byte-for-byte` | 80 documents of up to 10 generated fonts |
| `generated-map-items-agree` | 150 random sequences of map items |
| `wide-fonts-embed-byte-for-byte` | 25 random glyph sets of a CID-keyed `cmr10` with `settypeonewidemode(1)` |

Result:

```
  0.235 ✔ LISPTEX.PDFFONT-T1.TESTS::SUBSET-KEEPS-EXACTLY-THE-REACHABLE-OUTLINES
  0.103 ✔ LISPTEX.PDFFONT-T1.TESTS::SUBSET-ENCODING-LISTS-THE-REQUESTED-GLYPHS
  0.055 ✔ LISPTEX.PDFFONT-T1.TESTS::SUBSET-DROPS-UNIQUE-ID-AND-TAGS-THE-NAME
  0.180 ✔ LISPTEX.PDFFONT-T1.TESTS::WHOLE-FONT-COPY-KEEPS-EVERY-OUTLINE
  0.041 ✔ LISPTEX.PDFFONT-T1.TESTS::DESCRIPTOR-TAKES-METRICS-FROM-THE-FONT
  0.044 ✔ LISPTEX.PDFFONT-T1.TESTS::CHARSET-COVERS-ACCENT-PARTS-BUT-THE-TAG-DOES-NOT
  0.004 ✔ LISPTEX.PDFFONT-T1.TESTS::TAGS-ARE-UNIQUE-WITHIN-A-REGISTRY
  0.004 ✔ LISPTEX.PDFFONT-T1.TESTS::DIVIDE-SCALED-ROUNDS-HALF-UP
  0.002 ✔ LISPTEX.PDFFONT-T1.TESTS::MAP-LINE-FIELDS
  0.023 ✔ LISPTEX.PDFFONT-T1.TESTS::MAP-OPERATIONS
  0.003 ✔ LISPTEX.PDFFONT-T1.TESTS::USED-ENTRIES-CANNOT-CHANGE
  0.010 ✔ LISPTEX.PDFFONT-T1.TESTS::ENCODING-FILES
  0.001 ✔ LISPTEX.PDFFONT-T1.TESTS::ENCODING-DIFFERENCES
  0.007 ✔ LISPTEX.PDFFONT-T1.TESTS::MALFORMED-FONTS-ARE-ERRORS
  0.004 ✔ LISPTEX.PDFFONT-T1.TESTS::STANDARD-FONT-DESCRIPTOR
comparing 317 installed fonts
  3.276 ✔ LISPTEX.PDFFONT-T1.TESTS::INSTALLED-FONTS-EMBED-BYTE-FOR-BYTE
  1.910 ✔ LISPTEX.PDFFONT-T1.TESTS::COMPUTER-MODERN-SUBSETS-AND-WHOLE-FONTS
  6.372 ✔ LISPTEX.PDFFONT-T1.TESTS::GENERATED-FONTS-EMBED-BYTE-FOR-BYTE
 51.442 ✔ LISPTEX.PDFFONT-T1.TESTS::GENERATED-MAP-ITEMS-AGREE
  1.747 ✔ LISPTEX.PDFFONT-T1.TESTS::WIDE-FONTS-EMBED-BYTE-FOR-BYTE
Passed:    63
Failed:     0
Skipped:    0
```

That run shared the machine with two other copies of the suite, all passing; alone the suite takes about 21 s.

Environment: `nix develop` from the repo flake.

## Known gaps

- `writetype1w` (wide Type 1 fonts converted to CFF, LuaTeX's default for them) belongs to `writecff.c` and is not here. Only the `settypeonewidemode(1)` path is.
- In wide mode LuaTeX inserts `seac` part names into a tree of glyph ids, which reads unrelated memory. This module marks the parts and leaves the id set alone. No test covers a wide font with `seac`.
- Font dictionaries, `/Widths` and ToUnicode are left to the PDF backend.
- LuaTeX reads past the end of truncated font files; here that is a `pdffont-error`. Charstring operand stacks deeper than 24 are also an error, where LuaTeX overruns its array.
- TrueType and OpenType map entries are parsed but not embedded. `embed-type1` does not check the entry's format.
- Slant and extend values are tested by parsing and by LuaTeX's range warnings, not by comparing the page's text matrix.
