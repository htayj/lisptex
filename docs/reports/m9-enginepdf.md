# m9-enginepdf: PDF output from the engine

Branch `w/m9-enginepdf`. The engine writes PDF through `lisptex-pdfbackend`: `\outputmode=1` or
`--output-format=pdf` selects it, fonts come from the font table, and the LuaTeX 1.22 back-end
primitives, the `pdf` and `img` Lua libraries and the back-end callbacks are in place.

## Gate

### (a) Level 1 with PDF octets, 300 programs per family

Reference `luatex --ini --output-format=pdf`, `SOURCE_DATE_EPOCH` pinned. A program agrees only if
exit status, terminal, log and the PDF file are identical byte for byte.

```
GATE PDF-TEXT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-RULES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-LINKS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-FORMS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-IMAGES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-OBJECTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-DOCUMENT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-COMPRESSION: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-VIRTUAL: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PDF-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

`PDF-DOCUMENT` and `PDF-ERRORS` ran on `5ed2c9d` (the head before this report), the other eight
on `e25d40f`. The two commits in between change the trailer id set from Lua, the version setters
of the `pdf` library and the text of back-end tokens that printed as `\BAD`. Only the document and
errors families generate the first two. The other eight were not rerun on `5ed2c9d`.

Earlier runs, for the record: on `b471c3b` errors 259, images 270, document 275 of 300; on
`e25d40f` errors 292 (one fragment printed an image number unmasked) and document 279; document
296 on `db4ffe2`. Every difference was traced to a cause listed under "Behaviour worth knowing",
"Fragments that were changed" or "Edit outside my files". One run of all families was lost to
memory kills on the host (exit 137, no result lines) and was repeated two families at a time.

### (b) Plain corpus

`scripts/test/corpus.sh --tag=plain` with a `luatex.fmt` dumped by `lisptex --ini luatex.ini`
(`LISPTEX_FORMATS`), run on `0f233a5` and again on `5ed2c9d`: 12 documents, 12 clean. The four PDF entries
(`story`, `math`, `tables`, `pages` with format `luatex`) are identical.

The dump run itself matches LuaTeX on terminal and log apart from the banner and the two
statistics lines the harness masks. LuaTeX's format file has no PDF section, so `\dump` needed no
additions.

### (c) Existing families in DVI mode

61 families, 100 programs each, in chunks through `LISPTEX_ENGINE_FAMILIES`.

All on `e25d40f`, each with
`programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0`:

align-callbacks, align-cells, align-errors, align-macros, conditionals, csnames,
dump-load-roundtrip, expressions, files, font-copies, font-errors, font-expansion, font-queries,
groups, halign, hbox-material, hyphenation, insertions, lua-fonts, lua-node-access, macros, marks,
math-alignments, math-displays, math-errors, math-inline, math-lists, math-lua, math-macros,
math-pages, math-parameters, mixed, node-callbacks, output-routines, page-breaking, page-tracing,
paragraphs, periodic-preambles, plain-errors, plain-errors-fmt, plain-inserts, plain-inserts-fmt,
plain-lists, plain-lists-fmt, plain-math, plain-math-fmt, plain-pages, plain-pages-fmt,
plain-tables, plain-tables-fmt, plain-text, plain-text-fmt, plain-tracing, plain-tracing-fmt,
registers, token-lists, unboxing, valign, vbox-material, virtual-fonts, whatsits.

`virtual-fonts` had `agreed=99 timed-out=1` in its first run, under memory pressure, and
`align-callbacks` lost its line to a killed chunk; both were rerun and are 100 of 100. The DVI
families were not rerun on the two later commits.

The `lisptex-texlib` suite on `5ed2c9d`, at its default of 12 programs per family: registers,
printing, tokens, callbacks, errors, miscellany and mixed each `agreed=12 diverged=0`; 16 tests
passed, 0 failed. It was not run at 100.

## What is there

| Area | Files |
|---|---|
| Back-end state, host methods, log lines, /ID and /Info | `src/engine/pdf-state.lisp`, `src/engine/pdf.lisp` |
| `\pdfextension`, `\pdffeedback`, `\pdfvariable`, box and image resources, `\savepos` | `src/engine/pdfext.lisp` |
| Hooks | `shipout.lisp`, `io.lisp`, `state.lisp`, `convert.lisp`, `assign.lisp`, `build.lisp` |
| Lua `pdf` | `src/texlib/pdf.lisp`, `src/texlib/pdf.lua` |
| Lua `img` | `src/texlib/img.lisp`, `src/texlib/img.lua` |
| Families and fragments | `tests/engine/pdf.lisp`, `tests/engine/pdf-fragments.txt`, `tests/engine/pdf-files/` |
| Pinned programs | `tests/engine/programs/pdf-sample.tex`, `pdf-lua.tex` |

Families: `pdf-text`, `pdf-rules`, `pdf-links`, `pdf-forms`, `pdf-images`, `pdf-objects`,
`pdf-document`, `pdf-compression`, `pdf-virtual`, `pdf-errors`.

### Census against LuaTeX 1.22

One program prints the sorted keys and value types on both engines; the output is identical.

| Table | Entries |
|---|---|
| `pdf` | 106 functions |
| `img` | 11 functions |
| `img.fields()`, `img.keys()` | 25 each |
| `img.types()` | 8 |
| `img.boxes()` | 6 |
| image metatable | `__gc __index __mul __name __newindex __tostring` |
| callbacks | 75 |
| back-end primitives | `\lastsavedboxresourceindex \lastsavedimageresourceindex \lastsavedimageresourcepages \lastxpos \lastypos \outputmode \pageheight \pagewidth \pdfextension \pdffeedback \pdfvariable \saveboxresource \saveimageresource \savepos \useboxresource \useimageresource` |
| back-end whatsits | 19: `pdf_action pdf_annot pdf_colorstack pdf_dest pdf_end_link pdf_end_thread pdf_late_literal pdf_link_data pdf_link_state pdf_literal pdf_refobj pdf_restore pdf_save pdf_setmatrix pdf_start_link pdf_start_thread pdf_thread pdf_thread_data save_pos` |

The `pdf` and `img` tables exist in every output mode. Their behaviour in DVI mode (getters,
setters, `newcolorstack`, `getfontname`, `mapline`, `img.scan`, `pdf.print`, the fatal error of
`pdf.immediateobj`) was compared with LuaTeX on one program and is identical.

### Callbacks

| Callback | State |
|---|---|
| `finish_pdffile`, `finish_pdfpage` | Called as in LuaTeX |
| `page_order_index` | Called as in LuaTeX |
| `page_objnum_provider` | Is in the callback list as in LuaTeX 1.22, but LuaTeX 1.22 never calls it; neither do we |
| `process_pdf_image_content` | Registered, never called: see needs below |

## Behaviour worth knowing

- The output mode is latched at the first shipout or the first thing that writes the PDF header.
  Checks made by the Lua libraries use the latched mode once it exists, `\pdffeedback` and
  `\pdfextension` use the live `\outputmode`, as LuaTeX does.
- `\useimageresource` scales at use: an image saved without a size takes `imageresolution` as it
  is then.
- A warning raised while a page stream is being built (`setmatrix` with bad input) is written into
  the page stream, not to the terminal, as LuaTeX does.
- `glyphtounicode` checks its arguments as `def_tounicode` does (upper-case hex only).
- While a map file named by `mapfile` is read, warnings carry `(file ...)` and the closing brace
  follows them; the default map is closed at once.
- Direction values outside 0..3 in `\pagedirection` and the like become 0 silently. The engine
  raised "Bad direction" before.
- `pdf.setmajorversion` and `pdf.setminorversion` change the open document at once, also after
  the header is written; the header keeps what it had, but `/ProcSet` and the like follow the new
  value. LuaTeX writes into `static_pdf` the same way.
- A back-end parameter token inside a token list that is turned into text (a `trailer` text, for
  example) prints as `\[internal backend integer]`, not `\BAD`.
- The image number in `tostring(image)` is LuaTeX's registry reference. We count from 779, the
  value in a bare INITEX run; after other code has taken references the numbers differ. The
  fragments mask it.

## Fragments that were changed because LuaTeX's behaviour is undefined

These are not generated any more; the report of the engine is not compared for them.

| Fragment | LuaTeX |
|---|---|
| `pdf.includeimage` with an object number instead of an image index | Reads past its array, crashes |
| `pdf.getfontname`, `getfontobjnum`, `getfontsize` with an invalid font id | Crashes |
| `pdf.refobj` in `\latelua` with an object that does not exist | No check, broken file |
| `img.new{filename=..., stream=...}` | Result depends on the order of `pairs`; fixed in LuaTeX, varying between our runs |
| `mapfile`/`mapline` in replace mode for a font in use | Leads to PK fonts, see gaps |

## Edit outside my files

`src/pdfbackend/finish.lisp`, `write-identifier`: a trailer id set from Lua is written right after
`/ID` without a space (`out` instead of `add-raw`), as LuaTeX's `print_ID` does with `pdf_puts`.
Agreed with the lead. `tests/pdfbackend/oracle.lisp` got a `:lua-trailer-id` setting and
`tests/pdfbackend/examples.lisp` the test `trailer-id-set-from-lua`, which compares four cases
with LuaTeX. `lisptex-pdfbackend` suite after the change: 298 passed, 0 failed.

## Needs for other modules

- **src/pdfbackend**: exported setters for the version of the open document; `pdf.setmajorversion`
  and `pdf.setminorversion` use `pb::document-major-version` and `pb::document-minor-version`.

- **src/pdfimage**: a hook in the copying of streams of included PDF files for
  `process_pdf_image_content` (LuaTeX: `copyStreamStream` in `pdftoepdf.c`).
- **src/pdfbackend**: Type 3 fonts from PK files. A font without a map entry, or one whose entry
  was replaced, has no output and `mktexpk` is not run.
- **src/pdfbackend**: `image-rule` uses the size at save time; the engine rescales as a workaround.
- **src/pdfbackend**: `define-glyph-unicode` does not validate; the engine does it first.
- **src/pdfbackend / src/pdffont-t1**: an end-of-file note for map files (`note-file-end` with
  `:map`) would replace the engine's bookkeeping of which note is the default map.
- **src/pdfbackend**: `\pdfvariable pagebox` outside 0..5 reaches an `ecase`.
- **src/pdfbackend**: one-byte TrueType and OpenType fonts are not embedded.
- **src/pdfpage**: only warnings are redirected into a page stream under construction; other
  printing in that state still goes to the terminal.
- **lisptex-lua**: the seed of the string hash differs between runs, so the order of `pairs` over
  string keys is not stable and not LuaTeX's.
- **src/pdfimage**: JPEG Exif warnings of LuaTeX are missing.

## Known gaps

- `pdf.print` inside `finish_pdfpage` supports only what the families use (`direct`, raw text).
- `pdf.obj{compresslevel=...}` for deferred objects honours only level 0.
- Stream objects abandoned under `compresslevel > 0` are not tested.
- `LISPTEX_PDF_BANNER` overrides the producer string; the harness uses it so that /Producer and
  /Info match the reference.
- Lua `print` and terminal output of the engine can interleave differently from LuaTeX.
- OpenType shaping through luaotfload and LaTeX are out of scope here.
