# x-fixes5: needs of m9-enginepdf and gaps of x-pdfvf

| Item | Result |
|---|---|
| 1. Version of the open document | `pb:set-document-version`; `pdf.setmajorversion` and `pdf.setminorversion` use it |
| 2. `process_pdf_image_content` | Called for the contents of included pages. LuaTeX can pass leftover memory after the contents, see gaps |
| 3. Images scaled at use | Done by `pb:image-rule`; the engine's rescaling is gone |
| 4. `define-glyph-unicode` | Validates as `def_tounicode` does; the engine's check is gone |
| 5. End of a map file | `pb:note-file` and `pb:note-file-end` with `:map`; the engine's bookkeeping is gone |
| 6. `\pdfvariable pagebox` outside 0..5 | The crop box, as in LuaTeX |
| 7. One-byte TrueType and OpenType fonts | Embedded, whole or cut down, with or without an encoding |
| 8. Type 3 fonts | From PK files, and from `provide_charproc_data`. `mktexpk` is not run |
| 9. JPEG resolution warnings | As in `readjpg`, when the file is read and again when it is written |
| 10. Printing while a page stream is built | Goes into the stream like the warnings, also after an empty color |
| 11. Order of `pairs` | No change: LuaTeX's order differs from run to run too, see below |
| 12. Left-overs of the back end | Reserved annotations and `img.immediatewrite` in draft mode differed and are fixed; two gaps are left |

## 11. The seed of the string hash

The item assumed that LuaTeX's order is fixed. It is not. TeX Live does not redefine `luai_makeseed`, so Lua 5.3 mixes the time with addresses of the process, and `lisptex-lua` is built from the same source.

One program printed the `pairs` order of 2001 generated tables in three runs of LuaTeX:

| Comparison | Result |
|---|---|
| LuaTeX runs 1 and 2 | 1711 of 2001 lines differ |
| LuaTeX runs 2 and 3 | 1724 of 2001 lines differ |
| Each LuaTeX run, and a replay in the same Lua source with the seed recovered from that run | all 2001 lines equal, in all three |

So the order is a function of the seed alone, and there is no order to match. Tests should sort keys. `src/lua` is unchanged.

## API

- **`pb:set-document-version`** sets the major or minor version of the open document.
- **`pb:process-image-content host octets`** returns the contents to use for an included page. As in LuaTeX it is called for a page whose contents are one stream, after decompression.
- **`pb:read-pk-font host name dpi new-dpi`** returns the octets and path of a PK file. Without a file the run ends with an error, or, if the third value is `:skip`, the font is left out with a warning.
- **`pb:finds-pk-fonts-p host`** is true if a callback finds PK files. The resolution is then not adjusted to a magstep.
- **`pb:character-procedures host`** returns the function behind `provide_charproc_data`, or `NIL`.
- **`pb:divert-printing`, `pb:call-with-diverted-printing`, `pb:take-diverted-printing`** let the host collect what is printed while a page stream is built.
- **`font-details`** has two new slots, `design-size` and `last-code`.
- **`pb:write-image-now ... :in-draft-mode t`** is `img.immediatewrite`, which writes in draft mode too.
- **`sfnt:read-simple-truetype`, `subset-simple-truetype`, `copy-simple-truetype`, `read-simple-opentype`** handle one-byte fonts (`src/pdffont-sfnt/tt-simple.lisp`).
- **`t1:make-map-table :on-end`** is called at the end of a map file.

## Also fixed

- A form that is stretched past the range of a number now gives the warning `arithmetic number too big`. The comparison of logs now covers all warnings, which showed this one.
- All compressed streams have the level of the first one. LuaTeX sets up zlib once per document, so a later `compresslevel` in `pdf.obj` only decides whether to compress. `lisptex-pdfobj` got the generic function `stream-compression-level` for it. The gate found this difference.
- An image with invalid dimensions gives LuaTeX's error text.
- The `lisptex-pdffont-sfnt` suite did not load, because two packages it uses both export `of-type`.
- Reading a PK file stops when a run goes past the last row. Before, it filled the heap.

## Results

Everything below was measured on the code of `0a9c695`.

Engine families, two per chunk through `LISPTEX_ENGINE_FAMILIES`, `LISPTEX_ENGINE_TRIALS=100`: `pdf-text`, `pdf-rules`, `pdf-links`, `pdf-forms`, `pdf-images`, `pdf-objects`, `pdf-document`, `pdf-compression`, `pdf-virtual` and `pdf-errors` each gave

    programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0

The first full run had one diverged program in `pdf-objects`, the compression level above. After the fix all ten families were run again.

`make test SYSTEMS="lisptex-pdffont-t1 lisptex-pdffont-sfnt lisptex-pdfimage lisptex-pdfpage lisptex-pdfobj lisptex-pdfbackend lisptex-texlib"`: all seven pass.

PK fonts: 300 random fonts agree with LuaTeX (`LISPTEX_PDFBACKEND_PK_RUNS=300`, the default is 40).

Not run: the DVI families, the plain corpus and LaTeX documents.

## Known gaps

- **`process_pdf_image_content`:** LuaTeX can hand the callback more than the contents of the page. In one probe it passed 1687 octets where the page has 106, and in another it crashed. Ours always passes the contents alone. The fragment for it does not print the length.
- **A fatal back-end error:** after `invalid image dimensions` LuaTeX leaves an unfinished PDF file. Ours leaves none. Terminal and log are the same.
- **`mktexpk` is never run.** With `MKTEXPK=0`, as in all tests, a missing PK file gives the same error on both sides. Without it LuaTeX would try to make the file.
- **Image scaling:** a size that goes past the range of a number gives no warning, where LuaTeX prints `arithmetic number too big`. Not tested.
- **Damaged PK files** whose characters claim huge sizes can exhaust the heap. LuaTeX's behaviour for them was not looked at; two damaged files that are cut off were compared and agree.
- **Empty literals in packets:** `{'pdf', ''}` before a character gives the same output on both sides. With several empty literals and an empty special in one packet (`{'pdf', 'page', ''}`, `{'pdf', 'direct', ''}`, `{'special', ''}`) LuaTeX aborts. Ours goes on.
- **`start_file` and `stop_file` callbacks:** our notes of TrueType and OpenType files go through them. LuaTeX prints those notes directly. Found by reading the source, not tested.
