# m9-pdfparity: PDF parity follow-ups

**Status: draft, not finished.** `lisptex-pdfbackend` fails 7 of its 110 checks; see "Open". The other modules named here pass.

## What exists

### Images (lisptex-pdfimage, lisptex-pdfbackend)

- The image writers write token by token in LuaTeX's order: PNG data copied unchanged, included pages with `/Resources` resolved and written in place, strings copied as written.
- Included PDFs are read with a port of pplib in lisptex-pdfobj (names `pp-…`), which lisptex-pdfe uses too.
- The random documents of pdfbackend now contain PNG, JPEG, JBIG2, JPEG 2000 and included PDF pages and are compared by octets (`tests/pdfbackend/images.lisp`).

### lisptex-pdfobj

- `object-sink`: a class whose instance, given to the writer, receives each finished object. `pdfbackend/foreign.lisp` uses it and has no second writer.
- `write-tokens-object`, `finish-tokens-stream` and the `add-…-token` functions: objects written with LuaTeX's token spacing, keeping repeated keys.
- The pplib port: `pp-load-file`, `pp-load-octets`, `pp-unlock`, `pp-trailer`, `pp-catalog`, `pp-page`, `pp-box`, `pp-stream-octets` and so on.

### lisptex-shipout

- `ship-nested-form (shipper box)` ships a form while a page or another form is being written and restores the shipper.
- Everything pdfbackend took with `::` is exported.
- `dvi.lisp` uses `dvi:put-raw-octets`.

### lisptex-nodelib and lisptex-math

nodelib exports `type-error-name`, `octets-argument`, `check-node`, and also `raise`, `argument-error`, `check-integer`, which pdfe uses. math exports `extensible-parts`. `src/fontlib` still uses `::` for these; it was left alone.

### lisptex-pdfe

The Lua libraries `pdfe` and `pdfscanner`. Entry point:

    (open-pdfe-library state &key warning memory-document)

`warning` gets the tag and text of each warning. `memory-document` gets the octets and name of a document that `pdfe.new` is to make available to `\useimageresource`, and returns the file name to use. Without it that form of `pdfe.new` (a third argument) does not work.

### Log lines and warnings

- The back end writes the PDF statistics through `write-log (host text)`.
- Equivalent destination names are warned about in the order of the comparisons of glibc's merge sort, as in LuaTeX.
- `*current-file*` holds the image file being read or written.

## Tests

    flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 agent-job -- \
      nix develop -c make test JOBS=1 SYSTEMS="lisptex-pdfbackend lisptex-pdfimage lisptex-shipout"

with `TMPDIR=/home/taylor/.cache/lisptex-tmp`. `LISPTEX_PDFBACKEND_RUNS` (default 25) and `LISPTEX_PDFBACKEND_PAGES` set the size of the random documents, `LISPTEX_PDFE_TRIALS` (default 150) and `LISPTEX_PDFE_SEED` the pdfe programs.

Last pdfbackend run, 100 random documents asked for, before the merge of master and with the uncommitted changes described under "Open":

    Passed:   103
    Failed:     7
    FAIL      lisptex-pdfbackend         10s
    PASS      lisptex-pdfimage            5s
    PASS      lisptex-shipout             7s

After merging master 160346d (engine with `LISPTEX_ENGINE_TRIALS=5`):

    PASS      lisptex-shipout             8s
    PASS      lisptex-engine              7s
    PASS      lisptex-pdfobj              2s
    PASS      lisptex-pdfimage            5s
    PASS      lisptex-pdfe                7s
    PASS      lisptex-nodelib            30s
    PASS      lisptex-math                8s
    PASS      lisptex-fontlib            19s

pdfbackend has not been run since the merge. Before it, pdfe also passed with 1,500 cases per property. In an earlier run LuaTeX itself died in 4 of 227 programs on damaged files; such programs are skipped.

## Open

1. **16-bit PNGs written by `\immediate` before the PDF header** (5 failing checks). LuaTeX loads `\pdfvariable imagehicolor` and `imageapplygamma` only when it writes the header. An immediate image before that is converted with the start values, high color and no gamma. If the real `imagehicolor` is 0 and the image has alpha, LuaTeX then splits 16-bit samples as if they had 8 bits, which garbles the image. The start values are implemented but not committed; the garbled split is not implemented.
2. **Stray memory in a warning** (2 failing checks). If the first of two equivalent destination names is hexadecimal, LuaTeX prints leftover memory after the name. The test still compares that text.
3. **The random comparison is incomplete.** It stops at its first difference, so the 100 documents have not all been compared. More differences may exist.

## Differences from LuaTeX

Documents that differ, on purpose:

- With `imageaddfilename` set, included PDFs: LuaTeX writes the key `PTEX.InfoDict` twice; here the file name has its own key `PTEX.FileName`.
- JBIG2 files with chained page-0 segments, whose headers LuaTeX corrupts. Left out of the random documents.
- Re-encoded PNGs with samples of less than 8 bits whose rows end within an octet: the padding bits differ. Left out of the random documents.

Not compared by octets: gamma-corrected PNGs; the pdfimage tests allow samples to differ by 1.

In pdfe and pdfscanner:

- After a decoder error LuaTeX returns memory it never wrote; here the data is empty.
- Entry numbers out of range on dictionaries and streams are unchecked in LuaTeX and not compared.
- `__index` and `__name` in the scanner's metatable differ.
- `getmemoryusage` returns rough values.

Missing:

- The `process_pdf_image_content` callback.
- Included pages chosen by name.
- `check-destination`, used when `\pdfextension dest` is scanned, exists but has no test.

## Notes for the lead

- The engine has to implement `write-log`, print `*current-file*` in its warnings (`warning  (file image0.pdf) (pdf inclusion): …`), and call `open-pdfe-library`.
- `lisptex-pdfobj.asd` and `lisptex-pdfbackend.asd` changed although the brief does not list them: new source files, and pdfbackend's tests now depend on `lisptex-pdfimage/tests`.
- `m9-pdfbackend.md` still says that the duplicate destination warning is missing.
