# m9-pdfbackend: the PDF back end

## What exists

`lisptex-pdfbackend` (package `lisptex.pdfbackend`, `src/pdfbackend/`): LuaTeX 1.22.0's PDF back end as a subclass of `lisptex.shipout`'s `backend`, built on lisptex-pdfobj, -pdfpage, -pdffont-t1, -pdffont-sfnt and -pdfimage. Ported from `pdfgen.c`, `pdfpagetree.c`, `pdffont.c`, `pdflistout.c`, `pdfobj.c`, `pdfxform.c`, `pdfimage.c`, `pdfannot.c`, `pdflink.c`, `pdfdest.c`, `pdfaction.c`, `pdfoutline.c`, `pdfthread.c`, `pdftables.c` and the font writers. It does not depend on the engine.

| File | Contents |
|---|---|
| `host.lisp` | What the engine supplies |
| `document.lisp` | Objects, object streams, xref table and stream, token spacing |
| `backend.lisp`, `pages.lisp`, `page-tree.lisp`, `finish.lisp` | The back end class, begin and end of pages and forms, page tree, catalog, info, trailer |
| `fonts.lisp`, `wide-fonts.lisp`, `resources.lisp` | Font dictionaries, embedding, widths, ToUnicode |
| `place.lisp` | Glyphs, rules, specials and the whatsit dispatch |
| `marks.lisp`, `links.lisp`, `threads.lisp`, `actions.lisp`, `outlines.lisp`, `names.lisp` | Annotations, destinations, links, beads, actions, outlines, name tree |
| `objects.lisp`, `forms.lisp`, `images.lisp`, `foreign.lisp` | `obj`, `xform`, `ximage`; the bridge to lisptex-pdfimage |

`lisptex-dvi` also exports `put-raw-octets (writer x y octets &key (advance 0))`, the function the shipout report asks for, with a test.

## Engine integration

Give the shipout host class the mixin `pdf-host`. `make-output-backend` then returns `(host-backend host)` for `:pdf`, and the same object is there before the first page, for `\pdfextension obj`, `\saveboxresource`, `\pdfextension info` and so on. Implement, besides the shipout host protocol:

| Generic function | Meaning |
|---|---|
| `pdf-parameter host name` | An integer or dimension `\pdfvariable` as a keyword, or `:draft-mode`. The names are below |
| `pdf-tokens host name` | `:page-attributes :page-resources :pages-attributes :form-attributes :form-resources :trailer-id` |
| `pdf-table-string host name` | What `pdf.setinfo` and its relatives set from Lua |
| `tokens-octets host tokens` | `tokenlist_to_cstring`. Strings and octet vectors work as they are |
| `job-property host name` | `:start-time :utc-offset :directory :job-name :format-ident :banner :version` |
| `read-data-file host kind name` | Octets and path of a map, encoding, font, image or data file |
| `font-details-of host font` | A `font-details`; `tfm-font-details` makes one for a font loaded by `\font` |
| `page-list-of`, `draw-user-rule`, `notify`, `next-descriptor-number` | Callbacks |
| `note-file host kind path` | The `{pdftex.map}` and `<cmr10.pfb>` terminal messages |

The time comes from the engine: under `SOURCE_DATE_EPOCH` with `FORCE_SOURCE_DATE=1`, `:start-time` is that epoch. The default `/ID` is a hash that includes `:directory` and the output name.

Parameters: `:major-version :minor-version :compress-level :object-compress-level :decimal-digits :draft-mode :unique-resource-names :h-origin :v-origin :link-margin :destination-margin :thread-margin :form-margin :linking :gen-tounicode :omit-mediabox :omit-procset :omit-charset :omit-cidset :omit-infodict :suppress-optional-info :ptex-prefix :page-box :gamma :image-gamma :image-apply-gamma :image-hicolor :image-resolution :image-add-filename :recompress :inclusion-error-level :ignore-unknown-images`.

Primitives map to functions as follows. All take the back end first; those marked * take the shipper second, as they may write the file header or ship a form.

| Primitive | Function |
|---|---|
| `obj`, `obj reserveobjnum`, `\immediate obj` | `define-object`, `reserve-object`, `write-object-now`* |
| `annot`, `startlink` | `define-annotation`, `reserve-annotation`, `reserve-link` give the object number for the node |
| `\saveboxresource`, `\immediate`, `\useboxresource` | `define-form`, `write-form-now`*, `form-rule` |
| `\saveimageresource`, `\immediate`, `\useimageresource` | `define-image`, `write-image-now`*, `image-rule` |
| `outline`, `catalog`/`info`/`names`/`trailer`, `openaction` | `add-outline`, `add-document-tokens`, `set-open-action`* |
| `fontattr`, `includechars`, `mapline`/`mapfile`, `glyphtounicode` | `set-font-attributes`, `include-characters`, `add-map-item`, `define-glyph-unicode` |
| `\pdffeedback pageref`, `fontobjnum`, `fontname` | `page-object-number`, `font-object-number`, `font-resource-number` |

All other PDF whatsits are nodes that `place-whatsit` handles. An error LuaTeX reports with `normal_error` is signalled as `pdfbackend-error`; the engine should turn it into a fatal error. lisptex-pdfpage signals its own `pdfpage-error`.

The engine must keep `\hoffset` with `\pageleftoffset` and `\voffset` with `\pagetopoffset` in step, as `assign_internal_value` in `maincontrol.c` does: setting one sets the other, one inch apart. It is visible in MediaBox.

## Tests

The oracle is `luatex --ini` with `\outputmode=1`, a fixed `SOURCE_DATE_EPOCH`, and the same box tree built on both sides: the random material of lisptex-shipout/tests with PDF whatsits put into it, plus random `\pdfvariable`s, objects, forms and outlines. Files are compared by octets, which is stricter than level 3 asks for. `document-difference` says which objects differ.

Results on the final code:

- 801 random documents of 1 to 14 pages: 794 files identical to LuaTeX's in every octet, 7 where both sides stop. No differences. The 7 are LuaTeX's own error "char (array) mode expected in place_glyph".
- Pinned examples, also identical by octets: a sample with outlines, links, forms and matrices; 123 pages with object streams and a named destination each; links over several lines in all four directions with `linking` 0 and 1; beads; errors; ToUnicode for simple fonts; two-byte OpenType (CFF), subset and in full, and TrueType.
- `qpdf --check` accepts our files, `qpdf --qdf` output equals that for LuaTeX's, and `pdftoppm` draws the same pixels at 72 and 150 dpi, for the sample at two compression settings and for a PNG image. A document including a PDF page passes `--check` and the pixel comparison only; its structure differs as described below.
- `make test`: lisptex-pdfbackend 96 checks, lisptex-dvi 36, lisptex-shipout 105, all passing.

`LISPTEX_PDFBACKEND_RUNS` (25) and `LISPTEX_PDFBACKEND_PAGES` (14) set the size of the random test. The suite takes about 7 seconds.

A pass where both sides stop only shows that both stop, not that the messages agree.

Written but not compared with LuaTeX: `openaction`, `fontattr`, `includechars`, `mapline`, object streams read from a file, user rules, the page order callback, draft mode, vertical fonts, fonts with slant or extend from the map file, strings set from Lua, and JPEG, JBIG2 and JPEG 2000 images through this back end. The random material does not use rules of subtypes 1 and 2 without an object, or empty colours, for the reasons given below.

## Differences from LuaTeX

Files with images are not identical, because lisptex-pdfimage writes some objects differently. The changes belong in that module:

- PNG data copied unchanged: `/Length` comes last in the dictionary and is padded.
- Included PDF pages: `/Resources` refers to a copied object where LuaTeX resolves the reference and writes the dictionary in place. This shifts the object numbers after it.
- Included PDF pages: parentheses in copied strings gain backslashes; LuaTeX copies the string as it was written.

Not supported. For the fonts, the run stops with an error:

- Type 3 fonts, both PK and user defined.
- Type 1 fonts with two-byte encodings (`writetype1w`), and TrueType or OpenType fonts with one-byte encodings (`writettf`, `writeotf`).
- The PDF statistics in the log, and the warnings about duplicate destination names.

Where LuaTeX's behaviour is undefined, this module does not follow it:

- A rule of subtype 1 or 2 whose index is no form or image is an error here. LuaTeX reads whatever memory is there.
- A colour stack entry with an empty string is accepted here. LuaTeX 1.22.0 crashes at the next page.

LuaTeX behaviour that looks odd but is reproduced:

- `startthread` always stops the run: LuaTeX has no output function for it. Only `thread` makes beads.
- A link repeated by leaders gets one rectangle for all its annotations, partly computed from the previous one, since LuaTeX stores the rectangle in the width, height and depth of the node.

## Wishes for other modules

- **lisptex-shipout**: export what a back end needs and this one takes with `::`: `shipper-place`, `make-place`, `move-place`, `place-h`, `place-v`, `horizontal-p`, `parallel-p`, `expanded-width`, `box-setting`, `set-width`, `glyph-total`, `kern-advance`, `math-kern-p`, `simple-width`, `report-output`, and the writers of `shipper-page-width`, `-page-height`, `-origin-h`, `-origin-v` and `-shipping`. A function that ships a form and restores that state would replace most of the writers.
- **lisptex-shipout**: `dvi.lisp` can use `dvi:put-raw-octets` instead of `dvi::out-four` and `(setf dvi::dvi-writer-h)`. `src/shipout` is unchanged.
- **lisptex-pdfobj**: `foreign.lisp` keeps a second `pdf-writer` for lisptex-pdfimage and moves its objects into the document, reading the writer's buffer and object table directly. A hook that receives each finished object would remove that.
