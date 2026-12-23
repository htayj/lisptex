# m9-pdfpage: PDF page content streams

## What exists

`lisptex-pdfpage` (package `lisptex.pdfpage`, depends on `lisptex-arith` and `lisptex-pdfobj`). It turns positioned commands in scaled points into the content-stream bytes LuaTeX writes, plus the fonts and XObjects each page uses. Ported from `pdfpage.c`, `pdfglyph.c`, `pdfrule.c`, `pdfliteral.c`, `pdfsetmatrix.c`, `pdfsaverestore.c`, `pdfcolorstack.c`, `pdf_place_form` and the number printing in `pdfgen.c`.

## API

- Writer: `make-page-writer (&key decimal-digits resource-suffix on-warning)`, one per PDF file. Color stacks and the matrix stack live across pages.
- Page: `begin-page (w &key kind x y)`, `end-page (w)` -> `page-content` (`-octets`, `-fonts`, `-xobjects`, `-kind`). `kind` is `:page` or `:form`; `(x, y)` is the shipped box's origin, where page-start colors go. `write-page (w commands &key kind x y)` does it all.
- Marks: `place-glyph (w font code x y &optional expansion)`, `place-rule (w x y width height &key kind line-width)`, `place-user-rule (w x y thunk)`, `place-xobject (w name matrix digits x y)`.
- State: `put-literal (w octets mode x y &key lua-p)`, `set-literal-mode`, `write-bytes`, `put-save`, `put-restore`, `put-matrix`, `define-color-stack`, `put-color (w stack action octets x y)`.
- Matrix queries for annotations: `current-matrix`, `matrix-active-p`, `transform-point`, `transform-rectangle`.
- Commands as data: `glyph`, `rule`, `literal`, `save-state`, `restore-state`, `matrix-change`, `color-change`, `xobject`; `write-command`.
- Helpers: `page-content-font-resources (content font->object-number)` (a `pdf-dict`), `font-resource-name`, `format-bp` (MediaBox, Rect, BBox), `font-char-width` (1/10000 of the size), `offset-position` (`synch_pos_with_cur`).
- Errors: `pdfpage-error`, with LuaTeX's message wherever LuaTeX itself stops ("1 unmatched 'save' after page shipout").

## Contract for the caller

- Positions are PDF page coordinates in sp: origin at the lower left, y grows upward. This differs from `lisptex-dvi`. A rule's `(x, y)` is its lower left corner; rules without positive area draw nothing.
- Use one `page-font` object per TeX font number; font changes are detected with `eq`. If fonts share a PDF font object (`pdf_init_font`), set `page-font-base` to the first one used. Its number names the resource and **its** widths drive the TJ arithmetic.
- `expansion` is `expansion_factor / 1000`, truncated. Slant and extend from the map file must already be in the `page-font`.
- The caller tracks used characters, skips missing ones and unpacks virtual fonts.
- `lua-p t` is for literals whose data was set from Lua in a run with a format. Their `:text` mode stays inside `BT`/`ET`; the TeX primitive's does not. In INITEX mode LuaTeX turns them into ordinary literals.
- For `pdf.print("direct", ...)` use `set-literal-mode` with `:raw`: `pdf.print` does not force a new `Tm`.
- `decimal-digits` is clamped to 3..5. Unset, LuaTeX behaves as 3, which is the default here.

## Decision for the lead: LuaTeX's leaked output selector

After `colorstack pop`, `current` or a page start reads back an **empty** color, LuaTeX leaves `selector` at `new_string`. From then on terminal and log output goes into the string pool, and the next literal, color or setmatrix has it as a prefix. A real page then starts with `] [03 g`.

This is reproduced. While `(capturing-output-p w)` is true, the engine must send its printing to `(capture-output w octets)` instead of the terminal, and set it to false when an error normalizes the selector. The buffer stands for the engine's `cur_string`, so `\string`, `\csstring` and similar consume it too. An engine that prefers clean output can ignore both functions.

The same applies while `on-warning` runs for a malformed setmatrix: LuaTeX prints that warning into the page.

## Findings

- `pkresolution` has no effect on page streams; it only scales bitmap (Type 3) fonts.
- A `raw` literal followed by a glyph that needs no movement is a fatal error in LuaTeX. It signals `pdfpage-error` here.
- `colorstackpagestart` never resets form color stacks (its test is inverted), so form colors carry over between forms. Matched.
- The matrix stack is not reset between pages. Matched.

## Tests

`agent-job -- nix develop -c make test SYSTEMS="lisptex-pdfpage"`

`LISPTEX_PDFPAGE_TRIALS` sets the trials per property (default 150).

Official command, 150 trials per property: exit 0.

```
=== summary ===
PASS      lisptex-pdfpage           236s
```

The host was swapping and `systemd-oomd` had killed two earlier attempts. The same suite at 40 trials takes 12 s and peaks at 250 MB:

```
  4.367 ✔   LISPTEX.PDFPAGE.TESTS::POSITIONED-MATERIAL-MATCHES-LUATEX
  3.542 ✔   LISPTEX.PDFPAGE.TESTS::DENSE-TEXT-MATCHES-LUATEX
  0.165 ✔   LISPTEX.PDFPAGE.TESTS::EMPTY-COLORS-LEAK-TERMINAL-OUTPUT-INTO-THE-PAGE
  0.251 ✔   LISPTEX.PDFPAGE.TESTS::FATAL-ERRORS-MATCH-LUATEX
  2.001 ✔   LISPTEX.PDFPAGE.TESTS::SETMATRIX-READS-NUMBERS-LIKE-SCANF
  0.160 ✔   LISPTEX.PDFPAGE.TESTS::USER-RULES-MATCH-LUATEX
  0.196 ✔   LISPTEX.PDFPAGE.TESTS::FORMS-ARE-PLACED-LIKE-LUATEX
  0.205 ✔   LISPTEX.PDFPAGE.TESTS::RESOURCE-NAMES-CARRY-THE-UNIQUE-SUFFIX
  0.604 ✔   LISPTEX.PDFPAGE.TESTS::PAGE-SIZES-AND-ANNOTATIONS-MATCH-LUATEX
  0.008 ✔   LISPTEX.PDFPAGE.TESTS::NUMBERS-PRINT-LIKE-THE-OBJECT-WRITER
  0.009 ✔   LISPTEX.PDFPAGE.TESTS::POSITIONS-FOLLOW-THE-LIST-DIRECTION
  0.004 ✔   LISPTEX.PDFPAGE.TESTS::MALFORMED-SETMATRIX-SWALLOWS-ITS-PRINTED-WARNING
  0.016 ✔   LISPTEX.PDFPAGE.TESTS::COLOR-STACK-LIMITS
  0.010 ✔   LISPTEX.PDFPAGE.TESTS::MISUSE-SIGNALS-PDFPAGE-ERROR
  0.393 ✔   LISPTEX.PDFPAGE.TESTS::ARRAY-BREAKS-AT-LUATEX-LIMITS
  0.231 ✔   LISPTEX.PDFPAGE.TESTS::FONT-SIZES-ROUND-THROUGH-SINGLE-FLOATS
 12.166 ✔ LISPTEX.PDFPAGE.TESTS::PDFPAGE

Passed:    84
Failed:     0
Skipped:    0
```

- `positioned-material-matches-luatex`: random documents of pages and forms mixing glyphs, rules, literals in every mode, specials, save/restore, setmatrix and seven color stacks, at `decimaldigits` 2..6. Compared: stream bytes, `/Font` names in order, warning texts, the final matrix bit for bit, and the message when LuaTeX aborts.
- `dense-text-matches-luatex`: long runs of glyphs with small kerns.
- The 16 test fonts cover sizes from 1sp to 1500pt, shared resources, slant/extend/squeeze (also negative, also from the map file), line width and render mode, vertical writing, two-byte fonts with 1000 and 2048 units per em, and glyph expansion.
- The remaining tests pin single behaviours. All compare with a live LuaTeX run except direction offsets, number printing (compared with `lisptex-pdfobj`), color stack limits, misuse errors and the printed setmatrix warning (LuaTeX's bytes, checked once by hand).
- Tests skip if `luatex` is not on PATH or `LISPTEX_TEXBIN`.

Mutation check, 12 planted bugs: 11 caught. The survivor, not restoring the position when a TJ array ends, is equivalent code: that position never changes inside an array. Two bugs survived at first and led to `array-breaks-at-luatex-limits` and `font-sizes-round-through-single-floats`.

Speed: 500,000 glyphs in 0.024 s.

## Known gaps

- `setmatrix` numbers: decimal, hexadecimal and `inf` are read as `scanf` does; `nan` is rejected with the malformed-matrix warning.
- A font whose effective extend is 0 signals `pdfpage-error`; LuaTeX divides by zero.
- Warning text is not cut at LuaTeX's print buffer size.
- `transform-rectangle` does not remember the last rectangle, so `matrixrecalculate` (multi-line links) is the caller's job.
- Images: `place-xobject` takes a finished matrix and position. The rotation and scaling of `place_img` is not included, and only forms were compared with LuaTeX.
- Directions other than TLT are covered only by a unit test of `offset-position`.
