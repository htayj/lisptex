# Module report: `m7-fontlib` (`lisptex-fontlib`)

LuaTeX 1.22.0's Lua interface to fonts (`font/luafont.c`, `lua/lfontlib.c`, the parts of
`font/texfont.c`, `font/dofont.c`, `font/vfovf.c` they need) on lisptex-fonts, lisptex-lua and
lisptex-nodelib. It does not depend on the engine.

## What exists

lisptex-fonts gained `src/fonts/texfont.lisp`:

- `texfont` includes `font` and has the rest of LuaTeX's `texfont` record; `char-info` includes
  `metric` and has the rest of `charinfo`. Both therefore work wherever a font of `load-tfm` does.
  Characters stay in the hash table of the font (sparse). `complete-font` turns a font of `load-tfm`
  into a texfont.
- `copy-texfont-data` (`\copyfont`), `letter-space-font` (`\letterspacefont`), `remove-ligatures`,
  `set-expand-limits`, `fix-expand-value`, `tag-code`, `set-tag-code`.
- Packets of virtual characters from VF files and from Lua are in the same vocabulary,
  the one lisptex-shipout reads.
- `find-char` honours `bc` and `ec`, as `char_exists` does. VF warnings carry LuaTeX's text.

`lisptex-fontlib` (`src/fontlib/`):

| File | Contents |
|---|---|
| `table.lisp` | `font-table`, the font numbers, and the generic functions the engine implements |
| `access.lisp` | reading and writing Lua tables, text <-> octets |
| `load.lisp` | `load-font` (do_define_font), fonts of virtual fonts, packets of VF files |
| `read.lisp`, `packets.lisp` | `font-from-lua`, `characters-from-lua` |
| `write.lisp`, `vf-table.lisp` | `push-font` (font_to_lua), the table of `font.read_vf` |
| `library.lisp` | all names of the Lua table `font`, and `font.fonts` |
| `uses.lisp` | methods for lisptex-pack and lisptex-math, `font-details` for lisptex-pdfbackend, `shaper-font` for lisptex-shape, `virtual-packet` for lisptex-shipout |

## Engine integration

Subclass `font-table`, and let it replace `engine-font-table` and the vector of `efont`s in
`src/engine/fonts.lisp`. Font 0 is made by the class.

    (defclass engine-font-table (fontlib:font-table) ())
    (setf font-table (make-instance 'engine-font-table :node-library node-library))
    (fontlib:open-font-library font-table lua-state)       ; after open-node-library
    (pack:make-packer :fonts font-table)
    (shape:make-shaper :find-font (fontlib:shaper-font font-table)
                       :hyphen-char (lambda (f) (fontlib:hyphen-char font-table f)))

A math state takes the same object as its font set.

Generic functions to implement:

| Function | What the engine does |
|---|---|
| `current-font`, `(setf current-font)` | `\cur_font` in eqtb; the setter as the font's control sequence would |
| `named-font table octets` | the font a control sequence selects, NIL if it is not one (`font.id`) |
| `default-hyphen-char`, `default-skew-char` | the two integer parameters |
| `read-font-data table kind name` | octets of the TFM/OFM (`:metrics`) or VF/OVF (`:virtual`) file, through `find_font_file`, `read_font_file`, `find_vf_file`, `read_vf_file` and kpathsea |
| `font-warning table tag message`, `font-notice` | `normal_warning`, `print_nlp` |
| `font-fatal-error table tag message` | `normal_error`; must not return |
| `report-oversized-font`, `report-unloadable-font` | the two TeX errors |
| `run-define-font-callback table name size id` | runs `define_font`; `:none`, `:disabled`, NIL after a failure, or T with the result on the Lua stack |
| `dvi-output-p` | `\outputmode` is DVI |

Calls to make:

- `\font`: `(load-font table name size)` returns the number, or 0 when the engine must report the font
  as not loadable. It runs the callback, sets `\hyphenchar` and `\skewchar`, and loads virtual packets.
- `\copyfont`: `copy-font`; `\letterspacefont`: `letter-space`.
- `scan_font_ident`: `mark-font-touched`. The back end, at the first character: `mark-font-used`. Lua may
  change neither kind of font (`font.frozen`).
- `\fontdimen`: `fonts:font-param`, `fonts:set-param`, `fonts:set-param-count` on `(find-texfont table id)`.
- `\lpcode`, `\rpcode`, `\efcode`: `char-info-left-protrusion`, `-right-protrusion`, `-expansion-factor`;
  `\tagcode`: `fonts:tag-code`, `fonts:set-tag-code`. `\expandglyphsinfont`: `fonts:set-expand-limits`.
- `tex.definefont`: the font's control sequence is the engine's; the library has no part in it.
- Shipout: the host's `char-packet` is `virtual-packet`. Besides the commands of VF files there may be
  `(:pdf mode octets)`, `(:pdf-mode mode)`, `(:node node)`, `(:lua ref)`, `(:image ref)`, `(:scale f)`.
  `(:lua ref)` is run with `call-packet-function`; the refs are registry references.
- PDF back end: `font-details-of` is `(font-details table id)`.
- Before the Lua state closes: `close-font-library`.

## Behaviour of LuaTeX that is reproduced on purpose

- A table whose `characters` is empty: warning "has no characters", and `font.getfont` then returns the
  table of characters, not the font.
- `font.fonts[i] = t` is an error, because `setfont` gets the table as its first argument.
- `font.define` with something other than a table keeps the font number it took.
- `font.id` of an unknown name is -1.
- A numeric mode in `{ 'pdf', mode, text }` outside of the known ones becomes `origin`; so does an unknown word.
- 0xD7FF counts as a surrogate in `tounicode`.
- `addcharacters` adds math kerns to those a character has, and clears its name, tounicode, kerns,
  ligatures, variants and packet even if the new value is not a table.
- `setfont` hides characters outside of the new range. Later writes to them go to the character that
  stands for missing ones, whose dimensions the packer then uses. This includes packets: they do not
  appear when a later `setfont` widens the range again.
- Packets of `\letterspacefont` hold scaled points where fix words belong. `\copyfont` of a font with
  `lua` or `scale` commands ends the run ("vf: invalid DVI command (1)").
- `font.read_vf` gives the checksum with a sign and character widths as fix words.

## Known gaps

- The Lua table `vf`, which code of `lua` commands may call during shipout, is not part of this
  library. It belongs to the shipout host.
- The name and position in "bad argument" messages differ when Lua makes a tail call
  (`return font.define(x)`): the binding in lisptex-lua puts a Lua function around each library
  function. LuaTeX prints `case:1: bad argument #-1 to 'define'`, we print
  `bad argument #-1 to 'font.define'`.
- `font.read_vf` of a file that overflows the stack of 100 entries reports through `font-fatal-error` with
  the tag `overflow`; the engine should print "TeX capacity exceeded, sorry [virtual font stack size=100]."
- Inputs that make LuaTeX read or write outside of its memory are not compared: numbers outside of the
  word tables for `type`, `format`, `embedding`, `writingmode`, `identity`; a font with `fullname` but no `name`;
  empty strings in `pdf` and `special`; `{ 'font', 0 }` before `char`; math constants from 63 on;
  `scale` in `getcopy`; negative font numbers.
- The order of warnings about several bad characters depends on Lua's hash seed. The tests compare
  such runs as sets.
- `\copyfont`, `\letterspacefont` and `fix-expand-value` have unit tests with expected values from the source, not
  a comparison with luatex: that takes the engine's primitives.
- TeX Live here has no OFM files, so `font.read_tfm` of OFM files is not compared (the test is skipped).

Wishes for other modules: lisptex-nodelib could export `type-error-name`, `octets-argument` and
`check-node`, and lisptex-math `extensible-parts`; they are used with `::`. `type-error-name` gives the wrong type for a
negative index, because it pushes values before it reads the type; the library passes positive ones.

## Tests

    agent-job -- nix develop -c make test JOBS=1 SYSTEMS="lisptex-fontlib"

Random programs define fonts (traditional, wide, math, virtual, partly malformed), change them with
`setfont`, `addcharacters` and `setexpansion` (one kind of program does so to a single font again and again),
and set glyph runs with `node.ligaturing`, `node.kerning` and
`node.hpack`. luatex and a Lua state with our libraries run each program; all output, warnings and error
messages must be equal. Other tests compare `read_tfm` and `read_vf` for fonts of TeX Live and damaged VF
files, fixed programs, the formulas of lisptex-math's own suite with its table fonts defined through
`font.define`, and PDF files with wide and virtual fonts from Lua.

`FONTLIB_TRIALS` (150) is the number of programs per kind of font, `FONTLIB_SEED` repeats a run,
`FONTLIB_REAL` (40) is the number of files. A failure prints its seed and a shrunk program.

On the branch with master merged in:

    === summary ===
    PASS      lisptex-fonts               4s
    PASS      lisptex-pack                6s
    PASS      lisptex-shape              36s
    PASS      lisptex-math                9s
    PASS      lisptex-nodelib            35s
    PASS      lisptex-shipout             8s
    PASS      lisptex-pdfbackend          7s
    PASS      lisptex-engine              4s
    PASS      lisptex-fontlib            20s

`FONTLIB_TRIALS=2000` with `FONTLIB_SEED` 533273, 1, 22, 333, 4444 and 55555 compared 60000 programs (five
kinds, 10000 per seed) without a difference.

Which fields `setfont` and `addcharacters` reset on characters a font has was found by comparing 149 programs
with luatex, one field at a time, not by reading the source again.
