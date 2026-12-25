# m8-otf: OpenType text and math through luaotfload

Branch `w/m8-otf`, with master merged up to fix-up batch 5. Plain TeX programs that
`\input luaotfload.sty` (luaotfload 3.29 of TeX Live 2025) and load OpenType and TrueType fonts
by name and by file, in base, node and harf mode, are compared with `luatex` and `luahbtex` at
level 2: terminal, log, the octets of the DVI or PDF file and the shipped node lists
(`main.nodes` of `nodedump.lua`).

## Gate result

Run on `e696054` (the last commit that changes the engine; `17a7d77` after it changes only the tests),
level 2 against `luatex` and `luahbtex` of TeX Live 2025, one or two families per hold of the test slot
(`LISPTEX_ENGINE_FAMILIES`, `LISPTEX_ENGINE_TIMEOUT=60`, `JOBS=1`). 21 OpenType families, 6300
programs: 6300 agreed, 0 diverged, 0 timed out, 0 crashed. `OTF-COLD` is the sum of three runs of 100
different programs (`LISPTEX_OTF_SHARD`).

```
GATE OTF-BASE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-COLD: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-FALLBACK: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-HARF: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-MIXED: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-NODE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-SCRIPTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-SPACING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-MATH-DISPLAYS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-MATH-INLINE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-MATH-PARAMETERS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-MATH-STYLES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-BASE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-FALLBACK: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-HARF: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-MIXED: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-NODE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-SCRIPTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-SPACING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE OTF-PDF-MATH: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

On the same binary, at 20 programs each and with 0 diverged: `lua-node-access`, `whatsits`, `pdf-forms`,
`pdf-images`, `pdf-text`, `pdf-virtual`. The pinned programs of `tests/engine/otf-programs/` agree.

Five existing math families were run at 300 on the earlier commit `2096dc8`, because the `\delcode` fix
below touches plain math:

```
GATE MATH-INLINE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-DISPLAYS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LISTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-PARAMETERS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

Earlier runs of 300 on the way, before the fixes below: `otf-fallback` 297 agreed, 2 diverged,
1 reference killed by a signal; `otf-spacing` 293 agreed, 7 diverged; `otf-math-parameters` 299
agreed, 1 diverged; `otf-harf` 16 diverged in the first 100. The other engine families were run at
12 programs each on an earlier merge of this branch, not on `e696054`.

## What the programs are

`tests/engine/otf.lisp`, fragments in `tests/engine/otf-fragments.txt`, pinned programs in
`tests/engine/otf-programs/`. Every program names its engine in its first line
(`%% engine: luatex` or `luahbtex`); harf mode runs only as luahbtex, and lisptex is started with
`--engine=NAME`.

| family | contents |
| --- | --- |
| `otf-base` | Latin Modern, TeX Gyre and the other Latin fonts, `mode=base`, random features (liga, kern, smcp, onum, lnum, tnum, pnum, c2sc, ss01.., script, language), sizes `at`/`scaled`, by name and by file, `\showbox`, font queries from Lua |
| `otf-node` | the same in `mode=node` |
| `otf-harf` | the same in `mode=harf`, as luahbtex |
| `otf-mixed` | base, node and harf fonts in one paragraph, Lua queries (`font.getfont`, `fonts.hashes`, `luaotfload.aux.*`), callbacks |
| `otf-scripts` | Arabic (Amiri, Noto Nastaliq Urdu) right to left, Devanagari (Rajdhani), Greek with combining marks (Philokalia), in node and harf mode |
| `otf-fallback` | luaotfload fallback fonts, missing glyphs with `\tracinglostchars`, colour fonts |
| `otf-spacing` | `letterspace`, `kernfactor`, `color`, `extend`, `slant`, `embolden`, font expansion and protrusion (`\adjustspacing`, `\protrudechars`, `expansion=`, `protrusion=`) |
| `otf-errors` | missing font, unknown feature, bad feature value, bad mode, bad syntax |
| `otf-cold` | no font cache at all: the names database and the font caches are built in the run, under `--ini` |
| `otf-pdf-base`, `-node`, `-harf`, `-mixed`, `-scripts`, `-fallback`, `-spacing`, `-math` | the programs of the families above (math: the displays) with `\outputmode=1`: the octets of `main.pdf` are compared, so font embedding and subsetting (CFF and TrueType CID fonts), widths, ToUnicode maps, the colour stacks and literals of luaotfload, and the images of the bitmap colour font |
| `otf-math-inline`, `otf-math-displays`, `otf-math-styles`, `otf-math-parameters` | an OpenType math font (latinmodern-math, the TeX Gyre math fonts, the others of the flake) in families 0 to 3 with `ssty` for script sizes, set up without unicode-math (`\Umathcode`, `\Udelcode`, `\Umathchardef`, `\Uradical`, `\Umathaccent`, `tex.setmathcode` loops); the generated formulas of `tests/engine/math.lisp` (fractions, radicals, delimiters, accents, scripts, limits, `\left..\right`, styles), and the `\Umath...` parameters read back |

All families but `otf-cold` run from a format that each engine dumps itself from the lines of
`luatex.ini` (`otfplain-luatex.fmt`, `otfplain-luahbtex.fmt`), which brings a program from about
10 s to about 1.2 s. luaotfload is loaded by the program, not by the format.

DVI is the output format of the families without `pdf` in their name. In DVI mode luaotfload needs the `pre_shipout_filter`
callback that only LaTeX's `ltshipout` provides, so the preamble of the tests creates it and wraps
`\shipout` as LaTeX does. Without that every non-harf font is reported as not loadable, in LuaTeX
as well.

## Hermetic and deterministic runs

- Each run has its own cache directory `cache` in its run directory:
  `TEXMFCACHE=cache TEXMFVAR=cache`. The engines never write to a shared file.
- `OSFONTDIR=$LISPTEX_TEST_FONTS`, and the programs replace
  `luaotfload.parsers.read_fonts_conf` by a function that returns nothing, so fontconfig's
  directories of the host do not enter the names database. The database then holds the fonts of
  TeX Live and of the flake only.
- The names database (`luaotfload-names.luc`/`.lua`) and the per-font caches are built once by
  the reference engine (`warm` in `otf.lisp`, one font per run, files copied on disk) and given
  to both engines of every program as input files. Both engines therefore read the same
  database. A `luaotfload.conf` with `[db] update-live = false` keeps a program from rebuilding
  it; that file must not be there in the run that builds the database.
- `otf-cold` has none of this: both engines scan the fonts and write the database and the caches
  themselves. The caches lisptex writes are equal to LuaTeX's; the database is equal but for the
  `created` and `modified` time stamps.

## Table order

lisptex runs the Lua 5.3 C library of TeX Live itself, so `next` and `pairs` walk a table in the
order LuaTeX walks it whenever the table has the same history of insertions: array part first,
then the node vector by position. Nothing in lisptex re-implements or sorts that order. What it
has to guarantee is the history: the engine's libraries create and fill the tables they hand to
Lua (font tables, node property tables, `status`, callbacks' arguments) with the same keys in the
same order as LuaTeX's C code, which the earlier library gates check. The order of string keys
also depends on the seed Lua draws per process (`luai_makeseed`: address of a local and time), in
LuaTeX just as in lisptex; where luaotfload's output depends on that, LuaTeX differs from itself
from run to run and the harness reports the program as transient. None was seen.

## Divergences found and fixed

- Margin kerns: the glyph of a margin kern node had subtype 0 and no language data; LuaTeX makes
  it with `new_char` (subtype 1, current `\language`, `\lefthyphenmin`, `\righthyphenmin`,
  `\uchyph`). luaotfload's node mode looks at it. `src/pack/expansion.lisp`.
- Terminal order: text that Lua writes to stdout with `io.write` (luaotfload's log) and text of
  the engine came out in a different order. LuaTeX's terminal is C's `stdout`, the same `FILE`
  Lua writes to: one buffer, so both come out in the order written, at the next `fflush`
  (`update_terminal`) or when the buffer is full, and what goes to stderr in between comes out
  first. The engine's terminal is now a stream that writes with stdio (`stdio-terminal` in
  `src/engine/main.lisp`). A first attempt, flushing the terminal whenever Lua got control,
  agreed on the OpenType families but broke the order of buffered terminal text against stderr
  messages in the texlib suite (CALLBACKS 12/15, MIXED 14/15) and was taken out.
- `glyph_info` callback: called when a glyph is shown (`print_character_info`).
- Registry references: `\showbox` prints the `luaL_ref` number of Lua data in `\pdfliteral`,
  `\latelua` and user-defined whatsits (`<lua data reference 792>`); harf mode puts such
  literals into every list. The numbers now equal LuaTeX's:
  - references that only lisptex takes (`lua:lua-ref` objects, cached iterator functions) moved
    to a private table;
  - at startup the registry is brought to LuaTeX's state: 778 entries as luatex, 784 as
    luahbtex, entry one past free; with unrestricted shell escape that entry is in use (measured
    with `--ini` and with a format, with and without `--shell-escape`, `--shell-restricted`,
    `--no-shell-escape`, `--output-format=dvi`, `--draftmode`);
  - the events that take and release references in LuaTeX do so here: the result of
    `define_font` while the font is read, the cached font table, the table of exceptions of a
    language (also for the languages of a format), `tex.runtoks` with a function, Lua data of
    nodes on creation, copy and flush.
- `tex.linebreak` and the paragraph builder give the current language data to margin kerns.
- Errors of the line breaker were all reported under the module `linebreak`
  (`! error:  (linebreak): font expansion: using fonts with different limit ...`); they now keep
  their own module, here `(font expansion)`. Found with two OpenType fonts of different
  `expansion=` settings in one paragraph.
- PDF output, found by the `otf-pdf-*` families:
  - a `\pdfliteral` whose data is Lua data (a registry reference, as harf mode makes them)
    had no way into the page stream and stopped the shipout with a Lisp error;
  - characters that a font table marks `used` (luaotfload's harf mode does that for every
    shaped glyph in `finish_pdffile`, through `font.addcharacters`) now enter the subset, the
    widths and the ToUnicode map, as in LuaTeX where that mark is the backend's own;
  - a TrueType subset without glyphs ended lisptex with a Lisp error; it is LuaTeX's fatal
    error `(type 2): there are no glyphs in the subset`;
  - `PTEX.FullBanner` said LuaTeX when running as luahbtex.
- `\delcode` with a negative value: LuaTeX does not store "no delimiter" but takes the number
  apart with C's division and remainder and cuts the pieces to the bit fields, so
  `\delcode`\[=-1` reads back as 2100991. Not an OpenType matter; the math parameter family
  found it.

## The fontloader library

Not added. luaotfload 3.29 does not call it (its own loader reads OpenType files in Lua), and no
test needs it. `fontloader` is nil in lisptex and a table in LuaTeX; a program that tests for it
sees the difference.

## Outside the owned paths

- `lisptex-engine.asd`: `otf` added to the test system.
- `src/pack/expansion.lisp`, `src/pack/package.lisp`: `*character-language-data*` for margin
  kern glyphs.
- `src/hyph/language.lisp`, `src/hyph/package.lisp`: `*exception-table-hook*`, called when a
  language gets or loses its table of exceptions; `language-table-languages` exported.
- `src/engine/lua.lisp`, `nodelua.lisp`, `paragraph.lisp`, `main.lisp`, `dump.lisp`,
  `assign.lisp`: terminal flush on entry to Lua, `glyph_info`, language data for margin kerns,
  registry start state and references, module of line breaker errors, negative `\delcode`.
  m6-latex was told of the changes to shared files.
- `src/linebreak/package.lisp`: readers of `linebreak-error` exported.
- `src/engine/pdf.lisp`, `src/pdfbackend/host.lisp`, `fonts.lisp`, `wide-fonts.lisp`,
  `package.lisp`, `src/pdffont-sfnt/tt-glyf.lisp`: the four PDF fixes above
  (`pb:marked-characters` is a new generic function of the backend's host).

## Gaps

- A bitmap colour font (`notocoloremoji-subset.ttf`, CBDT) in harf mode is tested with PDF
  output only. In DVI mode luahbtex warns that `img.scan` is not allowed, and in one program of
  300 it was killed by a signal, so the DVI generators give that font node mode.
- PDF streams are compared uncompressed (`compresslevel=0`, `objcompresslevel=0`) in the
  `otf-pdf-*` families; compressed output of the same documents is not tested here (the `pdf-*`
  families of m9 test compression with other fonts).
- LuaTeX itself does not terminate for `mode=base` with `+aalt` on the TeX Gyre fonts, and for
  `mode=base` with `+onum` and `+lnum` together (a cycle of substitutions built as ligatures).
  lisptex loops in the same way. The generators leave these out.
- No CJK font and no variable font in the flake; none tested. Scripts tested are Latin, Greek,
  Arabic and Devanagari.
- The start state of the registry is measured for luatex and luahbtex 1.22 without `--lua=FILE`
  and without `--luaonly`; a startup script that takes references is not modelled beyond
  running after the same start state.
- Reference numbers of PDF backend objects (`pdf.immediateobj` and friends, `img`) belong to
  m9-enginepdf and are not checked here.
- lisptex needs about 2 s of CPU to read plain, etex and the Unicode data under `--ini` where
  LuaTeX needs 0.35 s; with a format a warm program takes about 1.2 s against 0.6 s.
- Jobs of the test slot were killed by systemd-oomd several times (memory pressure of the
  `agentjobs` slice from other sessions, swap full). The runner waits for the pressure to fall
  and repeats a killed chunk; no result above comes from a partial run.
