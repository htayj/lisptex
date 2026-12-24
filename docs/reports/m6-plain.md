# m6-plain: plain TeX on the engine, `\dump` and format files

Branch `w/m6-plain`, master merged at `48b02f1` (MetaPost, luaharfbuzz, the complete command line,
engine fonts through `lisptex-fontlib`, parity level 3 and the corpus).

`lisptex --ini plain.tex` gives the terminal and the log of `luatex --ini plain.tex`. Plain TeX
documents agree at level 1, DVI octets included, and a set of multi-page samples at level 2.
`\dump` writes a format file of lisptex's own and `--fmt=NAME` (or `&NAME` on the first line)
loads it; documents run from the format agree with `luatex --fmt=plain` in the same way.

## Gate result

Level 1 against LuaTeX 1.22.0, 300 generated programs per family, fixed seed, DVI files compared
octet by octet. `NAME` reads `plain.tex` under `--ini`; `NAME-FMT` runs the same generator with
`--fmt=plain`, each engine loading the format it dumped itself.

```
GATE PLAIN-TEXT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TEXT-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-MATH: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-MATH-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TABLES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TABLES-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-INSERTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-INSERTS-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-PAGES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-PAGES-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-LISTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-LISTS-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-ERRORS-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TRACING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TRACING-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE DUMP-LOAD-ROUNDTRIP: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

Earlier families and the font families, 100 programs each:

```
GATE MACROS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE CONDITIONALS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE EXPRESSIONS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE REGISTERS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE CSNAMES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE GROUPS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE TOKEN-LISTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FILES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MIXED: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE HBOX-MATERIAL: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE VBOX-MATERIAL: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PARAGRAPHS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE HYPHENATION: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE UNBOXING: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE LUA-NODE-ACCESS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE NODE-CALLBACKS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE HALIGN: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE VALIGN: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PERIODIC-PREAMBLES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-ERRORS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-CELLS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-MACROS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE ALIGN-CALLBACKS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PAGE-BREAKING: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE INSERTIONS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MARKS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE OUTPUT-ROUTINES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE WHATSITS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PAGE-TRACING: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-PAGES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-INLINE: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-PARAMETERS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-DISPLAYS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-ALIGNMENTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-ERRORS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-MACROS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LISTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MATH-LUA: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FONT-QUERIES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE LUA-FONTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FONT-COPIES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE VIRTUAL-FONTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FONT-EXPANSION: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FONT-ERRORS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
```

All lines are from merge commit `a8bf1ae` (master `48b02f1` merged). 61 families, 0 diverged, 0 timed
out, 0 crashed. Before that merge the 38 earlier families had run at 300 on `12dc0ea`: 0 diverged,
with `HBOX-MATERIAL crashed=2` and `PAGE-TRACING timed-out=1` as on master then; neither shows at
100 on the merged code.

The pair `plain-tracing`, `plain-tracing-fmt` was first run as one chunk, which the job limit
killed (exit 137) after one lisptex run had timed out. That program agrees when run by hand
(0.4 s). The two families were run again as separate chunks; those are the lines above.

After the gate two more changes went in: command line parameters are applied again after a
format is loaded (for the corpus, below; `ae94995`), and the input stack has its limit (found by
the main suite, see step 2; `70aad4a`). They were not put through the whole gate. Run on the code of
`70aad4a`: the engine tests (188 passed, with the tests of both changes), and at 100 programs each

```
GATE MACROS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE CONDITIONALS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE CSNAMES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE TOKEN-LISTS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE FILES: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE MIXED: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TEXT: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TEXT-FMT: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-ERRORS: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-ERRORS-FMT: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
GATE PLAIN-TRACING: programs=100 agreed=100 transient=0 diverged=0 timed-out=0 crashed=0
```

Other suites: `lisptex` 219 and `lisptex-tokens` 129 passed on `70aad4a`; `lisptex-arith` 84,
`lisptex-page` 82, `lisptex-linebreak` 48, `lisptex-pack` 54 passed on `a8bf1ae`; none failed.
Two runs of the `lisptex` suite before the stack limit did not pass: one was killed by the job
limit while both engines timed out on a trivial program (the host had a load of 25 and no free
swap), one failed on the recursive `\everypar`.

### Corpus

`scripts/test/corpus.sh --tag=plain`, with `LISPTEX_FORMATS` naming a directory that holds
`luatex.fmt` dumped by `lisptex --ini luatex.ini` (the corpus runs lisptex with `--fmt=luatex`
and does not make that format itself):

```
document                          format       g passes pages  ref s subj s  verdict
plain/story.tex                   luatex       1      1     1    0.1    0.2  different: exit status, terminal, main.log, main.pdf
plain/story.tex (dvi)             luatex       1      1     1    0.1    0.2  identical
plain/story.tex (dvi, ini-plain)  ini-plain    1      1     1    0.1    0.2  identical
plain/math.tex                    luatex       1      1     1    0.1    0.8  different: exit status, terminal, main.log, main.pdf
plain/math.tex (dvi)              luatex       1      1     1    0.1    0.7  identical
plain/math.tex (dvi, ini-plain)   ini-plain    1      1     1    0.1    0.2  identical
plain/tables.tex                  luatex       1      1     1    0.1    0.9  different: exit status, terminal, main.log, main.pdf
plain/tables.tex (dvi)            luatex       1      1     1    0.1    0.8  identical
plain/tables.tex (dvi, ini-plain) ini-plain    1      1     1    0.1    0.2  identical
plain/pages.tex                   luatex       1      1     6    0.1    0.5  different: exit status, terminal, main.log, main.pdf
plain/pages.tex (dvi)             luatex       1      1     6    0.1    0.4  identical
plain/pages.tex (dvi, ini-plain)  ini-plain    1      1     6    0.1    0.2  identical
```

8 of 12 clean: every DVI entry. The four PDF entries need the PDF backend
(`! lisptex: PDF output is not implemented yet.`). Without a `luatex.fmt` for lisptex the four
`luatex` DVI entries stop at `I can't find the format file`. With it they first failed too:
`luatex.ini` sets `\outputmode=1`, and `--output-format=dvi` was applied before the format was
loaded and so lost. LuaTeX sets `output_mode_par` and `draft_mode_par` from the command line
after `load_fmt_file`; `job-after-format` now lets `lisptex.main` do the same (test
`format-and-output-format`: a format dumped with `\outputmode=1`, run with and without
`--output-format=dvi` and `--draftmode`).

## Step 1: `--ini` with the plain files

| Input | Result |
|---|---|
| `plain.tex \end` (with `hyphen.tex` and the 50 font preloads) | terminal and log identical; this held before any change |
| `plain.tex`, then `\show` of each of the 870 control sequences named in `plain.tex`, `\showthe` of font, code and token parameters, a paragraph with accents and `\showhyphens` | identical after the `em`/`ex` fix below (6,000 log lines) |
| `plain.tex \dump` | identical but for the two statistics lines (see step 3) |
| `luatex.ini` (`luatexconfig.tex`, `pdftexconfig.tex`, `luatexiniconfig.tex`, `load-unicode-data.tex`, `etex.src`, `\dump`) | identical up to the end of the dump, where two things remain: the statistics lines, and the PDF backend's `warning  (pdf backend): no pages of output.` with its `PDF statistics` block, for which lisptex prints `No pages of output.` (`luatex.ini` selects PDF output) |

Divergences found and fixed on the way:

- **`em` and `ex`** were 0 in `scan_dimen`. They are now the quad and the x-height of the current
  font (`current-font-unit`). Plain's `\c` tests `\ht0=1ex`, which is how it showed.
- **`\pdfvariable`** was a stub that left its keyword to be typeset. It now scans the keyword and
  puts back the internal integer, dimension or token list as `do_variable_pdf` does; an unknown
  keyword gives the `pdf backend` warning. `\pdfvariable majorversion` starts at 1.
  `\dvivariable` warns, as in LuaTeX.

No primitive was missing for `plain.tex` itself.

## Step 2: documents

Generated families (`tests/engine/plain.lisp`, fragments in `tests/engine/plain-fragments.txt`).
A program is a whole document: `\input plain` (or the format), node memory reserved as in
`pages.lisp`, page dimensions for three programs in four (`\vsize` 12 to 25pc), parameter
fragments, then 4 to 40 paragraphs, each a fragment followed by up to two sentences, then `\bye`.
One program in six sets `\tracingoutput=1`, so the log shows every shipped page.

| Family | Fragments |
|---|---|
| `plain-text` | 100: fonts, the accents and special letters, `\centerline` and relatives, `\narrower`, `\hang`, `\raggedright`, `\obeylines`, skips and breaks, `\underbar`, rules, leaders, `\newcount` and the other allocators, `\loop`, `em`/`ex`, marks, `\eject`, `\showlists` |
| `plain-math` | 70: `\over` and the other fractions, `\sqrt`, `\root`, operators with limits, all Greek and symbol names, `\matrix`, `\pmatrix`, `\bordermatrix`, `\eqalign`, `\eqalignno`, `\leqalignno`, `\cases`, `\displaylines`, `\eqno`, `\leqno`, `\left` and the `\big` family, accents, `\overbrace`, `\buildrel`, `\mathpalette`, `\mathchoice`, alignments in displays |
| `plain-tables` | 33: `\halign` with `to` and `spread`, rules and struts, `\multispan`, `\hidewidth`, `\omit`, `\span`, `\noalign`, periodic preambles, `\valign`, `\settabs` by count and by sample line, `\+`, `\cleartabs` |
| `plain-inserts` | 38: `\footnote`, `\vfootnote`, `\topinsert`, `\midinsert`, `\pageinsert`, raw `\insert`, notes in notes, in boxes and in displays, `\holdinginserts`, the parameters of `\footins` and `\topins`, `\footnoterule` |
| `plain-pages` | half of the atoms are parameters (91: page size, offsets, `\magnification`, `\headline`, `\footline` with `\folio` and marks, `\pageno` positive and negative, `\raggedbottom`, five output routines built on `\plainoutput`, penalties, tracing); body from text, inserts, lists, math |
| `plain-lists` | 34: `\item`, `\itemitem`, `\beginsection`, `\proclaim`, `\textindent`, `\hang`, bibliography-like entries |
| `plain-errors` | 326 faulty inputs in plain macros and primitives (runaway arguments, misplaced alignment and math material, `\outer` misuse, wrong magnification, overflow, bad `\output`, bad head and foot lines, missing files, `\errorstopmode` through `\tracingall`), mixed with sound text, math, tables and inserts |
| `plain-tracing` | 66: `{\tracingall …}` around small pieces of each kind, the single tracing parameters, `\showbox` of plain constructions, `\showlists`, `\show` of plain macros; every second program has `\tracingoutput=1` |

Pinned programs: `tests/engine/programs/plain-document.tex` and `plain-errors.tex`.

Level 2 (`scripts/test/diff.sh --level=2`, all clean: exit code, terminal, log, DVI, node dump
and written files):

| Sample | Content |
|---|---|
| `harness/samples/plain-story.tex` | `story.tex` of The TeXbook, twice |
| `harness/samples/plain-gentle.tex` | five pages in the manner of a first plain manual: text, accents, lists, `\settabs`, `\halign`, displays, footnotes on every page, `\topinsert`, `\midinsert`, `\pageinsert`, running head from marks |
| `harness/samples/plain-manmac.tex` | `manmac.tex` (the macros of The TeXbook): chapter opening, dangerous bends, exercises with `answers.tex`, verbatim, syntax rules, index entries to `index.tex` |
| `harness/samples/plain-fp.tex` | `fp.tex`: fixed point arithmetic by macro expansion |

TeX Live inputs run with `luatex --ini` and plain, at level 2:

| Input | Result |
|---|---|
| `story.tex` | clean (sample above) |
| `manmac.tex` | clean (sample above) |
| `fp.tex` | clean (sample above) |
| `amssym.def`, `amssym.tex` with msam/msbm symbols in formulas | clean |
| `gkpmac.tex` (Concrete Mathematics), with its `.ans`, `.bnx`, `.grf`, `.inx`, `.ref` files | clean |
| `letterformat.tex`, a letter with label | clean |
| `picmac.tex`, a picture with lines and a vector | clean |
| `webmac.tex`, two modules and `CONTENTS.tex` | clean |
| 31 Computer Modern, `manfnt` and `logo10` fonts in one document | clean |
| `tikz.tex` | diverges: under LuaTeX pgf loads `pgfsys-luatex.def`, which uses `\pdfextension obj` and `\pdffeedback`; PDF output is out of scope |
| `testfont.tex`, `fontchart.tex` | not run: both read the terminal |
| `gentle.tex`, `texbook.tex` | not in TeX Live; `plain-gentle.tex` and `plain-manmac.tex` stand in |

Divergences the families found, all fixed in `src/engine`:

- **Lost characters at shipout.** LuaTeX reports a glyph the font does not have when the page is
  shipped (`output_one_char`), through `glyph_not_found` or `char_warning`. The engine's ship
  host had no method for it. Plain sets `\tracinglostchars=1`, so text in `\nullfont` showed it.
- **`\ETC.`** `show_eqtb` prints at most 32 characters of a macro or token list
  (`{restoring \next=macro:->\bgroup \aftergroup \@foot \let \ETC.}`). The engine ignored the
  limit that `lisptex-eqtb` passes. This also closes the `\tracingassigns` gap of
  `m5-mathmode.md` (`{into \output={…}}`).
- **Negation of −2³¹.** `\romannumeral-\pageno` after `\count0` has wrapped: C keeps −2³¹, the
  engine made +2³¹ and two million `m`. `scan_int` and `negate_cur_val` now wrap.
- **Used fonts.** LuaTeX marks a font as used when a glyph of it reaches the DVI file
  (`dvi_place_glyph`), and from then on `\fontdimen` beyond the font's count is an error, after
  which the parameters grow all the same. `\fontdimen 99\tenrm=1pt` after the first page went
  through without the error. The fix made here gave way to the font table of `lisptex-fontlib`
  when master was merged; the pinned program `plain-used-fonts.tex` stays and agrees.
- **The blank after a forbidden `\outer` token.** `check_outer_validity` turns the token into a
  blank. When the token came from a token list, `get_next_tokenlist` then takes `cur_chr` from
  `equiv(cur_cs)` with `cur_cs` cleared, so the blank is character 0 and prints as `^^@`
  (`\message` without braces that runs into `\bye` twice: once skipped by a conditional, once
  read). Same pinned program.
- **Badness of an overflowed total.** A page total past 2³¹ wraps in C, and `badness` is then
  called with a negative excess; its products wrap as well. `lisptex.arith:badness` took only
  non-negative scaled values and stopped the run with a type error, where LuaTeX goes on (in the
  case found, into a loop that both engines now share for the first 28 MB of terminal output).
  It now takes 32-bit integers and wraps as C does. Fixed in `src/arith`, pinned in
  `tests/arith/pinned.lisp`.
- **Input stack size.** lisptex had no limit on the input stack. A token list that starts itself
  again before it ends (`\everypar={a\par $ }`, a macro that calls itself before its last token)
  ran until the timeout, where LuaTeX stops with
  `TeX capacity exceeded, sorry [input stack size=10000]`. The main suite's generated assignments
  found it (one run in three or so, depending on the seed). `push-level` of `lisptex-tokens` now
  reports a full stack through `tokenizer-error`, and the engine answers with `overflow`. Test
  `input-stack-size` in `tests/engine/plain.lisp` (three programs that print a counter up to the
  overflow, so the level at which each engine stops is compared), and
  `input-stack-is-full-past-its-size` in `tests/tokens/stack-tests.lisp`.
- **Fragments that never end.** Two fragments of `plain-errors` redefined `\par` outside a group
  and two set `\headline` or `\output` to something that never ships a page; both engines then
  loop or write hundreds of megabytes. They are bounded now (a group, a real `\shipout`).
- **Errors of several lines from `lisptex-eqtb`** (`Incompatible magnification (…);` and its
  second line) were printed as one string with a newline in it, so the line length was counted
  wrongly. `host-error` prints each line with `tprint_nl`.

## `--file-line-error`

Asked for by the lead during this work. The printer had the style but the engine's host had no
`file-line` method. Now `--file-line-error` and
`--file-line-error-style` begin an error with the name and line of the innermost file opened by
`\input` (`print_file_line`: a `\scantokens` or `\read` level is passed over, the terminal
gives `! `), and the log says ` file:line:error style messages enabled.`
`--no-file-line-error` also turns the style on: LuaTeX stores −1 for it and tests for non-zero.
Test `file-line-error` in `tests/engine/plain.lisp`: two programs (primitives only, and plain
macros), each with errors in the main file, in an `\input` file, in `\scantokens`, in a macro,
from `\errmessage`, from Lua and at the end of the run, under three option sets; all six runs
agree at level 1.

## Recorder and the merge of the new command line

Asked for by the lead after the merge of master's command line. `--fmt` is parsed in
`src/main/options.lisp` of master and passed to the engine in `make-job`; the option table of
this branch gave way to master's, which has the `file-line-error` options too.
`*traces-stop-at-limit*` in `tests/main/differential.lisp` is true. The workaround for the
frozen `\right` in `math-left-right` is gone, since `lisptex-eqtb` now defines it as LuaTeX does.

With `--recorder` the engine records what it opens, through the functions that `lisptex.main`
puts into the kpse instance: `\input` and `\openin` files under the name they were found by
(not when `open_read_file` supplies the lines), the log, `\openout` files, TFM files, the DVI
file, and a format file read or written. Output names carry the output directory as
`luatex_open_output` writes them. Test `recorded-files` in `tests/engine/plain.lisp`: three
programs (primitives with `\openin`, immediate and delayed `\openout`, fonts found and not
found, two pages; a plain document with a footnote and a `\write`; a plain `\dump`), `main.fls`
of both engines equal line for line once the run directory is masked. The format read by
`--fmt` is recorded too, but not compared, since each engine reads its own file.

## Step 3: `\dump` and format files

`src/engine/dump.lisp` (new).

- **The file** is lisptex's own: two words (magic `LTXM`, version), then one object graph. The
  serializer follows structures, standard objects, lists, vectors, specialized arrays and hash
  tables by their slots and elements, keeps shared and circular structure, and writes vectors as
  runs, so it knows nothing of what the other modules keep in their structures. A class is
  written once with its slot names and found by name when loading.
- **What is written**: the table of equivalents with the hash and all code tables, the catcode
  store of the tokenizer, the languages with patterns and exceptions, the fonts of the font table
  (each `texfont` by number; the table itself is not a root, since it holds the Lua state), the `\lccode`s the hyphenator has seen, the Lua bytecode
  registers, `\interactionmode`, the format identifier and name, the highest attribute and mark
  class in use. These objects stay the ones the loading process made: their contents are read
  into them, so the packer, the shaper and the tokenizer need not be told.
- **What is not**: the Lua state (LuaTeX does not keep it either; only `lua.bytecode`), callbacks,
  open files, the page and the nest (empty at `\dump`).
- **`\dump`** (`store-format-file`): `You can't dump inside a group`, the `pre_dump` callback,
  `Beginning to dump on file NAME.fmt`, the identifier ` (format=NAME YEAR.MONTH.DAY)`, the count
  of multiletter control sequences, a `\font\name=file` line for each font and the count of
  preloaded fonts, then `\tracingstats` is cleared. Outside `--ini`:
  `(\dump is performed only by INITEX)`.
- **Loading** (`open-format`, `restore-format`): `--fmt=NAME`, or `&NAME` at the start of the
  first line (also under `--ini`, as in LuaTeX). Without `--ini` and without `--fmt` the format
  is `lisptex.fmt`. The file is looked for in the working directory and then in the directories
  of `LISPTEX_FORMATS` (separated by colons). kpathsea's `TEXFORMATS` is not consulted, since a
  LuaTeX format of the same name would be found there. Messages as in LuaTeX:
  `Sorry, I can't find the format …; will try …`, `I can't find the format file …!`,
  `(Fatal format file error; I'm stymied)`; `LISPTEX_FORMAT_DEBUG=1` adds the reason on standard
  error. After loading, the date and time are set again, the interaction mode of the format
  applies unless the command line gave one, `\everyjob` runs, and `\formatname` gives the name.

Lines of a dump that cannot agree, because they count LuaTeX's string pool and memory words:

```
1786 strings using 6934 bytes
64581 memory locations dumped; current usage is 149&5096
```

lisptex prints lines of the same shape with numbers of its own: the control sequence names in
the hash table and their octets, and the octets of the format with `0&0`:

```
1029 strings using 6890 bytes
817168 memory locations dumped; current usage is 0&0
```

Every other line of `plain.tex \dump` is identical (test `plain-dump-transcript`, which drops
lines containing ` strings using ` and ` memory locations dumped; current usage is `). The
harness does not mask these two lines, so a generated program must not dump; `\dump` was taken
out of `plain-errors` for this.

Tests:

- `NAME-FMT` for each of the eight families, see the gate.
- `dump-load-roundtrip`: a program is up to ten pieces of state, each with the TeX that shows
  it (71 kinds, section `roundtrip`). Both engines read `plain.tex` and the pieces and dump;
  then both load their format and run the showing halves, and those runs are compared at level
  1. Covered: count, dimen, skip, muskip and toks registers, macros (`\long`, `\outer`, `\edef`,
  delimited parameters), `\let`, `\chardef` and the other `…def`s, `\csname` names with spaces
  and punctuation, active characters, `\catcode`, `\lccode`, `\uccode`, `\sfcode`, `\mathcode`,
  `\delcode`, new fonts at sizes, `\fontdimen` (also beyond the font's count, and of
  `\nullfont`), `\hyphenchar`, `\skewchar`, family fonts, the current font, patterns for a new
  language, `\hyphenation`, hyphen minima, `\everyjob` (set and extended), Lua bytecode
  registers (set, cleared, called), a Lua global (lost in both engines),
  `tex.enableprimitives` with and without prefix, box registers with paragraphs and formulas,
  plain's allocation counters, parameters, `\output`, `\headline`, `\parshape`, `\escapechar`,
  `\pageno`, `\mag`, `\year` (reset on loading), `\scrollmode`, catcode tables, attributes,
  `token.set_macro`, marks, redefined plain macros, insertion parameters.
- `format-serializer`: generated nested data comes back `equalp`; shared and circular structure,
  specialized arrays, fill pointers, floats, symbols and externals come back as they were.

Timings, mean of 10 runs, wall clock, on the loaded test host:

| Run | luatex | lisptex |
|---|---|---|
| `--ini '\end'` (start and stop) | 36 ms | 93 ms |
| `--ini plain.tex '\dump'` | 76 ms | 200 ms |
| `--ini`, `\input plain \end` | 52 ms | 170 ms |
| `--fmt=plain`, empty document | 54 ms | 114 ms |
| `--ini`, `plain-gentle.tex` (5 pages) | 57 ms | 192 ms |
| `--fmt=plain`, `plain-gentle.tex` without its first line | 57 ms | 173 ms |

Loading the plain format costs lisptex about 21 ms over starting and stopping (114 − 93), and
LuaTeX 18 ms (54 − 36); reading `plain.tex` instead costs 77 ms and 16 ms. The format therefore
saves lisptex about 55 ms per run. What separates the engines on an empty document is the start
of the process (93 against 36 ms), not the format. The table is from the merged code; before
the merge of the font library the same script gave 76, 160, 134, 95 ms for the first four
lisptex rows and 30, 65, 48, 49 ms for LuaTeX, on a host running other jobs, so read the numbers
to about ±10 ms and the lisptex rows as some 15 to 35 ms slower than before that merge. The
format is loaded into an engine that has first built the INITEX tables, which a loader that
skips that step could save. The plain format is 917 kB (LuaTeX's 345 kB, gzipped).

## Exported API

`lisptex.engine` exports `job-format` (the format named by `--fmt`), `job-after-format` (a function
called once the format is loaded, or at that point of an `--ini` run) and `job-file-line-error`;
`lisptex.main` fills the first from `options-format` and the second with `apply-parameter-options`. The third is not used by `lisptex.main`,
which sets the printer's flag itself.

## Edits to existing files

| File | Edit |
|---|---|
| `lisptex-engine.asd` | `(:file "dump")` after `main`; the test system loads `plain` |
| `src/engine/main.lisp` | `job` slot `format`; `\pdfvariable majorversion` starts at 1; `final-cleanup` dumps or prints the INITEX message; `start-terminal-line` skips the `&NAME` prefix; `run-job` calls `open-format` |
| `src/engine/state.lisp` | engine slot `format-name` |
| `src/engine/convert.lisp` | `\formatname`; `\pdfvariable` and `\dvivariable` |
| `src/engine/scan.lisp` | `em`, `ex`; wrapping negation |
| `src/engine/print.lisp` | `host-error` by lines; `host-print-token-list` honours its limit |
| `src/engine/shipout.lisp` | the DVI file is recorded |
| `src/engine/errors.lisp` | `pr:file-line`; the log and `\openout` files are recorded |
| `src/engine/input.lisp` | `record-input`, `record-output`; `get-next` notes whether the token came from a list |
| `src/engine/lua.lisp` | `open-read-source` records the file |
| `src/engine/fonts.lisp` | `fl:read-font-data` records the TFM file (one line) |
| `src/tokens/input.lisp`, `tests/tokens/stack-tests.lisp` | `push-level` reports a stack of more than 10000 levels (four lines); one test |
| `src/engine/input.lisp` (also) | `tokenizer-error` answers `:input-stack-full` with `overflow` |
| `src/arith/arithmetic.lisp`, `tests/arith/pinned.lisp` | `badness` on 32-bit integers with C's wrapping; three pinned values |
| `tests/engine/plain-fragments.txt`, `harness/samples/plain-gentle.tex` | bounded fragments; `\endgraf` in the sample's loop |
| `src/engine/math.lisp` | the frozen `\right` workaround removed |
| `src/engine/package.lisp`, `src/main/engine.lisp` | `job-format`, `job-file-line-error` |
| `src/main/engine.lisp` | `make-job` passes `:format` and `:after-format` |
| `tests/main/differential.lisp` | `*traces-stop-at-limit*` is true |

`dump.lisp` writes the fonts as the list of `fl:find-texfont` for 0 to `fl:max-font-id`, and on
loading deletes the fonts of the table and installs the read ones with `fl:install-font`. A
`texfont` is serialized by its slots, so a change of what a font is needs no change there, as
long as fonts hold no functions, streams or foreign pointers; the serializer stops with the type
and the path of an object it cannot write.

## Tests

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c scripts/test/build.sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  LISPTEX_ENGINE_TRIALS=300 LISPTEX_ENGINE_FAMILIES=plain-inserts,plain-inserts-fmt \
  agent-job -- nix develop -c sbcl --dynamic-space-size 1500 --noinform \
  --non-interactive --no-userinit --load scripts/test/run-system.lisp lisptex-engine
```

Family names: `plain-text`, `plain-math`, `plain-tables`, `plain-inserts`, `plain-pages`,
`plain-lists`, `plain-errors`, `plain-tracing`, each also with `-fmt`, and `dump-load-roundtrip`.
A pair of families takes 5 to 15 minutes at 300 programs. The formats are dumped once per test
process into a directory under `TMPDIR`; `TEXFORMATS` and `LISPTEX_FORMATS` are set in the test
process to lead each engine to its own.

Real output of the last chunk run:

```
GATE PLAIN-TRACING-FMT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
Passed:   182
Failed:     0
Skipped:    0
```

## Known gaps

- **Statistics lines of a dump**, above.
- **The corpus has no lisptex format.** `corpus.sh` runs `--fmt=luatex` but nothing dumps a
  `luatex.fmt` for lisptex; it has to be made by hand and named in `LISPTEX_FORMATS`.
- **PDF mode at the end of a run without pages**: `warning  (pdf backend): no pages of output.`
  and the `PDF statistics` block. Seen only with `luatex.ini`.
- **`\pdfextension`, `\pdffeedback`** are still the stubs of before; TikZ needs them.
- **`{\tracingall …}` with `\tracingstats=2`**: the memory lines at shipout cannot agree
  (`m4-pages.md`). The tracing fragments set `\tracingstats=0` after `\tracingall`.
- **A format is tied to the binary** that wrote it only through the version word, the banner
  and the slot names of each class. A format of an older build with the same slot names loads.
- **Deep lists in a format**: the writer recurses along `next` links of nodes, so a box register
  with tens of thousands of nodes at `\dump` could exhaust the control stack. Lists and vectors
  are not affected.
- **Format files are not compressed** (917 kB for plain, 4.9 MB for `luatex.ini`; LuaTeX's are
  345 kB and 1.3 MB, gzipped).
- **`dump-format` in the tests** reads the format through the harness, which keeps 4 MiB of a
  file unless told otherwise; the test raises the limit to 64 MiB for these runs.
- `\dump` with material on the page ships it first, as LuaTeX does; this was run once by hand
  (the `\mark` piece of `roundtrip`), not compared, since the dumping runs are not compared.

For other modules (not edited here):

- `lisptex-eqtb`: `+one-inch+` and the message with an embedded newline in `prepare-magnification`
  (the engine now splits it).
- `lisptex-print`: `close-files-and-terminate` has no PDF variant of the last lines.

## Environment

The repo flake: LuaTeX 1.22.0 (TeX Live 2025), SBCL 2.6.8, parachute, check-it. Every build and
run went through the test slot, one job at a time.
