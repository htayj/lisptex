# m6-latex: the LaTeX format

Branch `w/m6-latex`. Master was merged three times while the work ran: PDF output from the engine
(m9-enginepdf), fix-up batch 5, and luaotfload in the engine (m8-otf, `c1ad43f`). Commit `c1ad43f`
was verified and taken to master by the lead as a checkpoint; what follows it on the branch is
listed under "After the checkpoint".

`lisptex --ini lualatex.ini` and `lisptex --ini dvilualatex.ini` give LuaTeX's terminal and log
but for the two statistics lines of the dump, and dump a format. Documents run from those
formats: generated LaTeX programs agree at level 1 in DVI mode (DVI octets included) and in PDF
mode (PDF octets included, streams uncompressed), and the LaTeX corpus documents agree at the
corpus's level 3.

## Gate result

Level 1 against LuaTeX 1.22.0 (TeX Live 2025), 300 generated programs per family, one family per
slot chunk, `LISPTEX_ENGINE_TIMEOUT=60`.

DVI mode, format `dvilualatex` (reference binary `luatex`), DVI files compared octet by octet,
`latex-xrefs` over two runs with the `.aux` files compared:

```
GATE LATEX-CLASSES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-ERRORS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-COUNTERS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-SECTIONING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-LISTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-TABULAR: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-FLOATS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-FOOTNOTES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-XREFS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-NEWCOMMAND: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-ENVIRONMENTS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-EXPL3: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-XPARSE: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-HOOKS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-NFSS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

When these were measured:

- Thirteen families ran on the branch with m9-enginepdf merged, before the two later merges.
  `latex-expl3` and `latex-xparse` showed 293 and 297 agreed with 7 and 3 timed out there: one
  expl3 fragment made both engines run past the 60 s limit when its count was 0. The fragment was
  changed and the two families were run again after the fix-up batch 5 merge; the lines above are
  from that run.
- After the m8-otf merge (`c1ad43f`) all 15 families were run again at 40 programs: 40 of 40 in
  each. The 300-program gate was not repeated on the final engine.

PDF mode, format `lualatex` (reference binary `luahbtex`), `main.pdf` compared octet by octet
without the `/ID`, with `\pdfvariable compresslevel=0` and `objcompresslevel=0` in the preamble.
Run at `90a5b13`, after all three merges:

```
GATE LATEX-PDF-CLASSES: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-PDF-SECTIONING: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-PDF-TEXT: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-PDF-FLOATS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-PDF-XREFS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
GATE LATEX-PDF-NFSS: programs=300 agreed=300 transient=0 diverged=0 timed-out=0 crashed=0
```

Compressed PDF streams were not part of the generated families; the corpus documents below run
with LuaTeX's default compression.

The families run in a plain `make test SYSTEMS=lisptex-engine` too. They skip only when
`LISPTEX_ENGINE_FAMILIES` is set and does not name them, when an engine is missing, or when the
format dump fails.

### Ini transcripts

The test `latex-ini-transcripts` runs both ini files in both engines and compares terminal and
log without the two lines `N strings using M bytes` and `N memory locations dumped; current usage
is ...`. It passed in every chunk of the gate after the m9-enginepdf merge. Before that merge
`lualatex.ini` differed in the end block of the PDF back end (`warning (pdf backend): no pages of
output.` and the PDF statistics).

## What a program is

`tests/engine/latex.lisp` renders a document class line with options, a geometry line in three of
four programs, preamble fragments, and a body of fragments from `tests/engine/latex-fragments.txt`
separated by filler paragraphs. One program in six turns on `\tracingonline`, `\showbox` limits and
`\tracingoutput` so the shipped pages are in the transcript. The fragment sections are classes,
sectioning, lists, tabular, floats, footnotes, cross references, counters, the `\newcommand`
family, environments, expl3 (l3 data types, regex, fp, seq, prop, tl), xparse, hooks, NFSS and
error documents.

Fragments taken out because the reference cannot be compared on them:

- `\include{../outside}`: LuaTeX's refusal names the store path of the binary that was invoked
  (`.../bin/dvilualatex: Not writing to ../outside.aux (openout_any = p; ...)`). lisptex now
  refuses the file too, with its own program name in the message.
- `\luabytecodecall 77` on an empty register: LuaTeX aborts (`PANIC: unprotected error in call to
  Lua API (bytecode register out of range)`).
- The expl3 fragment with a count of 0, see above. Why both engines loop there was not examined.
- A handful of unterminated `verbatim` and `filecontents` openings and `\loop\iftrue\repeat`,
  removed before the first run.

## Divergences found and fixed

In the order they showed up:

| Where | What LuaTeX does | Change |
|---|---|---|
| `src/texlib/status.lisp` | `status.ini_version` is false in a run from a format; expl3 registers its `pre_dump` callback only under INITEX | follows the job |
| `src/engine/errors.lisp` | with `\tracingstats>0` (LaTeX sets it) the node memory report goes through the printer to terminal and log, between the `fprintf` lines of the statistics | same shape; the counts are zeros, see gaps |
| `src/engine/errors.lisp` | terminal input ending at an error prompt sets the limit of the current line to 0, so the context of the emergency stop shows `l.12` and nothing | `pr:terminal-eof` method |
| `src/engine/io.lisp` | `\read` from the terminal has a read level open while it prompts (`<read *>` in the context) | level pushed around the prompt |
| `src/engine/input.lisp`, `expand.lisp` | `print_input_level` calls the `input_level_string` callback in macro traces; LaTeX's `\tracingstacklevels` is built on it | called at the three sites |
| `src/engine/input.lisp` | output files go through `kpse_out_name_ok` | `open-output-stream` asks kpathsea |
| `src/engine/print.lisp` | `\ETC.` of a cut meaning is a `tprint`, which breaks lines differently from `print_char` at the print width | printed that way |
| `src/engine/dump.lisp` | `lua.name` entries are in the format | added to the roots |
| `src/engine/assign.lisp` | `scan_direction` takes the value of another direction parameter (`\pagedir\bodydir`, babel) | added |
| `src/texlib/tex.lisp` | `tex.jobname` and `tex.formatname` from Lua do not open the log | they no longer do |
| `src/nodelib/fields.lisp`, `types.lisp` | a `pdf_link_state` whatsit given the subtype `pdf_refobj` shows its value as `objnum` (one memory word); `lualinksplit.lua` of pdfmanagement reads link states that way | that one reinterpretation is allowed |

The `tex.jobname` difference shows only when the first line starts with a control sequence: then
LuaTeX's log is still closed while `\everyjob` runs, and what luaotfload writes to the log goes
in unwrapped. The generated families start with the file name, the l3build tests do not.

## The dump and format loading

The format roots are the table of equivalents with the hash (attributes, registers, catcode
assignments), the catcode tables, the languages with patterns and exceptions, the touched `\lccode`
set, the Lua bytecode registers and the `lua.name` table; fonts loaded at ini time are kept as
font objects. This is what `m6-plain` had, plus `lua.name`.

A probe format (plain INITEX with a bytecode register, a `lua.name` entry, a saved catcode table,
an attribute, patterns, an exception and a font) run in both engines gave the same terminal and
log but for the banner: bytecode call, patterns, exception and the preloaded font come back. The
probe is weaker than intended: `lua.getluaname(3)` printed `nil` in both engines and the saved
catcode table and the attribute showed default values in both, so those three lines do not show
that the values survive, only that both engines answer alike. The LaTeX families are the real
evidence for catcode tables (expl3), attributes and hyphenation from the format.

Measured on the loaded host, mean of five runs each, wall clock:

| | LuaTeX | lisptex |
|---|---|---|
| dvilualatex format, file that ends at once | 325 ms | 430 ms |
| dvilualatex format, empty article | 335 ms | 600 ms |
| lualatex format, empty article (PDF) | 380 ms | 611 ms |
| `--ini dvilualatex.ini` | 1283 ms | 3672 ms |
| lisptex `--ini '\end'` (start-up alone) | | 109 ms |

Format files: lisptex 13.1 MB each (`dvilualatex.fmt` 13 127 526 octets, `lualatex.fmt`
13 125 844), LuaTeX 5.65 MB. Peak resident memory of lisptex on the empty article: 307 MB. An
earlier measurement before the merges gave 522 ms and 499 ms for the first two lisptex rows; the
host load differed, so the rows are not a trend.

## Corpus

`scripts/test/corpus.lisp` now dumps the lisptex formats the selected documents need
(`luatex`, `luahbtex`, `lualatex`, `lualatex-dev`, `dvilualatex`) into a directory named by the
MD5 of the lisptex binary under `~/.cache/lisptex-formats/` (or `$LISPTEX_FORMAT_CACHE`), puts
that directory in front of `LISPTEX_FORMATS`, and keeps the three most recent other builds. A dump
takes 3.7 s. It happens only in compare mode.

Fifteen entries were added to `harness/corpus/manifest.lisp`: the LaTeX documents in DVI mode
with the `dvilualatex` format, tag `dvi` (`graphics.tex` left out).

`scripts/test/corpus.sh --tag=latex --jobs=1` at `90a5b13`: 32 documents.

| | Documents | Verdict |
|---|---|---|
| `dvilualatex`, DVI | 15 | 15 identical |
| `lualatex`, PDF | 17 | 16 identical, `latex/beamer.tex` same-structure |

The DVI entries include amsmath, longtable, fontspec, babel, polyglossia, hyperref, unicode-math,
microtype, tikz and beamer. `latex/hyperref.tex` takes 2 passes in DVI mode (3 in PDF mode). What
differs in the PDF of beamer was not examined. `corpus.sh --self` was not run on the new entries;
they are the existing documents under another format.

### l3build tests

`scripts/test/import-lvt.sh` wrote 1421 entries (latex2e and latex3 testfiles for LuaTeX). Three
shards of twenty were run through lisptex with the `lualatex` format, PDF output, level 3
(`corpus.sh --tag=lvt --shard=N/20 --jobs=1`):

| Shard | Tests | Clean |
|---|---|---|
| 1/20 | 72 | 68 |
| 2/20 | 71 | 67 |
| 3/20 | 71 | 70 |
| all three | 214 | 205 |

The first run of shard 1 had 0 clean (the `tex.jobname` difference above), the second 59 (the
link state whatsit). The nine that remain, by what was seen:

- `<lua data reference N>` of late literals differs in number or order in `\showbox` output:
  `graphic-008-alt.lvt` (PDF identical), `float-005-double.lvt`, and probably
  `minipage-004-hyperref.lvt`.
- luamml: `mathml-luamml-array.lvt` and the three `label-*-pdf.pvt` end the first pass with exit
  code 1 in lisptex, so the second pass finds no `main-luamml-mathml.html`. The error of the first
  pass was not looked at.
- `tlb-filecontents-001.lvt`: the reference stops with exit code 1, lisptex ran into the timeout.
- `blocks-itemize-01b.lvt`: transcript agrees, the tagged PDF has 109 structural differences at
  the same pixels.

These were not fixed. The other 17 shards were not run.

## Coordination

- **m9-enginepdf.** luaotfload-colors and the kernel need the Lua `pdf` table at job start
  (`pdf.getpageresources`, `pdf.getcreationdate`, ...). Until that work was on master, documents
  were developed with an uncommitted `--lua` stub that defined the table; nothing of it is in the
  branch, and every gate line above is from runs without it.
- **m8-otf.** The format's default text font is TU/lmr, an OpenType font loaded through
  luaotfload. Loading and shaping it, the `luaotfload.dvi` path in DVI mode and the embedding in
  PDF are m8-otf's and m9's work; nothing of it was duplicated here. It already worked for the
  DVI families before the m8-otf merge. The `/PTEX.FullBanner` of `luahbtex`, the one difference
  the PDF families showed, came with that merge; a local one-line version was dropped.

## Outside the owned paths

- `harness/engine.lisp`: the document format `dvilualatex`.
- `harness/normalize.lisp`: the statistics mask copes with a node count line broken at the print
  width (the report is on the terminal in LaTeX runs, 79 columns wide). Only the line that starts
  with three spaces continues: the other statistics lines are `fprintf` output and one of them is
  sometimes exactly a print width long.
- `src/texlib/status.lisp`, `src/texlib/tex.lisp`, `src/nodelib/fields.lisp`,
  `src/nodelib/types.lisp`: see the table.
- `harness/corpus/manifest.lisp`, `scripts/test/corpus.lisp`: named in the task.

## After the checkpoint

On the branch after `c1ad43f`: the direction parameter and the hyperref pass count (`90a5b13`),
`tex.jobname` and the link state whatsit, this report. The PDF gate, the corpus table and the
l3build counts were measured on these commits.

On the last code commit all 21 families were run once more at 10 programs each: 10 of 10 in every
family, every chunk with exit code 0 (pinned tests and `latex-ini-transcripts` included). The test
systems `lisptex-harness`, `lisptex-texlib`, `lisptex-nodelib`, `lisptex-print` and `lisptex`
pass there too.

## Gaps

- The memory statistics are placeholders: `0,0 words of node,token memory allocated`,
  `0 words of node memory still in use:` with no node counts and an empty `avail lists:`. The
  harness masks these lines. The lines for strings, fonts and stack positions are not written.
- lisptex counts two more multiletter control sequences than LuaTeX at the end of a LaTeX run
  (22976 against 22974 on one document, 22986 against 22984 on another). The line is masked; the
  cause was not traced.
- The two dump statistics lines differ and are excluded from the ini comparison.
- Format files are 2.3 times LuaTeX's size, `--ini` takes 2.9 times as long, and a small document
  takes about 0.25 s longer than in LuaTeX.
- The message for a refused output file carries lisptex's program name, not the path of a TeX
  Live binary.
- `src/texlib/package.lisp` imports every symbol of `lisptex.engine`, and whether a symbol exists
  there depends on whether an engine file was compiled or loaded from its fasl in that process.
  An incremental build after editing one texlib file once produced a binary in which
  `lisptex.texlib::flag` was undefined. Touching `src/texlib/package.lisp` before a build avoids
  it; the import itself was left alone.
- One reference crash in a 40-program run of `latex-errors` did not repeat when the program was
  run by hand; no cause is known. Crashed programs are counted apart and none occurred in the
  gate.
- Not run: the 300-program DVI gate on the final engine (40 per family instead), `corpus.sh
  --self` for the new entries, 17 of 20 l3build shards, compressed PDF streams in generated
  programs.
