# x-perf: speed, start-up, format files and memory statistics

Branch `w/x-perf`, on master `37f923b`, with the review branch `w/r-perf`. The numbers in the first two tables are from `2d23b99`.

## Result

Every LaTeX document of the corpus runs within 2 times the wall time of LuaTeX. Before, 12 of the 16
did not. A format is dumped in about twice LuaTeX's time, and an empty INITEX
run takes 1.8 to 2.3 times as long. Both are faster than before.

Wall time in seconds of one pass with stable auxiliary files, PDF mode, format `lualatex`. The three
programs ran in turn on each document; the figure is the shortest of 5 runs (2 for "before", the
branch point `66e7290`).

| document | LuaTeX | before | now | before / LuaTeX | now / LuaTeX | peak memory now (LuaTeX), MB |
| --- | --- | --- | --- | --- | --- | --- |
| minimal | 0.46 | 0.71 | 0.46 | 1.54 | 0.99 | 230 (115) |
| sections | 0.64 | 3.38 | 0.66 | 5.25 | 1.02 | 276 (115) |
| floats | 0.54 | 1.41 | 0.53 | 2.62 | 0.98 | 239 (115) |
| bibliography | 0.51 | 0.92 | 0.47 | 1.79 | 0.91 | 232 (115) |
| expl3 | 0.45 | 0.71 | 0.43 | 1.58 | 0.96 | 216 (115) |
| amsmath | 0.56 | 1.85 | 0.64 | 3.32 | 1.15 | 255 (115) |
| longtable | 0.53 | 2.63 | 0.60 | 4.94 | 1.12 | 264 (115) |
| graphics | 0.51 | 1.20 | 0.59 | 2.38 | 1.16 | 246 (115) |
| fontspec | 0.94 | 2.10 | 1.14 | 2.24 | 1.21 | 344 (118) |
| babel | 0.71 | 1.48 | 0.76 | 2.10 | 1.07 | 308 (118) |
| polyglossia | 0.87 | 2.11 | 1.19 | 2.43 | 1.37 | 350 (119) |
| hyperref | 0.82 | 1.83 | 0.99 | 2.23 | 1.21 | 301 (116) |
| unicode-math | 1.97 | 6.73 | 2.81 | 3.43 | 1.43 | 531 (207) |
| microtype | 0.60 | 1.15 | 0.67 | 1.93 | 1.12 | 264 (116) |
| tikz | 0.69 | 3.21 | 1.11 | 4.62 | 1.59 | 303 (117) |
| beamer | 1.43 | 9.46 | 2.38 | 6.64 | 1.67 | 338 (119) |
| **total** | 12.21 | 40.88 | 15.41 | 3.35 | 1.26 | |

| start-up and formats | LuaTeX | before | now |
| --- | --- | --- | --- |
| `--ini '\end'` | 0.04 s | 0.12 s | 0.07 s |
| dump of `lualatex.fmt` | 1.52 s | 5.23 s | 3.13 s |
| dump of `dvilualatex.fmt` | 1.57 s | 4.28 s | 2.89 s |

The time of single runs moves by 5 to 10 % with the load of the machine, so ratios that differ by
less than 0.1 are the same.

## What took the time

Found with sb-sprof on real runs.

- **`\lccode` tables.** Before each paragraph and hyphenation, `sync-lc-codes` copied every
  `\lccode` to the tables of the hyphenator: 65 % of `sections`, 46 % of `beamer`, 42 % of `tikz`.
  Assignments now note the codes they change, and only those are copied (`src/eqtb/charcodes.lisp`).
- **Reading tokens.** Input levels and macro parameters are simple vectors, `get-next` reads token
  lists and the table of equivalents without calls, and scanned lists are gathered in one reused
  buffer.
- **Runs of ordinary tokens.** `move-plain-tokens` and `skip-plain-tokens` (`src/engine/input.lisp`)
  take a whole run from the current token list when macro arguments, definitions, general texts and
  false branches are scanned. They must stop at every token that `get-next` or its callers treat
  specially; see "Bugs made and fixed".
- **Text for Lua.** `tokenlist-to-cstring` built a list and a vector for each character, and
  `\luabytecode` walked the whole table of bytecodes on every call.
- **Compilation at run time.** CLOS compiled dispatch functions during each run, about 50 ms.
  `src/main/warm.lisp` runs plain TeX, `lualatex.ini` and a LaTeX document before the image is saved,
  so that this work is in the image. A job that fails stops the build. Without a TeX Live there is no
  warm-up, a message says so, and the program starts more slowly.

## Start-up

- The image holds a finished INITEX table of equivalents; the first job takes it.
- `ls-R` is split from one string instead of line by line from a stream.
- The size of the image is **not** under control. 12 builds of `2d23b99` gave 247 to 349 MiB, before
  this branch it was 295 MiB. The allocated size (`du`) equals the apparent one in all of them. A full
  collection before saving was tried to make it smaller; with it 12 builds gave 265 to 429 MiB, so it
  was taken out again.
- Tried without gain: saving the image a second time (same size), and larger or smaller nurseries of
  the garbage collector.

## Format files

- Version 2; files of version 1 have to be dumped again.
- Loading no longer builds the INITEX tables first.
- Token lists are raw 32-bit words, tables of character codes are runs of equal steps.
- 8.8 MB, before 13.1 MB. LuaTeX's compressed file is 5.65 MB.
- Lists of any length are written and read without recursion.
- No raw memory writes. Token lists are copied by bounds-checked loops and the slots of structures are
  set through their accessors, which check the type. This costs about 1 ms of a load of 20 to 30 ms.
- **Not compressed, on purpose.** zlib level 3 makes 1.1 MB of it, but inflating takes 21 ms and
  reading the plain file 5 ms.

## Memory statistics

lisptex now prints the lines of fonts and of stack positions, and `status.max_in_stack`,
`max_nest_stack`, `max_param_stack`, `max_buf_stack` and `max_save_stack` give the same maxima.

| line | state |
| --- | --- |
| multiletter control sequences | equal, compared by the harness |
| fonts | number equal and compared; the octets are printed as 0 and masked |
| stack positions i, n, p, s | equal and compared, on all 62 LaTeX corpus documents and the generated families |
| stack positions b (buffer) | equal on 14 of the 16 documents above; 2 too small on `microtype`, 3 on `polyglossia`; masked |
| strings | not printed: LuaTeX counts entries of its string pool, which lisptex does not have |
| words of node and token memory, node memory still in use, avail lists | zeros, masked: they come from LuaTeX's allocator |

- **Buffer.** `\ifcsname` copies the name behind the current line and raises the maximum in steps of
  4; that is reproduced. What is missing shows with `\scantextokens`: a probe file with one is 2
  short. The cause is not known.
- **Memory words.** An exact match needs the sizes of LuaTeX's nodes, its free lists, the order of its
  allocations and also the nodes it never frees. lisptex leaves nodes to the garbage collector, so all
  of that would have to be simulated beside the real work. That is not cheap, and it was not done.
- **Font octets** depend on the sizes of C structures.

## Behaviour that changed

- `\let\x\undefined` with `\x` undefined changes nothing, as in LuaTeX. lisptex recorded a change, which
  showed in `\tracingassigns` and in the use of the save stack.

## Bugs made and fixed on this branch

Both were in the bulk scanning, and both have pinned programs in `tests/engine/programs/`.

- A control sequence let equal to `#` was not taken as a parameter character in definitions. The dump
  of `lualatex-dev.fmt` failed with 100 errors (`implicit-parameter.tex`).
- `\iffalse` ran past an `\else`, `\or` or `\fi` that Lua had made as a raw token (`token.new`). Found by
  the independent review (`raw-conditional-tokens.tex`).

A third miss of this kind is the main risk of the change. The generated families of that time did not find
either of the two; the new ones find both (see Tests).

## The job that hung for 50 minutes (13:54 to 14:44 on December 25)

It was a loop in a test script of this branch, not in lisptex.

- **What ran.** The dump of `lualatex-dev.fmt` in an SBCL session. To find the first bug above, the
  script had wrapped `move-plain-tokens` in a function that calls the original.
- **On which code.** Uncommitted work between `4f5e487` and `0f80446`, so with the `#` bug still in it.
  The runs below use a copy of that code: `b07cc92` with the fix of `0f80446` taken out.
- **Cause.** SBCL compiled `(let ((old #'f)) (setf (fdefinition 'f) (lambda ... (funcall old ...))))`,
  nested in a larger form, into a function that calls itself. The same form around a two-line
  function, without lisptex, never returns either.
- **Why so long.** SBCL did not end on the signal of `timeout`, and the script had no `--kill-after`.
  All scripts have it now.

| dump on that code | result |
| --- | --- |
| script's wrapper, two variants, 8 runs | all 8 loop, stopped after 25 s |
| no wrapper | ends, 101 errors |
| the same two variants, original fetched with `(fdefinition 'f)` | end in 4 s, with 101 and 0 errors |

The review report (`r-perf.md`) names the `#` bug as the likely cause. These runs rule that out: with
the bug in place the dump fails with errors and ends. It loops only with the faulty wrapper.

## Crash of the collector in image builds of an earlier state

Builds of an earlier state of this branch (`b07cc92` with the fix of `0f80446` taken out) sometimes
stopped with "CORRUPTION WARNING", a memory fault in `scan_finalizers` of SBCL 2.6.8 (mark-region
collector), during the warm-up. **The trigger is found and removed. Why the collector fails on it is
not known.**

- **Trigger.** The warm-up job for plain TeX was written to `plain.tex` and began with `\input plain`,
  so it read itself until the input stack was full: 9999 open files and about 20,000 entries in SBCL's
  table of finalizers when the next job started. The collector found an entry whose key was 0.
- **Evidence.** The same command on that tree, in alternating blocks: 5 crashes in 12 builds as it was,
  none in 20 builds with only the file renamed.
- **State now.** The file has another name, and a limit of 15 text input levels that came from master
  stops such a loop early. 12 of 12 builds of `0162ba7` in a row were clean, and 12 of 12 of
  `2d23b99`.
- **Open.** A script without lisptex that opens and drops 10,000 files twelve times did not fail in 8
  runs. So this report does not call it an error of SBCL.
- The job had also never done its work: after the rename it still failed, on `\outputmode`, which a
  bare `--ini` run does not have. The build ignored that; now it would stop.

### Is the heap of a normal run safe?

The argument is by construction, not by runs: the token scanner and the format code contain no
unchecked write.

- The branch had added two raw memory operations, the byte copies of token lists in the format code.
  They are gone, and so are the raw slot writes that were there before. One raw read is left, of a
  structure slot at the index that the class itself gives.
- **Premise, checked.** In the source tree every `safety` setting is 1; there is no global
  proclamation, no compiler policy and no `insert-array-bounds-checks` anywhere. In the running
  program the global policy is safety 1 with full bounds checks (value 3). `input.lisp`, `state.lisp`
  and `dump.lisp` call no foreign code.
- The compiled functions stop with an error when they are made to go wrong: `store-tokens` past the
  end of its source, `write-token-list` past the end of its buffer, a text put into a number slot.

Runs with a nursery of 1 to 12 MB and a full collection after the format load, PDF and log compared by
octets with a normal run:

| document | plain runs | failed | with the heap verifier | failed | collections after the load |
| --- | --- | --- | --- | --- | --- |
| tikz | 10 | 0 | 10 | 0 | 185 to 189 |
| harf (HarfBuzz mode) | 10 | 0 | 10 | 0 | 243 to 249 |
| beamer | 10 | 0 | 10 | 0 | 528 to 533, verified 82 to 83 |
| unicode-math | 10 | 0 | 10 | 0 | 1543 to 1555, verified 119 to 120 |

The program for these runs was built from `0162ba7`, which differs from `2d23b99` only by the step
taken out under Start-up.

These runs check the output and the collector. They are **no proof against an overflow**: a build that
reads shifted bytes fails at once, but a build that overwrites 25 words in use behind token lists was
noticed in 0 of 14 runs, 4 of them with the verifier.

## Tests

No divergence, time-out or crash in any of these. On `2d23b99`:

- 88 generated engine families with 10 programs each: 75 without OpenType fonts, 13 with them.
- Corpus: 62 of 62 LaTeX and 12 of 12 plain documents.
- Suites `lisptex`, `lisptex-texlib`, `-tokens`, `-kpse`, `-hyph` and `-lua`; two dumps of
  `lualatex-dev.fmt`.

On `0162ba7`: suite `lisptex-harness`; unit and pinned programs of the engine, 292 passed, 0 failed,
among them the 7 of the review. On `3822a90`: suites `lisptex-eqtb` and `lisptex-print`, whose sources
have not changed since.

**New families for the scanner.** `token-runs-names` and `token-runs-raw` put names let to `#`, `{`,
`}`, `&`, `\fi`, `\else`, `\if...` and raw tokens from Lua into skipped text, arguments, definitions,
token lists and alignments. 100 programs each agree on `65bd841`. An ordinary
gate run of 10 programs finds both bugs: on `3822a90`, which has the raw-token bug, 5 of 10 programs of
`token-runs-raw` diverge; on the state before `0f80446`, which has both, 6 of 10 of `token-runs-names`
and 5 of 10 of `token-runs-raw`.

## Gaps

- `lisptex --ini '\end'` takes 1.8 to 2.3 times as long as LuaTeX, a format dump 1.8 to 2.1 times.
- `beamer` is the slowest document: 1.67 here, 1.89 to 1.95 in earlier runs of this branch.
- lisptex needs 1.9 to 2.9 times the memory of LuaTeX.
- The size of the program file, which differs between builds of the same source (see Start-up).
- Why the collector failed in builds of the earlier state.
- The buffer maximum, the strings, the memory words and the font octets, as listed above.
- The LuaTeX source under `reference/luatex` was not read for this work; access to it was refused in this
  session. What LuaTeX does was found by running it.
- Not run: the `lvt` shards, and the engine families at more than 10 programs each.

## Two differences to LuaTeX found on the way

Both were there before this branch and are in `2d23b99`. The commits after this report's first version
fix them. The descriptions below are of the state before.

- Tests: `dates-are-in-local-time-unless-utc-is-asked-for` compares four time zones, two start times,
  with and without `--utc`; without the fix the 12 cases outside UTC fail.
  `undefined-name-from-lua.tex` is a pinned program.
- The harness could not see the first one even when asked: an entry of `:environment` did not replace a
  pinned variable of the same name, because `sh` takes the last of two. This is fixed with a test. It
  also means that `LISPTEX_FORMAT_EPOCH` now takes effect when `tests/engine/latex.lisp` dumps formats.
- Checked with both fixes: suites `lisptex-harness` and `lisptex`, the pinned programs, 6 engine
  families with 10 programs each, 62 of 62 LaTeX documents.

**Dates with `SOURCE_DATE_EPOCH`, and `--utc`.** Without `SOURCE_DATE_EPOCH` and `--utc` the engines agree in every time
zone tried. With `SOURCE_DATE_EPOCH` LuaTeX shows local time everywhere, whatever
`FORCE_SOURCE_DATE` says; lisptex shows UTC in `\year` to `\time`, the log and the DVI file, and local
time in the PDF dates. With `--utc` LuaTeX shows UTC everywhere; lisptex keeps local time in the PDF
dates and the log. The harness sets `TZ=UTC`.

```
TZ=XYZ5 SOURCE_DATE_EPOCH=1700000000 luatex --ini '\showthe\time\end'      1033, lisptex 1333
```

**A name that only Lua knows.** `\show` and `\string` of the token print character 0 after the escape
character in LuaTeX and `NONEXISTENT.` in lisptex:

```
\catcode`\{=1 \catcode`\}=2
\directlua{token.put_next(token.create('show'), token.create('nobody'))}
\end
```
