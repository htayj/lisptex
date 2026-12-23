# m1-expand: the macro processor

Branch `w/m1-expand`. System `lisptex-engine`, package `lisptex.engine`, tests `lisptex-engine/tests`.
`build/lisptex` now runs `.tex` files through it. Ported from the pinned LuaTeX 1.22.0 sources:
`expand.c`, `conditional.c`, `scanning.c`, and the macro-processor parts of `textoken.c`,
`maincontrol.c`, `extensions.c`, `inputstack.c`, `filename.c`, `texfileio.c` and `mainbody.c`.

## Gate result

Level 1 (exit code, terminal, transcript, written files) against `luatex --ini`, 300 generated
programs per family, fixed seed, on the final code:

```
GATE MACROS: programs=300 agreed=290 out-of-scope=10 transient=0 diverged=0
GATE CONDITIONALS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE EXPRESSIONS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE REGISTERS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE CSNAMES: programs=300 agreed=290 out-of-scope=10 transient=0 diverged=0
GATE GROUPS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE TOKEN-LISTS: programs=300 agreed=298 out-of-scope=2 transient=0 diverged=0
GATE FILES: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MIXED: programs=300 agreed=297 out-of-scope=3 transient=0 diverged=0
Passed:    36
Failed:     0
Skipped:    0
PASS      lisptex-engine            233s
```

2,700 programs: 2,675 identical, 25 out of scope, 0 diverging, 0 open counterexamples.

Read the numbers with these limits in mind:

- **Out of scope** means the reference left the macro processor: its terminal lacks
  `No pages of output.` or mentions `horizontal mode`. This happens when error recovery spills
  character tokens into main control. Those 25 programs are not compared, so they are untested,
  not passed.
- A program counts as **diverged** only if it disagrees twice in a row. A disagreement the rerun
  does not reproduce is printed and counted as **transient**. None occurred in this run or the
  two before it. One did occur earlier, in the files family, before transient disagreements were
  recorded: the shrunk program agreed when rerun, so I have no reproduction and no explanation.
  The host was being killed for memory at the time. It is an open question, not a closed one.
- The generators cover what is listed under Tests. Anything not listed there has only the hand
  probes or nothing behind it.

## What exists

| File (`src/engine/`) | Contents |
| --- | --- |
| `state.lisp` | The `engine` object, one symbol macro per slot, macro/glue/shape structures |
| `print.lisp`, `errors.lisp` | Adapters onto `lisptex.print`; the printer host methods; `print-cmd-chr` for macros and characters; `runaway` |
| `input.lisp` | Tokenizer environment, `get-next` with `\outer` checks and `\noexpand`, `back-input`, file names, `\input`, `\scantokens`, the transcript |
| `scan.lisp` | `scan-int`, `scan-dimen`, `scan-glue`, `scan-toks`, keywords, `scan-something-internal`, `\numexpr` family, `the-toks` |
| `expand.lisp` | `expand`, `macro-call` with its error cases and `\tracingmacros`, `\expandafter`, `\unless`, `\noexpand`, `\primitive`, `\csname` family, `insert-relax` |
| `convert.lisp` | `\number`, `\romannumeral`, `\string`, `\csstring`, `\meaning`, `\Uchar`, `\expanded`, `\immediateassignment`, `\jobname`, `\luaescapestring`, deviates, math code parts |
| `cond.lisp` | All `\if` tests, `\ifcase`/`\or`/`\else`/`\fi`, `pass-text`, nesting warnings |
| `assign.lisp` | `prefixed-command`: `\def` family, `\let`, `\futurelet`, `\letcharcode`, shorthand definitions, registers, `\advance`/`\multiply`/`\divide`, code tables, shapes, interaction, `\read` |
| `io.lisp` | `\message`, `\errmessage`, `\uppercase`/`\lowercase`, `\show` family, `\openin`/`\read`/`\readline`, `\openout`/`\write`/`\closeout`/`\immediate`, catcode tables |
| `main.lisp` | Main control, grouping, `\aftergroup`, `\afterassignment`, `\end`, final cleanup, `run-job` |

The engine object is the tokenizer environment, the eqtb host and the print host at once
(class `environment`).

## Exported API

`lisptex.engine`: `job`, `make-job`, `run-job`, `run-string`, and the accessors `job-first-line`,
`job-ini`, `job-interaction`, `job-jobname`, `job-output-directory`, `job-halt-on-error`,
`job-terminal`, `job-banner`, `job-stdin`, `job-directory`.

- `(run-job job)` runs one job and returns the exit code. `job-terminal` is an octet output
  stream, or NIL for the process's standard output. `job-directory` replaces the working
  directory for input and output.
- `(run-string source &key interaction jobname directory)` writes `main.tex` in `directory`,
  runs it, and returns the exit code, the terminal text and the transcript text.

`src/main/engine.lisp` calls `run-job`; the stub is gone.

## Changes outside my module

Both were asked for by the lead.

- `src/tokens/`: exports `level`, `input-level`, `current-level`, `map-input-levels`,
  `input-buffer` and the level readers (`level-state`, `-start`, `-loc`, `-limit`, `-source`,
  `-kind`, `-name`, `-line`, `-tokens`, `-tend`, `-token-type`). `push-macro` takes `:name` and
  stores the macro's control sequence as the level name. `lisptex-tokens`: 127 passed.
- `src/print/adapters.lisp`: `printing-host` implements `host-diagnostic-operations`, and
  `replay-print-operations` is exported. `tests/print/adapter-tests.lisp` gained one test.
  `lisptex-print`: 231 passed.
- `tests/main/cli.lisp`: the stub test became `first-line-commands-run-and-write-a-log`.
  `lisptex`: 23 passed.

## Tests

`build/lisptex` is the subject, so build first. The suite does not rebuild it, and a stale binary
gives stale results.

```sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c bash -c \
  'scripts/test/build.sh && LISPTEX_ENGINE_TRIALS=300 TEST_TIMEOUT=3000 VERBOSE=1 make test JOBS=1 SYSTEMS=lisptex-engine'
```

`LISPTEX_ENGINE_TRIALS` is the number of programs per family; the default is 40. The output of
the 300 run is quoted above. The three top-level tests:

```
  0.193 ✔ LISPTEX.ENGINE.TESTS::IN-PROCESS
  1.133 ✔ LISPTEX.ENGINE.TESTS::PINNED-PROGRAMS
 231.161 ✔ LISPTEX.ENGINE.TESTS::PARITY
```

- **In process** (`unit.lisp`): 16 assertions through `run-string`, no reference engine needed.
- **Pinned programs** (`tests/engine/programs/*.tex`, 11 files): hand-written programs and the
  shrunk trace cases, each compared at level 1. They cover every conditional, `\csname` and
  expansion primitives, grouping with `\tracingassigns`/`\tracingrestores`/`\tracinggroups`,
  `\read`/`\write`/`\input`/`\errmessage`, argument-scanning errors, `\end` inside open groups
  and conditionals, and trace lines wrapped at every column from 38 to 78.
- **Parity** (`generators.lisp`, `parity.lisp`): nine families of check-it generators rendered
  to source.
  - macros: `\long`/`\outer`/`\global`/`\protected`, `\def`/`\gdef`/`\edef`/`\xdef`, up to five
    delimited or undelimited parameters, `#{`, call sites with braced, empty, nested and spaced
    arguments, a missing delimiter, `\par` in an argument, a call with no arguments
  - conditional trees to depth 3 over twelve tests, `\unless`, optional `\else`, stray
    `\else`/`\fi`/`\or`, `\tracingifs`
  - expression trees to depth 4 for `\numexpr`, `\dimexpr`, `\glueexpr`, `\muexpr`, with
    overflow and division by zero
  - register traffic on `\count`, `\dimen`, `\skip`, `\muskip`, `\toks` with `\global`, nested
    groups and the three assignment traces
  - `\csname` construction with eight uses, including `\lastnamedcs` and `\begincsname`
  - group trees to depth 3 with `\aftergroup`, `\afterassignment`, mismatched closers,
    `\showgroups`
  - token lists: `\uppercase`, `\detokenize`, `\expanded`, `\scantokens`, `\showtokens` and others
  - files: `\write`, `\read`, `\readline`, `\ifeof`, `\input`
  - mixed: statements of all families in one program

Divergences found by the generators and closed: transcript lines of assignment traces wrapping
one column off (four shapes, now pinned). Found by hand probes and closed: the fatal DVI trailer,
`\eTeXrevision`, the `<read n>` context line of a fatal `\read`.

## Known gaps

Not implemented:

- **Typesetting.** Characters, rules, glue, kerns, penalties and marks are scanned and dropped;
  boxes, alignments, insertions and `\vadjust` report `lisptex: typesetting is not implemented
  yet`. The mode is always vertical, so mode-dependent messages and `\ifhmode` differ from
  LuaTeX as soon as a paragraph would start. Eight of my fifteen hand probes differ from LuaTeX
  for this reason and no other.
- **`\directlua`** understands only `tex.enableprimitives(...)`, by pattern. Anything else is an
  error. `\luafunction`, `\latelua` and Lua calls report an invalid number.
- **Fonts.** `\font` always reports the font as not loadable. `\nullfont` has its seven
  `\fontdimen` values; `\hyphenchar`, `\skewchar` and the other font integers are scanned and
  ignored.
- **`\dump`** prints a note and ends the run. `\setbox`, `\box` registers, `\lastbox`: absent.
- `\hyphenation`, `\patterns`, deferred `\write`, `\special`, `\mark` contents: scanned and dropped.

Implemented but not compared with LuaTeX:

- Interaction modes other than nonstop: the error dialog, `\read` from the terminal, a missing
  `\input` file in scroll mode. The dialog itself is `lisptex-print`'s and is tested there.
- `--halt-on-error`, `--output-directory`, a first line that is not a file name.
- `\tracingcommands` and `\tracingmacros` have two hand probes, which differ from LuaTeX only
  where the probe typesets. `\tracingscantokens`, `\tracingnesting` and `\showifs` inside files
  have no generator.
- `\everyeof`, `\everyjob`, `\endinput` inside `\scantokens`, `\scantextokens`.
- `\Umathcode`, `\Udelcode`, `\Umathchardef`, `\parshape` and the penalty arrays: one hand probe.
- `\uniformdeviate` and `\normaldeviate`: the random seed differs from LuaTeX's unless
  `\setrandomseed` is used, and even then the sequence was not compared.
- Non-ASCII input, `^^` notation and active characters beyond `\letcharcode`.
- The recursion limit: `\expanddepth` is fixed at 10000 and a Lisp stack overflow is reported as
  that overflow.

Known wrong:

- The tokenizer pushes `\everyeof` as inserted text, so its context line would read
  `<inserted text>` where LuaTeX prints `<everyeof>`.
- A token list or direction value used where a number is wanted gives value 0 after the error;
  LuaTeX's result there was not checked.
- `file-warning` in `input.lisp` reads the save stack through two unexported eqtb internals
  (`%save-levels`, `%save-values`) and `*group-names*`.

For the lead: `docs/reports/m1-print.md` and `m1-eqtb2.md` list the tokenizer-level export and
the `printing-host` method as open; both are done here.
