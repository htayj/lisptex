# m1-print: output and error layer

System `lisptex-print`, package `lisptex.print`, tests `lisptex-print/tests`. Ported from the pinned LuaTeX 1.22.0 sources: `tex/printing.c`, `tex/errors.c`, the log, terminal and `\write` parts of `tex/texfileio.c`, `show_context` from `tex/inputstack.c`, `write_out` from `tex/extensions.c`, and the message, show and closing code of `maincontrol.c` and `mainbody.c`.

Depends on `lisptex-arith` (scaled numbers), `lisptex-tokens` (tokens, UTF-8, line reader) and `lisptex-eqtb` (its host class and conditions).

## What exists

| File (`src/print/`) | Contents |
| --- | --- |
| `host.lisp` | `print-host` and the generic functions the engine implements |
| `printer.lisp` | The `printer` state object, selector, interaction and history constants |
| `chars.lisp` | `print-char`, `print-code`, `tprint`, line breaking, diagnostics |
| `numbers.lisp` | Integers, hexadecimal, roman numerals, dimensions, glue, file names |
| `tokens.lisp` | `print-cs`, `sprint-cs`, `show-token-list`, `set-trick-count` |
| `context.lisp` | Pseudoprinting and `show-context` |
| `errors.lisp` | `report-error`, the error dialog, fatal errors, warnings, exit |
| `files.lisp` | Transcript, `\openout`/`\write`, terminal input, file reports, closing lines, `texio` |
| `commands.lisp` | `\message`, `\errmessage`, interaction commands, the ends of `\show...` |
| `adapters.lisp` | `printing-host` for eqtb, `printing-env` for the tokenizer |

## Using it

1. Subclass `print-host` and answer the parameters (`new-line-char`, `escape-char`, `end-line-char`, `tracing-online`, `error-context-lines`, `show-stream`, `tracing-lost-chars`). `escape-char` and `end-line-char` are the tokenizer protocol's own symbols, so one object can serve both modules. Defaults are INITEX values.
2. `(make-printer :host h :term-out stream :term-in stream ...)`. Streams carry octets. `:term-in nil` is a terminal at end of file.
3. Wrap the run in `(with-engine-exit (p) ...)`. It returns the exit code, and turns eqtb's `capacity-exceeded` and `confusion` into `overflow` and `confusion`.
4. Order at start: `print-banner`, `fixup-selector`, `open-log-file` once the job name is known, `report-start-file`, then `(setf (printer-history p) +spotless+)`.
5. Order at the end: `report-stop-file` per open file, `print-transcript-hint`, `close-files-and-terminate`, `do-final-end`.

An error is `print-err`, more printing, `set-help`, `report-error`; `tex-error` does all of it. LuaTeX's `error` is called `report-error`, and `print_qhex` is `print-hex`.

`print-octets`/`lprint` are for TeX strings, `tprint` for what LuaTeX prints as a C string. They break lines differently (below), so pick the one the C code uses.

### Host functions worth knowing

- `context-levels`: the input stack, innermost first, as `line-context` and `token-context` structures.
- `delete-tokens`, `insert-line`, `drop-finished-insertions`, `edit-file`: the error dialog's effects on input.
- `terminal-eof`: LuaTeX sets `limit` to 0 here, so the fatal error shows an empty line.
- `open-output`, `close-output`, `output-name-ok-p` (for `openout_any`), `finish-output-file` (`wrapup_backend`), `print-statistics`, `job-date`.
- `callback-defined-p`, `run-callback`: keywords such as `:show-error-hook`, `:stop-run`, `:process-output-buffer`. None is defined by default.

## LuaTeX behaviours reproduced

- Selectors 0 to 127 are files. `\write` to a closed stream, including 16, 17 and 18, goes to the terminal and the transcript. Only negative numbers mean the transcript alone. `\write18` runs nothing.
- A transcript line filled by `tprint` holds 80 bytes, one filled by `print_char` 79.
- `tprint` sends control characters to the transcript unescaped, and does not make room for `^^A` on the terminal. The column can then jump over the limit, after which the line is not broken.
- A multibyte character needs its size to stay strictly below `max_print_line`, so such lines can end early.
- `tally` ignores `tprint` output that goes only to the transcript. In batch mode the context lines are therefore split at another column than in the other modes.
- `\newlinechar` is compared with code points by `print` and with bytes when a string is printed.
- `\openout` writes its note straight to the transcript without touching the column.
- `\errmessage` gives the long help only once, except in error stop mode.

## Tests

```sh
flock -w 7200 /home/taylor/worktrees/.lisptex-slot.0 agent-job -- nix develop -c make test JOBS=1 SYSTEMS="lisptex-print"
```

With `VERBOSE=1 TAIL=100000`, the end of the last run (SBCL 2.6.8, LuaTeX 1.22.0, 150 programs per mode):

```
  3.482 ✔ LISPTEX.PRINT.TESTS::BATCH-MODE-AGREES-WITH-LUATEX
  3.404 ✔ LISPTEX.PRINT.TESTS::NONSTOP-MODE-AGREES-WITH-LUATEX
  3.248 ✔ LISPTEX.PRINT.TESTS::SCROLL-MODE-AGREES-WITH-LUATEX
  3.044 ✔ LISPTEX.PRINT.TESTS::ERROR-STOP-MODE-AGREES-WITH-LUATEX
  0.063 ✔ LISPTEX.PRINT.TESTS::BANNER-AND-DATE-AGREE-WITH-LUATEX
  0.061 ✔ LISPTEX.PRINT.TESTS::ONE-HUNDRED-ERRORS-AGREE-WITH-LUATEX
  0.370 ✔ LISPTEX.PRINT.TESTS::DIALOG-AGREES-WITH-LUATEX
Passed:   229
Failed:     0
=== summary ===
PASS      lisptex-print              16s
```

- `LISPTEX_TRIALS` (default 400) sets the model property budget, `LISPTEX_ORACLE_TRIALS` (150) the programs per mode, `LISPTEX_ORACLE_WORKERS` (4) the threads running `luatex`. Trials 0 skips the oracle.
- Line-breaking model: a character-level statement of the rules, checked for strings and single codes at random columns, widths and `\newlinechar` values. A second model covers the two context lines.
- Oracle programs mix `\message`, `\write` to open, closed, negative and large streams, `\errmessage`, `\errhelp`, `\showthe`, `\showbox`, `\showstream`, `\newlinechar`, `\escapechar`, `\tracingonline`, interaction changes, undefined control sequences and `texio.write`/`write_nl`, with long lines, UTF-8, control characters and typed answers. The terminal, transcript, `\write` file and exit code must match after the harness normalizer. The banner test compares unmasked text.
- Random programs use a fresh seed each run. A failure is shrunk and printed as TeX source with both outputs.
- Larger run: 1400 programs over the four modes, no disagreement.
- Mutation check on scratch copies: 12 seeded bugs, all caught. One (`\errhelp` staying active after a dialog answer) first survived, so the dialog test gained two fixed cases for it.
- SBCL's `run-program` is slow under a high open-file limit (524288 here). `ulimit -n 1024` made the oracle tests about eight times faster.

## Known gaps

- **Tokenizer input stack**: `lisptex.tokens` does not export its level accessors, so nothing here converts its `input` to `context-levels`. The tokenizer needs to export them, or a function that maps over levels. `token-context` names a macro by control sequence, which `push-macro` does not record.
- **eqtb traces**: `host-diagnostic` hands over one finished string, so `printing-host` cannot tell `tprint` text from `print_char` text and prints it all as a string. Trace lines longer than 79 bytes may break one byte earlier than in LuaTeX. Fixing it needs eqtb to print to a printer directly.
- **Not compared with LuaTeX**: callbacks, `file:line:error` style, `halt-on-error`, `normal-error`, `normal-warning`, `char-warning`, interrupts, `prompt-file-name`, macro and token-list context levels, and the `E` answer. They follow the C source and have example tests only.
- `edit-file` is a hook; no editor command is built. `print_input_level`, `print_csnames` and the node and font display routines are not ported.
- Backend messages, such as `No pages of output.`, belong to `finish-output-file`; the oracle tests supply the DVI ones.
