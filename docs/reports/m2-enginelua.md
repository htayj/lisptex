# m2-enginelua: Lua inside the engine

Branch `w/m2-enginelua`. The macro processor of `lisptex-engine` now owns a Lua state, and the
new system `lisptex-texlib` (package `lisptex.texlib`, tests `lisptex-texlib/tests`) gives that
state the `tex`, `token`, `callback`, `status` and `texio` libraries. `build/lisptex` accepts
`--lua`, `--luaonly`, `--safer` and the shell escape options. Ported from the pinned LuaTeX 1.22.0
sources: `luastuff.c`, `luatoken.c`, the Lua parts of `luainit.c`, `ltexlib.c`, `lnewtokenlib.c`,
`lcallbacklib.c`, `lstatslib.c`, `ltexiolib.c`, and the Lua call sites of `textoken.c`,
`maincontrol.c`, `texfileio.c`, `errors.c`, `extensions.c` and `mainbody.c`.

## Gate result

Level 1 (exit code, terminal, transcript, written files) against `luatex --ini`, 300 generated
Lua-driven programs per family, fixed seed, on the final code (commit `42ed9d7`):

```
KEYS reference=544 subject=544 missing=0 extra=0
LOOKUP files=203 disagreements=0
GATE REGISTERS: programs=300 agreed=299 out-of-scope=1 transient=0 diverged=0
GATE PRINTING: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE TOKENS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE CALLBACKS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE ERRORS: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MISCELLANY: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
GATE MIXED: programs=300 agreed=300 out-of-scope=0 transient=0 diverged=0
Passed:    16
Failed:     0
Skipped:    0
```

2,100 programs: 2,099 identical, 1 out of scope, 0 diverging, 0 open counterexamples. The same
run had `lisptex` (command line) at 51 passed, 0 failed, and the M1 suite `lisptex-engine` at 36
passed, 0 failed with its 300 programs per family and the same per-family numbers as the M1
report (2,675 identical, 25 out of scope, 0 diverging).

Read the numbers with these limits in mind:

- **The gate is clean because of two kinds of work, and only one of them is engine work.** Four
  full runs were needed. The first had 62 diverging programs from 14 causes. Eleven causes were
  engine or library bugs and are fixed. The others were removed from the generators and are
  listed under "Known gaps": inputs on which LuaTeX itself crashes or prints memory contents,
  and one printing difference that lives in `lisptex.print`. A generator that no longer produces
  a case does not test it.
- **Out of scope** means the program disagreed and the reference shipped a page (it wrote
  `main.dvi`) or mentioned `horizontal mode`. Such a program is not compared, so it is untested,
  not passed. The M1 rule (no `No pages of output.` line) is not usable here because a
  `stop_run` callback replaces that line; with the M1 rule the callbacks family hid 30 programs.
- A program counts as **diverged** only if it disagrees twice in a row; none was transient in
  any of the four runs.
- **Keys**: the sorted names in `tex`, `token`, `callback`, `status`, `texio` and `lua`, with the
  type of each value, the callback names of `callback.list()` and the field names of `status.list()`.
  Nothing is missing and nothing is extra. A name being present says nothing about what the
  function does: see the table under "What exists" and the gaps.
- **Lookup**: 200 file names taken at even steps from six directories of the TeX Live tree
  (plain, etex, iftex, babel, LaTeX base and tools) and three fixed ones (one of them
  missing). For each, the path the engine finds and whether `\openin` opens it are compared with
  `kpsewhich -format=tex -must-exist`; all 203 agree.

## What exists

### In `lisptex-engine` (`src/engine/`)

| File | Contents |
| --- | --- |
| `lua.lisp` | The Lua state of a run (`start-lua`, `stop-lua`), the `--lua` script and `texconfig`, texlua mode; `\directlua` chunks and their names, `\luafunction`/`\luafunctioncall`/`\luadef` calls, `\luabytecode`/`\luabytecodecall`, local calls; `luatex_error` reporting; the spindle of what Lua prints and the input level that reads it (partial lines, per-line catcode tables, the single-catcode tables of `tex.cprint`, detokenized lines, token ropes); `tokenlist_to_cstring`; the callback registry with `run-callback`, `run-saved-callback` and the printer host methods; `find_read_file`, `open_read_file` readers and `process_input_buffer` |
| `traceback.lua` | `lua_traceback` and a `debug.traceback` that prints the library functions written in Lua as the C functions they stand for |
| `main.lisp` | Main control as a step function, `local-control`, `end-local-control`, `run-local-tokens`, `run-local-function` (`tex.runtoks`), Lua call commands, `run-lua-script` |
| `convert.lisp`, `expand.lisp`, `io.lisp`, `input.lisp`, `scan.lisp`, `errors.lisp` | The Lua primitives proper instead of the M1 stub; `\latelua` queue; `\endlocalcontrol`; file opening through callbacks and kpathsea; `process_jobname`; `start_file`/`stop_file`; `stop_run`; `scan-keyword-case-sensitive` |

A Lisp exit never crosses Lua's C frames. A primitive that ends the run (a fatal TeX error
inside `tex.print`'s reader, `tex.finish`, an overflow) stores the exit, unwinds Lua with an
error of its own, and the Lisp caller of `lua_pcall` signals the exit again.

### `lisptex-texlib` (`src/texlib/`)

Each library is a Lua chunk (`tex.lua`, `token.lua`, `callback.lua`, `status.lua`, `texio.lua`,
shared checks in `common.lua`) over Lisp primitives (`tex.lisp` and so on). The Lua side checks
arguments and raises Lua errors with the text and position `lauxlib` gives them; the Lisp side
reads and changes the engine and never raises a Lua error of its own.

| Library | Present |
| --- | --- |
| `tex` | All 103 functions and 17 tables of the reference, with the `tex.meta` index and newindex. Working: `print`, `sprint`, `tprint`, `cprint`, `write`; `error`, `show_context`; `set`/`get` and the metatable for every integer, dimension, glue and token parameter, `prevdepth`, `prevgraf`, `spacefactor`, the read-only last items and conversions; `count`, `dimen`, `attribute`, `glue`, `muglue`, `toks` registers by number and by `\countdef`-style name, with `'global'`; `scantoks`; `sp` and dimension strings; `catcode`, `lccode`, `uccode`, `sfcode`, `mathcode`, `delcode` families; `round`, `scale`, `number`, `romannumeral`, `badness`, the random functions; `primitives`, `extraprimitives`, `enableprimitives`, `hashtokens`; `definefont` (font 0); `run`, `finish`, `runtoks`, `quittoks`, `getlocallevel`; `getnest`, `nest`, `getmodevalues`; the SyncTeX setters as plain variables |
| `token` | All 42 functions and the token userdata with its fields, `__eq` and `__tostring` |
| `callback` | `register`, `find`, `list` with the 75 names of the reference |
| `status` | All 79 fields, `list`, `resetmessages`, `setexitcode` |
| `texio` | `write`, `write_nl` (also before the transcript opens), `setescape`, `closeinput` |

Callbacks that fire: `find_read_file`, `open_read_file` with its `reader` and `close`,
`process_input_buffer`, `process_output_buffer`, `process_jobname`, `start_run`, `stop_run`,
`wrapup_run`, `start_file`, `stop_file`, `show_error_hook`, `show_error_message`,
`show_ignored_error_message`, `show_lua_error_hook`, `show_warning_message`.

### Command line (`src/main/`)

`--lua=FILE` runs an initialization script before the banner (so `start_run` can replace it) and
reads `texconfig.kpse_init`, `trace_file_names`, `file_line_error` and `halt_on_error`.
`--luaonly`, a first operand ending in `.lua`/`.luc`, or a program name containing `texlua` runs
a script without `tex` and `token`, with unrestricted shell escape, and keeps every later
argument for the `arg` table, numbered as in `prepare_cmdline`. `--safer`, `--shell-escape`,
`--no-shell-escape` and `--shell-restricted` reach `lisptex.lualibs`.

## Exported API

`lisptex.engine` adds:

- `job` slots `shell-escape` (`:disabled`, `:restricted`, `:unrestricted`), `safer`, `lua-init`,
  `lua-only`, `arguments`, `script-index`, `progname`, with their `job-` accessors.
- `run-lua-script job`: run the job's script as texlua does; returns the exit code.
- `register-lua-library name installer` and `*lua-library-installers*`: `installer` is called
  with the Lua state and the lualibs `libraries` object each time a run starts, after LuaTeX's
  general libraries and kpse are open and before `luatex-core.lua` is applied. This is the hook
  for the node library.
- `lua-primitive function`: wrap a Lisp function as a Lua C function whose arguments arrive as
  Lisp values and whose exits are kept away from Lua's frames. `run-lua-library-chunk`.

`lisptex.texlib` exports `install-libraries` (called when the system loads) and reads three
special variables that another system can set: `*glue-spec-of-node*`, `*glue-node*` and
`*box-functions*`. They are how `tex.skip`, `tex.box`, `tex.lists`, `token.scan_glue`,
`tex.splitbox`, `tex.shipout` and `tex.linebreak` will reach node lists; until something sets
them those functions return nil or raise "needs the node library".

## Tests

`build/lisptex` is the subject, so build first. The suite does not rebuild it.

```sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
  agent-job -- nix develop -c bash -c \
  'scripts/test/build.sh && LISPTEX_TEXLIB_TRIALS=300 LISPTEX_TEXLIB_LOOKUPS=200 TEST_TIMEOUT=3000 VERBOSE=1 make test JOBS=1 SYSTEMS=lisptex-texlib'
```

The numbers above come from the same steps run by hand under the slot, one system after the
other (`scripts/test/build.sh`, then `sbcl --dynamic-space-size 1500 --load
scripts/test/run-system.lisp SYSTEM` for `lisptex`, `lisptex-texlib` and `lisptex-engine` with
`LISPTEX_TEXLIB_TRIALS=300 LISPTEX_TEXLIB_LOOKUPS=200 LISPTEX_ENGINE_TRIALS=300`); I did not run
the `make` line itself. `LISPTEX_TEXLIB_TRIALS` is the number of programs per family (default
12) and `LISPTEX_TEXLIB_LOOKUPS` the number of sampled files (default 40). The top-level tests
of the 300 run:

```
  0.293 ✔ LISPTEX.TEXLIB.TESTS::LIBRARY-KEYS
  0.619 ✔ LISPTEX.TEXLIB.TESTS::PINNED-PROGRAMS
  5.379 ✔ LISPTEX.TEXLIB.TESTS::KPSE-LOOKUP
207.873 ✔ LISPTEX.TEXLIB.TESTS::PARITY
```

- **Library keys** (`keys.lisp`): one program dumps the names and value types of the six
  libraries in both engines; every missing or extra name is printed.
- **Pinned programs** (`tests/texlib/programs/*.tex`, 5 files): hand-written programs for
  errors and tracebacks, printing, registers, tokens and callbacks, each compared at level 1.
- **Kpse lookup** (`pinned.lisp`): the file lookup comparison described above.
- **Parity** (`generators.lisp`, `parity.lisp`): seven families. A program is the shared
  preamble and one to four statements (one to five in the mixed family); a statement is one of
  84 templates with three independent picks, so check-it shrinks a failure to one statement.
  The families and what their templates reach:
  - *registers*: `tex.set`/`tex.get` and the metatable on integer, dimension, glue and token
    parameters; the `count`, `dimen`, `attribute`, `skip`, `muskip`, `toks` accessors by number
    and name, `'global'`, `\globaldefs`, groups; `tex.scantoks`; dimension strings; nests.
  - *printing*: `tex.print`, `sprint`, `tprint`, `cprint`, `write` with catcode tables, partial
    lines, tables and numbers, nested `\directlua`, `\edef`, `\scantokens`.
  - *tokens*: the scanners, `get_next`, `put_next`, `expand`, `create`, token fields,
    `set_macro`, `set_lua`, `set_char`, `get_macro`, `get_meaning`, `scan_toks`.
  - *callbacks*: registration and `find`/`list`, `find_read_file`, `open_read_file` readers that
    work, end, fail or return the wrong thing, `process_input_buffer`, `process_output_buffer`,
    `start_file`, `stop_file`, `start_run`, `stop_run`, `show_error_*`, `process_jobname`.
  - *errors*: Lua errors of each kind inside macros, `\edef` and `\message`, tracebacks,
    `tex.error` with help, `tex.show_context`, bad arguments, `tex.runtoks` with a failing
    function, `status` values, `texio` targets.
  - *miscellany*: `\luafunction`, `\luafunctioncall`, `\luadef`, `\luabytecode`,
    `\luabytecodecall`, `\luaescapestring`, code tables, random numbers, `tex.round`/`scale`,
    primitives, `tex.runtoks` on registers, `lua.*`.
  - *mixed*: statements drawn from all six.

`tests/main/` gained option parsing tests (`lua-options`,
`a-script-keeps-every-argument-after-it`) and two tests that run `build/lisptex`: a script with
arguments and the `--luaonly` failures, and an initialization script whose terminal output was
compared by hand with `luatex` (identical) and is asserted in parts.

What the tests do not reach: anything listed under "Known gaps"; interactive error recovery
(the runs are in nonstop mode); `--safer` and the shell escape levels beyond option parsing;
`texlua` as a program name; bytecode registers saved in a format.

## Known gaps and divergences not closed

- **No shipout, so `\latelua` never runs.** `\latelua` and `\lateluafunction` are scanned and
  queued in the engine's `late-lua` list. In the reference the whatsit alone makes a page; the
  M1 engine has no page builder, so any program with `\latelua` is out of scope at level 1.
- **Node-valued functions.** `tex.skip`, `tex.muskip`, `tex.box`, `tex.lists`,
  `token.scan_glue`, `token.scan_list`, node ropes in `tex.print`, `tex.setmath`/`getmath`,
  `tex.forcehmode`, `tex.triggerbuildpage`, `tex.resetparagraph`, `tex.getpagestate` and the box
  resource functions exist by name only.
- **`\luabytecode` of an empty register and errors inside bytecode.** LuaTeX calls these outside
  any protected call, so it aborts with `PANIC:` and loses its buffered output. lisptex prints
  the same `PANIC:` line and exits with 134 after flushing. The generators avoid both.
- **Values that are addresses.** A token's `id`, the `mode` and `index` of a macro token and the
  `tok` of a control sequence token are memory locations in LuaTeX. lisptex returns a counter
  for `id`, 0 for a macro's `mode`, nil for its `index`, and its own location for `tok`.
- **`status` fields about memory** (`var_used`, `dyn_used`, `str_ptr`, `pool_ptr`,
  `fix_mem_*`, `luastate_bytes`, `max_*_stack` and the like) are zeros or rough values. The
  field names all exist. `lc_ctype`, `lc_collate` and `lc_numeric` report `C` because lualibs
  sets the locale variables before the engine can read the originals.
- **An undefined control sequence fetched by `token.get_next` and put back.** LuaTeX gives such a
  token the location `undefined_control_sequence` and shows it as `\IMPOSSIBLE.` in an error
  context. `lisptex.print`'s `print-cs` shows `\NONEXISTENT.` for that location. The fix belongs
  in `src/print/tokens.lisp` (not mine); the generators put back defined tokens only.
  `tokenlist_to_cstring` in the engine already prints `\IMPOSSIBLE.`.
- **Glue registers set from Lua inside a group.** `tex.setglue`, `tex.setmuglue`, `tex.setskip`
  and `tex.setmuskip` on a register go through `word_define` in LuaTeX although a glue entry is
  not a word: the value changes, the level stays, and a register whose level is one keeps the Lua
  value after the group ends. That case is reproduced. When TeX itself assigned the register
  locally in a group that is still open, LuaTeX's save stack gets an entry of the wrong kind and
  the register can read as undefined between two group ends; lisptex does an ordinary local
  assignment there. `\tracingassigns` output for these assignments is not compared.
- **A `pcall` around `tex.runtoks(function)`** receives the message with its traceback already
  attached when the function fails; LuaTeX hands it the bare message. Without the `pcall` the
  report, the abandoned chunk, the mode left at restricted horizontal and the pending
  `\endlocalcontrol` are the same.
- **Inputs on which LuaTeX itself fails**, kept out of the generators and not reproduced:
  an `open_read_file` callback that returns `false` or a number (LuaTeX dies with signal 11;
  lisptex treats the file as not opened); `token.scan_toks(true)` on `{#1}` (LuaTeX names the
  macro in "Illegal parameter number in definition of" from the text of hash entry 0, which
  printed as a newline in my runs; lisptex prints `\NONEXISTENT.`).
- **`status.banner`** names lisptex, as the banner does.
- **`status.inputid`** is a string number in LuaTeX; lisptex returns its own file number.
- **`texio.closeinput`** drops the top input level and the file under it. LuaTeX does this by
  calling `end_token_list` on whatever is on top, which on a file level reads its fields as a
  token list's; that undefined case is not modelled.
- **`tex.definefont`** only binds a control sequence to a font number. With a number that is
  not a font LuaTeX crashes on `\show`; lisptex has only the null font.
- **Callbacks without a call site yet** are registered and listed but never fire: everything
  about fonts, pages, node lists, `call_edit` (needs an interactive error loop that edits),
  `finish_synctex`, `input_level_string`, `find_write_file`, `find_output_file`,
  `find_format_file`, `pre_dump`.
- **`texconfig`**: only the four fields listed above are read. `jobname`, `formatname`,
  `interaction`, `shell_escape`, `start_time` and the rest are ignored.
- **Error text on standard error.** The `callback should return ...` complaints go to standard
  error as in LuaTeX; the level 1 comparison does not look at standard error.

## Couplings outside the owned modules

Nothing outside the owned paths was edited. These reach into other modules more deeply than
their documented exports, and would be better served by exports there:

- `lisptex.tokens` internals used by the Lua input level in `src/engine/lua.lisp`, `input.lisp`
  and `io.lisp`: the type `input`, `get-next-file`, `get-next-token-list`, `decode-at`,
  `level-cat`, `scan-control-sequence`, `set-cs-meaning`, `process-sup-mark`, `input-env`,
  `input-force-eof`, `input-first`, `find-catcode-table`, `%make-catcode-table`,
  `+catcode-pages+`, `pop-level`, `end-file-reading`. The tokenizer has no notion of a partial
  line or of a catcode table that changes from line to line within one level; a `:lua` level
  kind with those two properties in `lisptex.tokens` would remove all of it.
- `lisptex.lua`: `%lua-pcall` (a protected call with a message handler that returns the status
  instead of signalling).
- `lisptex.lualibs`: `libraries-support` (the argument-check table of `support.lua`).
- `lisptex.print`: `file-can-be-written-p`.
- `lisptex.eqtb`: `%ids` for `tex.hashtokens`. (`%save-levels`, `%save-values` and
  `*group-names*` in `input.lisp` were already used before this branch.)
- `lisptex.print`: `print-cs` should print `\IMPOSSIBLE.` for the undefined control sequence
  location, as described under the gaps. That is a request, not a coupling.
- `lisptex.texlib` imports every symbol of `lisptex.engine` rather than a list of exports: the
  libraries are the engine seen from Lua and touch most of its state.
