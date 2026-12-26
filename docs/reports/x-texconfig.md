# x-texconfig: Lua initialization (`--lua`) and `texconfig` parity

## Audit and changes

Every `texconfig` lookup in LuaTeX 1.22.0 (`lua/luainit.c`, `luatex.c`, `tex/mainbody.c`, `tex/texfileio.c`, `dvi/dvigen.c`, `pdf/pdfgen.c`, `lua/lkpselib.c`, `lua/lstatslib.c`) was audited and implemented in LuaTeX's startup order across `src/engine/lua.lisp`, `src/engine/main.lisp`, `src/engine/pdf.lisp`, and `src/main/*`.

### `texconfig` table and CLI/environment precedence

In `apply-texconfig` (`src/engine/lua.lisp`), settings are read after the `--lua=FILE` script finishes, using LuaTeX's `get_lua_boolean`, `get_lua_number` (`lua_roundnumber`, rounding with `floor(x + 0.5)`), and `get_lua_string` semantics:

| Field | Semantics and precedence |
|---|---|
| `jobname` | Sets `input_name` only when no CLI input file was given; does not replace `--jobname` (`c_job_name`). Feeds `--ini` progname derivation in `init-kpse` when `--progname` and `formatname` are absent. |
| `formatname` | Sets `dump_name` only when neither `--fmt` nor `&fmt` was given on the command line. Required in non-`--ini` mode when `kpse_init = false`, else exits with `no format given, quitting`. |
| `kpse_init` | Defaults to `true`. When true, clears `luainit` (`job-lua-init-active`), runs `init-kpse`, sets `status.kpse_used = 1`, and reads limits from kpathsea (`texmf.cnf`, environment, `--cnf-line`). When false (explicitly or via `kpse.set_program_name`), `init-kpse` is skipped, `status.kpse_used = 0`, `init-start-time` does not consult env `SOURCE_DATE_EPOCH`, `init-shell-escape` is skipped, and limits come from `texconfig`. |
| `check_dvi_total_pages` | Overrides `--[no-]check-dvi-total-pages` (default `true`). Controls the `total_pages>=65536` abort in DVI `end-page`. |
| `trace_file_names` | Overrides file-name tracing (`(`/`{`/`<`). As in `mainbody.c:524`, `configure-limits` resets it to `true` whenever `kpse_init` is on (`!luainit`). |
| `trace_extra_newline` | Controls the extra blank line in macro traces. |
| `file_line_error` | Overrides `--[no-]file-line-error[-style]`. |
| `halt_on_error` | Overrides `--halt-on-error`. |
| `interaction` | Rounded integer `0..4`; values outside `0..4` become `4` (`unspecified_mode`: restores the format's dumped interaction mode, or `errorstopmode` in `--ini`). |
| `shell_escape` | Leading character `t`, `y`, or `1` sets `shellenabledp = 1` without clearing `restrictedshell`; `p` sets both to `1`; other values are ignored. |
| `shell_escape_commands` | Comma-separated allowlist parsed when `shellenabledp != 0` and `restrictedshell == 1`. |
| `start_time`, `SOURCE_DATE_EPOCH` | Rounded integer; `start_time >= 0` wins, otherwise `SOURCE_DATE_EPOCH >= 0` is used, overriding `init-start-time`'s kpse/env `SOURCE_DATE_EPOCH`. |
| `use_utc_time` | Overrides `--utc` and local `TZ`. |
| `init` | Function invoked in `start-terminal-line` after format load, `--output-format`/`--draftmode`, `set-date-and-time`, and `fixup-selector`, before `start-input`. Errors print `This went wrong: <msg>` to stderr and raise `tex-error`. |
| 17 size/limit fields | `max_strings`, `strings_free`, `buf_size`, `nest_size`, `max_in_open`, `param_size`, `save_size`, `stack_size`, `dvi_buf_size`, `error_line`, `half_error_line`, `max_print_line`, `hash_extra`, `pk_dpi`, `expand_depth`, `level_max`, `level_chr`. Read from `texconfig` (defaulting on `0`) when `kpse_init = false`, else from kpathsea. `pk_dpi` also provides the PDF backend's default `:pk-resolution` when `\pdfvariable pkresolution` is `0`. |

### Startup, callbacks, `arg`, and security finalization

- **Deferred kpathsea and `kpse_init = false`:** `start-lua` installs the Lua `kpse` library with `:instance nil` until `init-kpse` or `kpse.set_program_name` initializes it. When `kpse_init = false`, missing `find_read_file` or `find_*_file` callbacks exit with LuaTeX's `missing kpse replacement callback 'find_read_file', quitting` message on the same `stdio-terminal` stream as the banner. Added engine callback hooks for `find_format_file`, `find_write_file`, `find_output_file`, `read_font_file`, and `read_vf_file` when kpathsea is off.
- **Missing/unreadable scripts and `arg`:** `startup-file-path` checks regular-file readability in cwd and `$LUATEXDIR` (matching `find_filename`), preserves the relative path as the Lua chunk name, and reports exact LuaTeX messages (`Configuration file X not found`, `Script file X not found`, `No script file given`). `parse-arguments` preserves raw CLI shell flags, parses `&fmt`, and normalizes `argv[optind]` with LuaTeX quote rules for `arg`.
- **Security finalization and banner status:** `finalize-startup-security` runs after `apply-texconfig`, syncs `TEXMF_OUTPUT_DIRECTORY`, sets `luadebug_option` and `status.luadebug_option` from final `shellenabledp != 0 && !restrictedshell`, and mirrors `printing.c:569,603` (`if (shellenabledp)`) for the banner line (including when `--no-shell-escape` with `kpse_init = false` leaves `shellenabledp = -1` while `status.shell_escape` reports `0`).
- **Interactive CLI stdin and draftmode PDF:** CLI `make-job` wires fd 0 (`:buffering :none :auto-close nil`) so `errorstopmode` `? ` prompts read stdin instead of hitting immediate EOF. `finish-pdf-run` skips deleting a 0-byte PDF when `draftmode` is active, matching `remove_pdffile` in `pdfgen.c:1546`.

## Tests added

- `tests/main/options.lisp`, `tests/main/cli.lisp`: raw CLI shell flags, `&fmt`, `arg` normalization, missing/empty `--lua` and `--luaonly` scripts, `$LUATEXDIR`, and `kpse_init = false` early-exit messages.
- `tests/engine/pinned.lisp`:
  - `pinned-texconfig-ini` (46 assertions): `start_time`, `SOURCE_DATE_EPOCH`, `use_utc_time`, `kpse_init = false` ignoring env `SOURCE_DATE_EPOCH`, `interaction` (`0..4` and out-of-range with stdin), `halt_on_error`, `file_line_error`, `shell_escape` / `shell_escape_commands` (including `--no-shell-escape` + `kpse_init = false`), missing `find_read_file` / `find_font_file`, full callback-supplied virtual run with sizes and TFM font (level 3 identical DVI), `trace_file_names` reset when `kpse_init = true`, `jobname`/`formatname`/`--progname` precedence, missing scripts, `$LUATEXDIR`, `arg` table, `texconfig.init` error handling, and `check_dvi_total_pages` at 65536 pages (`false` produces identical 65536-page DVI; `true` overrides `--no-check-dvi-total-pages` and aborts with `total_pages>=65536`).
  - `pinned-texconfig-formats` (11 assertions): loading a dumped format via `texconfig.formatname`, `--fmt` and `&fmt` precedence, `kpse_init = false` without formatname, `kpse_init = false` loading a format via `find_format_file`, and `interaction = 4` vs `0` against a format dumped in `scrollmode`.
- `tests/engine/parity.lisp`:
  - `texconfig-tables`: generated family over random `texconfig` tables (all flags, `kpse_init` modes including `kpse.set_program_name`, timestamps/UTC, interaction modes, shell escape settings, jobname/formatname, size limits, `texconfig.init`) combined with random CLI options and environment variables (200 programs, strict level-1 + opaque DVI/PDF byte comparison with exact per-run UTC `/ID` masking).

## Measured results

All checks were run on commit `bc9a0f1` via `flock` on `.lisptex-slot.0` with `JOBS=1` / `--jobs=1` and `TMPDIR=/home/taylor/.cache/lisptex-tmp`:

| Check | Result |
|---|---|
| `./scripts/test/lint.sh` (`make lint`) | Pass, 0 problems |
| `./scripts/test/build.sh` | Pass (`build/lisptex` built cleanly with warm-up) |
| `JOBS=1 ./scripts/test/run-all.sh lisptex lisptex-harness` | `lisptex` PASS (279 passed, 0 failed, 18s); `lisptex-harness` PASS (202 passed, 0 failed, 23s) |
| `pinned-texconfig-ini`, `pinned-texconfig-formats`, `texconfig-tables` (standalone run) | `pinned-texconfig-ini`: 46 passed, 0 failed; `pinned-texconfig-formats`: 11 passed, 0 failed; `GATE TEXCONFIG-TABLES: programs=200 agreed=200 transient=0 diverged=0 timed-out=0 crashed=0` (20.9s) |
| `JOBS=1 LISPTEX_ENGINE_TRIALS=20 LISPTEX_ENGINE_FAMILIES="FILES,MIXED,PDF-DOCUMENT,PDF-ERRORS,PDF-TEXT,PDF-OBJECTS,PDF-VIRTUAL,NODE-CALLBACKS,LUA-NODE-ACCESS,CONFIGURABLE-LIMITS,TEXCONFIG-TABLES,DUMP-LOAD-ROUNDTRIP" ./scripts/test/run-all.sh lisptex-engine` | PASS (431 passed, 0 failed, 130s; includes all unit tests, `pinned-programs`, `pinned-mktexpk`, `pinned-texconfig-ini`, `pinned-texconfig-formats`, `otf-pinned-programs`, plain/format checks, 9 nearby families at 20, `configurable-limits` at 100, `texconfig-tables` at 200) |
| `./scripts/test/corpus.sh --jobs=1 --tag=plain` | 12 documents, 12 clean (12 `identical`) |
| `./scripts/test/corpus.sh --jobs=1 --tag=latex` | 115 documents, 115 clean (115 `identical`) |

## Gaps

- **`\openout` log line under `find_write_file`:** `src/print/files.lisp` (`try-open-write-file`, outside owned files) logs `\openoutN = name` before calling `pr:open-output`, whereas LuaTeX skips that log line when `find_write_file` is registered (`texfileio.c:340`). Log-file opening (`stream-number = nil`) is unaffected.
- **`kpse_init = false` without write/output/PK callbacks:** LuaTeX aborts with `SIGABRT` (`kpathsea_var_value: Assertion 'kpse->program_name' failed`) when opening `.log`, `.dvi`/`.pdf`, or initializing PDF PK parameters if `find_write_file`, `find_output_file`, or `read_pk_file` is not registered (and `kpse.set_program_name` was not called). lisptex does not crash in that situation; `kpse_init = false` tests register those callbacks as required by LuaTeX.
- **`texconfig.texlua_img`:** LuaTeX checks `texconfig.texlua_img` only in `--luaonly` `check_o_mode` (`pdf/pdfgen.c:1562`), where lisptex's `--luaonly` mode hides the TeX/PDF/img backend tables and does not implement standalone `img` output.
- **Recorder progname under `--lua`:** `run-engine` constructs the `-recorder` instance before `start-lua` using the CLI `--progname` rather than a progname later derived from `texconfig.jobname`/`texconfig.formatname`.
- **Pre-existing SBCL style-warning:** compiling `src/engine/main.lisp` after `src/engine/lua.lisp` and `src/engine/pdf.lisp` emits a style-warning because `defstruct job` lives in `main.lisp` (`lisptex-engine.asd` load order is unowned).
