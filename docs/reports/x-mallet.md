# x-mallet: Adopt Mallet 0.10.1 linter

Adopted Mallet 0.10.1 in `lisptex`, added it to the Nix dev shell, flake checks, and `make lint`, audited every warning on the codebase, fixed three real LuaTeX parity bugs hidden behind `ignore-errors`, and cleaned all remaining warnings in separate per-rule commits without regressions or slowdown.

Base commit: `d64a858` (`master`). `flake.lock` is unchanged.

## Packaging, configuration, and entry points

- `nix/mallet.nix`: copied from `/home/taylor/.cache/lisptex-tmp/mallet/mallet.nix` (Mallet 0.10.1, pinning `patchelf` 0.15.2 because 0.19.2 corrupts the binary).
- `flake.nix`: exposed `packages.x86_64-linux.mallet = pkgs.callPackage ./nix/mallet.nix { }`, added it to `devShells.x86_64-linux.default`, and added `checks.x86_64-linux.lint` running `scripts/test/lint.sh`.
- `scripts/test/lint.sh` and `Makefile` (`lint` target): verify `mallet --version` reports `0.10.1` and run `mallet --config .mallet.lisp --format line --fail-on warning --no-color` across `src tests harness scripts lisptex*.asd` (or explicit `PATHS`).
- `.mallet.lisp`: written by hand (`:extends :default`, ignores `build/`, `reference/`, and `harness/corpus/lvt-manifest.lisp`, disables two single-file false-positive rules with reasons).
- `docs/CONVENTIONS.md`: added a `## Linting` section documenting `make lint`, `.mallet.lisp`, condition narrowing, and package-wide checks before removing imports/nicknames.

## Findings per rule (before and after)

Baseline counts on `37f923b` (563 files, from the task brief), unconfigured baseline on branch base `d64a858` (565 files; `src/main/warm.lisp` and `tests/engine/token-runs.lisp` added 8 `needless-let*`, while `37cb133` had already removed 1 `ignore-errors` in `src/engine/input.lisp:444`), and final state on `b28d80a` (565 files):

| Rule | `37f923b` (563 files) | `d64a858` unconfigured (565 files) | `b28d80a` with `.mallet.lisp` | `b28d80a` unconfigured | Action taken |
|---|---:|---:|---:|---:|---|
| `needless-let*` | 208 | 216 | 0 | 0 | Audited all 216 forms across 117 files; converted `let*` to `let` only after confirming zero inter-binding dependencies (including macros and special variables). `mallet --fix-dry-run` reported 0 auto-fixable violations in 0.10.1. |
| `unused-imported-symbols` | 197 | 197 | disabled | 135 | Checked all 197 findings across whole packages; removed 62 genuinely unused imports across 4 files; kept 135 used in sibling files and disabled rule. |
| `no-ignore-errors` | 44 | 43 | 0 | 0 | Audited all 43 sites: 5 sites uncovered 3 real LuaTeX parity bugs (fixed with tests in separate commits); remaining 38 sites narrowed to specific conditions or `uiop:delete-file-if-exists`. |
| `unused-local-nicknames` | 29 | 29 | disabled | 24 | Checked all 29 findings across whole packages; removed 5 genuinely unused nicknames across 3 files; kept 24 used in sibling files and disabled rule. |
| `unused-local-functions` | 4 | 4 | 0 | 0 | All 4 were in `src/nodes/memory.lisp` where `flet` helpers (`copied`, `tokens`, `single`, `copy-node-list`) were passed by bare symbol to local macro `copy-fields`; switched `copy-fields` to `(funcall ,copier ...)` with `#'...`. |
| `trailing-whitespace` | 2 | 2 | 0 | 0 | Both were semantically significant trailing spaces inside multiline string literals (`harness/json.lisp:44`, `tests/tokens/oracle-tests.lisp:12`); rewritten using `format` / explicit lines without altering runtime strings. |
| `no-tabs` | 2 | 2 | 0 | 0 | Replaced raw tab characters in string literals with `#\Tab` (`tests/lualibs/unit.lisp:49`, `tests/pdfpage/examples.lisp:44`). |
| **Total** | **486** | **493** | **0** | **159** | |

### Disabled rules and reasons

Both disabled rules in `.mallet.lisp` fail because Mallet analyzes one file at a time and cannot see references in sibling files of a multi-file Common Lisp package (or qualified `pkg::symbol` references):

1. `:unused-imported-symbols` — **135 of 197 baseline findings (68.5%) were false positives** declared in `package.lisp` or `support.lisp` and used in other files of the same package. The 62 genuinely unused imports were removed in `60c3c59` (`src/pdfimage/package.lisp` 57, `src/pdffont-sfnt/package.lisp` 2, `tests/shape/package.lisp` 2, `tests/commands/support.lisp` 1).
2. `:unused-local-nicknames` — **24 of 29 baseline findings (82.8%) were false positives** declared in `package.lisp` and used in other files of the same package. The 5 genuinely unused nicknames were removed in `ab10c6d` (`src/texlib/package.lisp`: `lk`, `kp`, `en`; `tests/linebreak/package.lisp`: `arith`; `tests/shape/package.lisp`: `c`).

## Real bugs found via `no-ignore-errors`

Auditing the 43 `ignore-errors` sites uncovered three real LuaTeX parity bugs. Each was fixed in its own commit with a regression test verified failing on baseline `d64a858` and passing after the fix.

### 1. `\hyphenation` and `\patterns` swallowed errors and did not stop at NUL (`3e5abb9`)

- **Sites**: `src/engine/nodelua.lisp:578, 582` (`ignore-errors` around `hy:load-hyphenation` and `hy:load-patterns`).
- **Bug**: `skipping-bad-exceptions` silently invoked `hy:skip-exception` without reporting `! exception syntax error.` or `! exception too long.`, and `ignore-errors` hid any remaining `hy:hyph-error`. In addition, `hyphenation-text` did not truncate at the first NUL byte like LuaTeX's `tokenlist_to_cstring`, so `\patterns{x1y a1b^^@c2d}` raised an invalid-character error on NUL, which `ignore-errors` swallowed — silently dropping `a1b`.
- **Fix**: `hyphenation-text` now truncates at NUL via `c-string-octets`; `skipping-bad-exceptions` calls `(error-with (princ-to-string condition))` before invoking `hy:skip-exception`; removed `ignore-errors` on `\hyphenation` and narrowed `\patterns` to handle `hy:hyph-error` via `(normal-error "hyphenation" (princ-to-string condition))`.
- **Test**: `hyphenation-and-patterns-report-errors-and-stop-at-nul` in `tests/main/differential.lisp` (3/3 assertions failed on `d64a858`, 3/3 pass after fix).

### 2. `SOURCE_DATE_EPOCH` diverged from LuaTeX `init_start_time` (`93322d9`)

- **Sites**: `src/engine/main.lisp:459`, `src/engine/pdf.lisp:106` (`(ignore-errors (parse-integer text))`).
- **Bug**: LuaTeX parses `SOURCE_DATE_EPOCH` through `kpse_var_value("SOURCE_DATE_EPOCH")` (honouring `texmf.cnf` and `--cnf-line`) using C `strtoull` + `(int)` truncation, treating non-numeric/trailing-junk/overflow values as epoch `0` (`1970-01-01`) and falling back to wall-clock time only when the resulting signed 32-bit value is negative (e.g. `-1` or `2147483648`). `lisptex` only read `uiop:getenv`, fell back to wall-clock time on malformed/trailing-junk strings (e.g. `"invalid"`, `"123abc"`, `"123 "`), failed to clamp/overflow-check, and crashed with a `(SIGNED-BYTE 32)` type error on huge values like `"99999999999999999999999"`.
- **Fix**: Added `parse-source-date-epoch` and `source-date-epoch-value` (using `kp:kpse-var-value` once kpse is initialized, falling back to `uiop:getenvp`) in `src/engine/pdf.lisp`; updated `set-date-and-time` and `configure-limits` in `src/engine/main.lisp` so `--cnf-line=SOURCE_DATE_EPOCH=...` takes effect on both TeX date/time registers and PDF `/CreationDate`/`/ModDate`.
- **Tests**: `parse-source-date-epoch-matches-c` in `tests/engine/unit.lisp` (11 assertions) and `source-date-epoch-matches-luatex-on-bad-and-cnf-values` in `tests/main/differential.lisp` (6/6 assertions failed on `d64a858`, 6/6 pass after fix).

### 3. Unchecked foreign pointer dereference in `lua-node-value` and missing node validation in `tex.setbox` / `tex.lists` (`fcba7f3`)

- **Site**: `src/engine/nodelua.lisp:21` (`(ignore-errors (nl:node-from-id (cffi:mem-ref value :int32)))`).
- **Bug**: `lua-node-value` dereferenced `(cffi:mem-ref value :int32)` on any non-null `cffi:pointer` without checking that the Lua value had the `luatex.node` metatable. Passing non-node userdata (such as `io.stdout`), functions, threads, or numbers silently read arbitrary memory or swallowed errors via `ignore-errors`, and `tex.setbox` / `tex.lists` silently cleared the box or special list instead of signaling `lua <node> expected` like LuaTeX's `check_isnode`.
- **Fix**: Exported `userdata-node-p` and `userdata-node` from `lisptex.nodelib`; `lua-primitive` in `src/engine/lua.lisp` now verifies `nl:userdata-node-p` on the Lua stack before converting via `nl:userdata-node`; simplified `lua-node-value` to `(and (nd:node-p value) value)`; updated `set_box` and `set-special-list` in `src/texlib/tex.lisp` to raise `(normal-error "node lib" "lua <node> expected, not an object with type ...")` for invalid non-nil/non-false values.
- **Test**: `tex-setbox-and-lists-reject-non-node-values` in `tests/main/differential.lisp` (5/6 assertions failed on `d64a858`, 6/6 pass after fix).

### Remaining 38 `no-ignore-errors` sites (`489548b`)

Narrowed across 18 files without changing intended behaviour:
- File cleanup / existence checks (`harness/corpus.lisp`, `tests/arith/oracle.lisp`, `tests/commands/support.lisp`, `tests/eqtb/oracle.lisp`, `tests/linebreak/oracle.lisp`, `tests/lualibs/unit.lisp`, `tests/main/differential.lisp`, `tests/pdffont-sfnt/properties.lisp`, `tests/pdfimage/properties.lisp`, `tests/pdfobj/properties.lisp`): replaced with `uiop:delete-file-if-exists` or `(handler-case ... (file-error () nil))`.
- `src/kpse/api.lisp`: narrowed to `file-error` on `truename` / `probe-file`.
- `src/engine/main.lisp`, `src/engine/nodelua.lisp`: narrowed `parse-integer` / `truename` to `parse-error` / `file-error`.
- `src/lua/state.lisp`, `src/lua/callbacks.lisp`: narrowed foreign-pointer/cleanup calls to specific `error` / `lua-error` / `file-error` handlers where appropriate so genuine internal bugs are not silently masked.
- `harness/cli.lisp`, `harness/tests/nodedump.lisp`, `tests/kpse/generators.lisp`: narrowed to `file-error`, `stream-error`, `parse-error`, or `sb-posix:syscall-error`.

## Commits on `w/x-mallet`

1. `b394fee` — `Add Mallet 0.10.1 package, configuration, flake check, and make lint`
2. `3e5abb9` — `Report hyphenation errors and stop at NUL in hyphenation and patterns`
3. `93322d9` — `Parse SOURCE_DATE_EPOCH like LuaTeX init_start_time`
4. `fcba7f3` — `Check node metatable in lua-primitive and validate node arguments in tex.setbox and tex.lists`
5. `5256ab0` — `Remove trailing whitespace in string literals (trailing-whitespace)`
6. `9459dab` — `Replace raw tab characters in string literals with #\Tab (no-tabs)`
7. `6395990` — `Pass function objects to copy-fields macro in src/nodes/memory.lisp (unused-local-functions)`
8. `60c3c59` — `Remove genuinely unused package imports verified across whole packages (unused-imported-symbols)`
9. `ab10c6d` — `Remove genuinely unused local nicknames verified across whole packages (unused-local-nicknames)`
10. `489548b` — `Narrow remaining ignore-errors to specific conditions or delete-file-if-exists (no-ignore-errors)`
11. `b28d80a` — `Replace needless let* with let where bindings are independent (needless-let*)`

## Verification

All builds, lint runs, tests, corpus runs, and timings were run sequentially through `/home/taylor/worktrees/.lisptex-slot.0` and `/home/taylor/worktrees/.lisptex-hold.sh` with `TMPDIR=/home/taylor/.cache/lisptex-tmp` and `JOBS=1` / `--jobs=1`.

### Lint and clean build

- `make lint`: PASS (`✓ No problems found.`, 0 warnings across 565 files, Mallet 0.10.1 verified).
- `nix build --no-link .#checks.x86_64-linux.lint`: PASS.
- Clean build (`XDG_CACHE_HOME=<fresh> scripts/test/build.sh`): exit 0, zero new compiler warnings (only the identical pre-existing ASDF/SBCL warnings present on baseline `d64a858`).

### All 31 non-engine test suites (`scripts/test/run-all.sh`, in groups of 6)

All 31/31 suites passed:

```
Group 1: lisptex-arith (4s), lisptex-commands (9s), lisptex-dvi (2s),
         lisptex-eqtb (143s), lisptex-fontlib (41s), lisptex-fonts (4s)        -> 6/6 PASS
Group 2: lisptex-hyph (14s), lisptex-kpse (20s), lisptex-linebreak (10s),
         lisptex-lua (1s), lisptex-luakpse (32s), lisptex-lualibs (35s)        -> 6/6 PASS
Group 3: lisptex-math (9s), lisptex-nodelib (32s), lisptex-nodes (13s),
         lisptex-pack (6s), lisptex-page (21s), lisptex-pdfbackend (40s)       -> 6/6 PASS
Group 4: lisptex-pdfe (6s), lisptex-pdffont-sfnt (6s), lisptex-pdffont-t1 (26s),
         lisptex-pdfimage (5s), lisptex-pdfobj (3s), lisptex-pdfpage (32s)     -> 6/6 PASS
Group 5: lisptex-print (18s), lisptex-shape (43s), lisptex-shipout (8s),
         lisptex-texlib (19s), lisptex-tokens (1s), lisptex-harness (20s)      -> 6/6 PASS
Group 6: lisptex (18s)                                                         -> 1/1 PASS
```

### `lisptex-engine` suite (pinned programs + 5 programs per family across all 117 families)

Run in 6 groups via `LISPTEX_ENGINE_TRIALS=5 LISPTEX_ENGINE_TIMEOUT=60 LISPTEX_ENGINE_FAMILIES=... scripts/test/run-all.sh lisptex-engine`:

- Non-family & pinned tests: `IN-PROCESS` (9 subtests, including new `PARSE-SOURCE-DATE-EPOCH-MATCHES-C`), `PINNED-PROGRAMS` (67 programs), `OTF-PINNED-PROGRAMS` (14 programs), `FORMAT-DOES-NOT-CARRY-DUMPER-LIMITS`, `PLAIN-DUMP-TRANSCRIPT`, `FORMAT-SERIALIZER`, `FILE-LINE-ERROR`, `FORMAT-AND-OUTPUT-FORMAT`, `INPUT-STACK-SIZE`, `RECORDED-FILES`, `LATEX-INI-TRANSCRIPTS` (`dvilualatex.ini` and `lualatex.ini`) — all PASS.
- Generated families across all 6 groups:
  - Group 1 (24 core, token-runs, builder, font families): PASS (68s), 24/24 families `5/5 agreed`.
  - Group 2 (24 configurable-limits, pages, align, math families): PASS (81s), `CONFIGURABLE-LIMITS` `100/100 agreed`, 23/23 others `5/5 agreed`.
  - Group 3 (27 PDF, plain, and `dump-load-roundtrip` families): PASS (83s), 27/27 families `5/5 agreed`.
  - Group 4 (15 LaTeX DVI families): PASS (99s), 15/15 families `5/5 agreed`.
  - Group 5 (6 LaTeX PDF + 6 OTF families): PASS (116s), 12/12 families `5/5 agreed`.
  - Group 6 (15 remaining OTF families): PASS (148s), 15/15 families `5/5 agreed`.
- Aggregate across all **117/117** families: **680/680 programs agreed**, `transient=0`, `diverged=0`, `timed-out=0`, `crashed=0`.

### Corpus (`plain` and `latex`)

- `scripts/test/corpus.sh --tag=plain --jobs=1`: **12/12 `identical`**.
- `scripts/test/corpus.sh --tag=latex --jobs=1 --shard=1/3`: **39/39 `identical`**.
- `scripts/test/corpus.sh --tag=latex --jobs=1 --shard=2/3`: **38/38 `identical`**.
- `scripts/test/corpus.sh --tag=latex --jobs=1 --shard=3/3`: **38/38 `identical`**.
- Total `latex` corpus: **115/115 `identical`**.

### Performance check: `latex/beamer.tex` (PDF, `lualatex`, stable aux)

Measured with `SOURCE_DATE_EPOCH=1000000000 TZ=UTC` over 5 runs each (plus 3 runs of reference `lualatex`); dumped `lualatex.fmt` size was identical (`8,831,863` bytes) before and after:

| Binary | Run 1 | Run 2 | Run 3 | Run 4 | Run 5 | Min | Median |
|---|---:|---:|---:|---:|---:|---:|---:|
| Reference `lualatex` | 1.173s | 1.256s | 1.151s | — | — | 1.151s | 1.173s |
| `lisptex` before (`d64a858`) | 2.294s | 2.313s | 2.304s | 2.296s | 2.224s | 2.224s | 2.296s |
| `lisptex` after (`b28d80a`) | 2.146s | 2.130s | 2.135s | 2.134s | 2.145s | 2.130s | 2.135s |

No slowdown observed (median improved slightly from 2.296s to 2.135s).
