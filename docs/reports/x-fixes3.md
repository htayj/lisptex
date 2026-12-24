# x-fixes3: fix-up batch 3

| Item | Result |
|---|---|
| 1. `lisptex.shape`, list with nothing but a boundary | Signals `shape-error` where LuaTeX's assertion fails |
| 2. `lisptex.page`, writers for `tex.setlist` | Seven accessors exported |
| 3. `lisptex.print`, `\write` files after `normal-error` | Closed; new `exit-run` |
| 4. `lisptex.nodelib`, tracebacks | Every library function is named as in LuaTeX |
| 5. Harness, size cap | 4 MiB per output, compared by the common start |
| 6. `tests/page`, shared deadline and shrinker | Private copy removed; two small differences, see below |
| 7. `src/fontlib`, `::` | None left; the exports were on master already |

## For the lead: what the engine can change

- **`new-ligkern` in `src/engine/build.lisp` needs `with-shape-errors`**, as `new-hyphenation` has it. Until then the run of item 1 still ends with exit code 1 instead of 134. The message is now `couple_nodes: nothing is left of the list` instead of a type error.
- **`src/texlib/tex.lisp`**: `pg::` can become `pg:` for `builder-best-size`, `builder-least-cost`, `builder-best-break`, `builder-page-tail`, `builder-page-discards`, `builder-page-discards-tail` and `builder-split-discards`. All can be used with `setf`.
- **`finish-output-file` in `src/engine/errors.lisp`** no longer has to call `finalize-write-files`.
- **Direct `(error 'pr:engine-exit :code n)`** in `src/engine/lua.lisp` and `main.lisp` leaves files open. Where LuaTeX calls `exit`, use `(pr:exit-run printer n)`. The abort with 134 should stay as it is, since C's `abort` flushes nothing.
- **`wrap_fn` in `src/lua/state.lisp`** is the cause of item 4. Functions that other libraries (`font`, `pdfe`) push with `lua-push-function` go through it too; I did not test their tracebacks. A fix there would make the wrapper in nodelib unnecessary.

## 1. Lists that vanish

It is not about `dir TRT`: `\hbox{\boundary 0}` is enough. Ligaturing removes the boundary, and `new_ligkern` then calls `couple_nodes` with nothing to link to. The same happens when the kern pass removes the last node, a ghost glyph; there lisptex went on without an error.

`couple` in `src/shape/shaper.lisp` now makes the check of `couple_nodes`, so every place where LuaTeX has that assertion signals a `shape-error`.

Tests: two pinned lists, and random lists of 0 to 4 boundaries, ghost glyphs, direction pairs and kerns in four box directions, each against its own run of LuaTeX (20 per run, `LISPTEX_SHAPE_TRIALS`).

## 3. `exit-run`

`(exit-run printer code)` does what C's `exit` does for us: it updates the terminal, closes the `\write` files and the transcript, and signals `engine-exit`. It finishes no output file and reports nothing. `normal-error` and `do-final-end` end with it. The test writes to a real file and reads it back after each of five ways to end a run.

## 4. Tracebacks

The binding raises an error in a tail call, so the function's own frame was gone. nodelib now puts its own Lua function around the C function, which stays on the stack.

- It takes the C function out of the binding's wrapper with `lua_getupvalue`. If the binding changes so that there is none, opening the library fails with a clear error.
- It works together with `src/engine/traceback.lua`: the chunk has the name whose frames that file hides.
- Cost: 2 to 5 % per call (`node.direct.getid` 351 ms before and 369 ms after for a million calls, best of 5).

Tests: 30 fixed calls, and every function of `node` and `node.direct` with four kinds of wrong arguments. 58 of the latter raise an error that can be compared, and all agree. Calls that crash LuaTeX or end its run have no traceback to compare: with `node.getproperty`, `node.setproperty` and `node.direct.prepend_prevdepth` LuaTeX crashes, and we raise an error.

`diff.sh` on a file with three such errors is clean, terminal and log.

## 5. Size cap

- `*read-limit*` (`LISPTEX_HARNESS_READ_LIMIT`, 4194304 octets) applies to the terminal output and to each file. A longer text ends with a marker; `truncated-p` tests for it.
- If one side was cut, both are compared up to where the shorter cut text ends, less 1,000 characters. Masking changes lengths, and a path or address may be cut in two.
- A complete text that is shorter than that is a divergence.
- `report-comparison` names the outputs that were cut. **A difference after the cut is not seen.**
- DVI files above the cap are cut too, so the octet comparison of the engine tests covers only their start.
- `same-text-p` compares two texts this way, and `cut-text` cuts a string.

## 6. `tests/page`

It uses `every-case-right-p`, `with-deadline` and `batch-generator` from `tests/nodes`. Its three tests of the watchdog are gone, as `tests/nodes/pinned.lisp` has the same ones. What is judged is the same. Different are:

- A failure that does not come back costs one more run of the whole batch, not of one case.
- The settings are the shared ones: `LISPTEX_CASE_SECONDS` (10 s, was 5 s) and `LISPTEX_SHRINK_SECONDS`, and the log is `test-failures.log`. `LISPTEX_PAGE_CASE_SECONDS` and `LISPTEX_PAGE_SHRINK_SECONDS` of `x-pagehang.md` no longer exist.

## Tests that failed before

The new tests were run on the old sources: `lisptex-shape` had 6 failures, `lisptex-page` 7, `lisptex-print` 7, `lisptex-nodelib` 23 and `lisptex-harness` 9. Part of the harness and print failures are only the missing new functions. Some of the nodelib failures came from the first version of that test, which also compared calls that end LuaTeX's run. Items 6 and 7 change no behaviour of the modules and have no test of their own.

## Test run

    make build
    LISPTEX_ENGINE_TRIALS=10 make test JOBS=1 SYSTEMS="..."

    PASS      lisptex-harness             8s
    PASS      lisptex-nodelib            32s
    PASS      lisptex-shape              39s
    PASS      lisptex-page               19s
    PASS      lisptex-print              13s
    PASS      lisptex-fontlib            20s
    PASS      lisptex-nodes              12s
    PASS      lisptex-pack                5s
    PASS      lisptex-linebreak           7s
    PASS      lisptex-pdfe                7s
    PASS      lisptex-texlib             15s
    PASS      lisptex-engine             56s

The engine ran 290 programs in 29 families, all agreed. Without `build/lisptex` that suite skips its comparisons and still passes, so build first.

Environment: the repo flake, through the machine-wide slot, with `TMPDIR=/home/taylor/.cache/lisptex-tmp`.
