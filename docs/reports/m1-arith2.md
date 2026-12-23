# m1-arith2: random numbers, remaining division routines, dev shell

Follow-up to `m1-arith.md`; closes its first three known gaps.

## Added to `lisptex.arith`

| Symbol | Notes |
|---|---|
| `make-random-generator seed` | a `random-generator`; LuaTeX has one global instance, the engine owns it |
| `set-random-seed gen n` | `\setrandomseed`: stores and uses `(abs n)` |
| `random-generator-seed gen` | `\randomseed` |
| `initialize-randoms gen n` | `tex.init_rand` / `init_randoms`: restarts the sequence, `\randomseed` unchanged |
| `uniform-deviate gen x` | `\uniformdeviate`, `tex.uniform_rand` |
| `normal-deviate gen` | `\normaldeviate`, `tex.normal_rand` |
| `clock-random-seed microseconds epoch-seconds` | start-of-run seed; the caller reads the clock |
| `divide-scaled s m digits` | signals `divide-scaled-error` (an `arithmetic-error`) where LuaTeX stops the run; `digits` 0..9 |
| `divide-scaled-n s m n` | double arguments; `m` nonzero |
| `ext-xn-over-d x n d` | returns value and "too big" (LuaTeX prints a warning); `d` nonzero |

`divide-scaled-n` and `ext-xn-over-d` return `(signed-byte 32)`, not `scaled`: out of range they give
-2^31, as LuaTeX does on x86 (seen through image scaling). That conversion is undefined in C, so
LuaTeX on aarch64 is expected to differ; not tested.

## Behaviour change

`vet-glue` multiplied in single precision. The back ends multiply the float ratio by a double, so
shipped positions differed by a few sp. It now uses double precision. `scale-glue` (list measuring)
stays in single precision, matching `packaging.c`. Any other module that computes output positions
must use `vet-glue`.

## Oracle coverage (`tests/arith/engine-oracle.lisp`)

| Routine | Observed through |
|---|---|
| random generator | 68 seeds, about 10,000 `\uniformdeviate`/`\normaldeviate` outputs, plus `tex.init_rand` and friends |
| `divide-scaled` | `/FontDescriptor` of 200 unembedded Lua-defined fonts; 3 decimal places only |
| `ext-xn-over-d` | natural and requested sizes of 150 generated PNG images; font expansion |
| `divide-scaled-n` | glyph `expansion_factor` in 1500 single-line paragraphs |
| `round-xn-over-d` | protrusion margin kerns, 1500 paragraphs; font expansion |
| `vet-glue` | `\latelua` positions in 300 shipped boxes, including the 1e9 clamp |
| `print-glue` | `\the\skip`, 1500 glue specs over all orders |
| `format-glue-set` | `\showbox` of 600 boxes |

The oracle tests use fixed seeds and do not shrink.

## Dev shell

`texliveSmall` now has `collection-fontutils` added (`tftopl`, `pltotf`, `vftovp`, `vptovf`).
Knuth's `tex` was already in `texliveSmall`.

## Verification

`agent-job -- nix develop path:$PWD -c scripts/env/verify.sh` ends with `ALL CHECKS PASSED.`

`agent-job -- nix develop path:$PWD -c make test SYSTEMS="lisptex-fonts lisptex-dvi lisptex-arith"`:

| System | Passed | Failed | Skipped |
|---|---|---|---|
| lisptex-fonts | 111 | 0 | 0 |
| lisptex-dvi | 31 | 0 | 0 |
| lisptex-arith | 78 | 0 | 0 |

No `SKIP:` line is printed. The `tftopl` comparison covered 14 of the 15 listed fonts: `phvb8r` is
not in the shell's TeX tree and the test drops missing fonts without reporting a skip.

`make` is only available inside the dev shell on this host.

## Known gaps

- `lua_math_random` / `tex.lua_math_randomseed` (the Lua-number wrappers) belong with the Lua bridge
  and are not ported.
- The clock seed cannot be compared with LuaTeX.
- `init_randoms` of -2^31 is undefined in C; here it uses the magnitude.
- -2^31 is outside `scaled`, so it cannot be passed back into the other arithmetic functions.
