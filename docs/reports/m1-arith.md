# m1-arith: scaled-point arithmetic

## What exists

- `lisptex-arith.asd`, `src/arith/` (`arithmetic`, `expression`, `dimension`, `glue`), `tests/arith/`.
- Ported from LuaTeX's `arithmetic.c`, `scanning.c`, `packaging.c`, `printing.c`, `texnodes.c`, `pdfgen.c`, `pdflistout.c`.
- No dependencies outside SBCL for the library itself.

## Exported API (`lisptex.arith`)

Types and constants: `scaled` (±(2^31-1)), `dimension-unit`, `glue-ratio` (single float), `glue-order` (`:normal :fi :fil :fill :filll`), `+unity+ +two+ +max-dimen+ +infinity+ +inf-bad+`.

Overflow: `*arith-error*` is a sticky flag, like TeX's `arith_error`. `(with-arith-error () ...)` returns the primary value and the flag. Flagged operations return 0 unless noted.

| Function | Notes |
|---|---|
| `half x`, `round-decimals digits` | digits past the 17th ignored; result can be 65536 |
| `print-scaled s &optional stream`, `format-scaled s` | no `pt` suffix |
| `mult-and-add n x y max`, `nx-plus-y n x y`, `mult-integers a b` | |
| `x-over-n x n` → quotient, remainder | n=0 flags, returns (0, x) |
| `xn-over-d x n d` → quotient, remainder | on overflow flags and returns LuaTeX's meaningless value |
| `round-xn-over-d x n d` | font-expansion rounding |
| `badness excess total` | |
| `add-or-sub x y max negative`, `quotient n d`, `fract x n d max` | e-TeX expression primitives |
| `dimension integer fraction unit &key negative magnification` → value, too-large | full constant-to-sp path; does not touch `*arith-error*` |
| `unit-conversion`, `convert-units`, `attach-fraction`, `scale-internal-dimension`, `finish-dimension` | pieces of `scan_dimen` for the scanner |
| `make-glue-ratio excess total` | total must be nonzero |
| `scale-glue ratio amount`, `vet-glue ratio amount` | list measuring; back-end output (clamped to ±1e9) |
| `print-glue amount order &optional stream unit`, `format-glue-set ratio order` | |

Caller responsibilities:

- The scanner parses keywords and `true`; it passes `magnification` only for `true` units in DVI mode.
- `em`, `ex`, `px` and internal-dimension units go through `scale-internal-dimension`, then `finish-dimension`. `fi*` and `mu` use `attach-fraction`.
- The expression scanner does the per-factor range checks of `scan_expr` and zeroes the result when the flag is set.
- `hpack`/`vpack` decide glue sign and order. LuaTeX sets the ratio to 1.0 on any overfull box, including one with no shrink, and to 0 when there is nothing to stretch.

## Tests

```
agent-job -- nix develop -c sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-arith")'
```

```
;; Summary:
Passed:    60
Failed:     0
Skipped:    0
```

- Model properties (4000 trials each) against exact rational arithmetic, plus `print-scaled`/`round-decimals` round trip and overflow boundaries.
- `agrees-with-luatex`: fixed seed, about 15,000 generated cases run through LuaTeX 1.22.0 in INITEX mode (unit conversion incl. `true` units at three `\mag` values, `\the\dimen`, `\numexpr`, `\dimexpr`, `\divide`, `\multiply`, internal-unit factors, `\badness`, glue set, `node.dimensions`). Skipped if `luatex` is not on `PATH`. It compares values only, not error messages, and does not shrink.
- `arithmetic.c`, `scanning.c`, `printing.c` in `reference/luatex/` are identical to the snapshot the port was read from; `packaging.c` differences are outside glue setting.
- No implementation divergence was found, so there are no pinned counterexamples. The failures during development were test-side.

## Environment

`nix develop` (the repo flake): SBCL 2.6.8, parachute, check-it, LuaTeX 1.22.0.

## Known gaps

- Random numbers from `arithmetic.c` (`init_randoms`, `unif_rand`, `norm_rand`) are not ported.
- `ext_xn_over_d` and `divide_scaled_n` (font expansion, double-based) are not ported.
- Not compared with LuaTeX directly: `round-xn-over-d`, `vet-glue`, `format-glue-set`/`print-glue` (model properties or pinned strings only).
- -2^31 is outside `scaled`. Where the C code has undefined signed overflow (e.g. `half` of 2^31-1) this returns the exact result.
