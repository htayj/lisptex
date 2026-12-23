# m4-dvi: DVI writer and parser

## What exists
`lisptex-dvi` (package `lisptex.dvi`), no dependencies.

- Writer: preamble, bop/eop back pointers, font definitions (first use and postamble), specials (xxx1/xxx4), postamble, 223 padding, max stack depth, push/pop cancellation, TeX82 sections 607-615 movement reuse with the `dvi_buf_size` flush window.
- Parser: all DVI opcodes, validates back pointers, postamble, trailer and stack balance; signals `dvi-error`.

## Decision for the lead: LuaTeX does not reuse w/x/y/z
In LuaTeX's `dvigen.c` the reuse search in `movement()` is wrapped in `if (false)`, so it emits only `right`/`down`. The default here is `:optimization :tex`, as the brief asked. **For byte parity with LuaTeX, the engine must pass `:optimization :none`.**

## API
- Streaming: `make-dvi-writer (&key optimization buffer-size comment magnification numerator denominator max-stack-depth)`, `define-font`, `begin-page (&key counts width height-plus-depth)`, `set-char (w font code x y width &key advance-p)`, `set-rule (w x y width height &key advance-p)`, `put-special (w x y bytes)`, `move-to (w x y)`, `push-level`, `pop-level`, `end-page`, `finish-dvi` (returns octets; empty when no page was shipped).
- Data: `document`, `page`, `dvi-font`, `glyph`, `rule`, `dvi-special`, `move`, `+push+`, `+pop+`; `write-command`, `write-dvi`.
- Reading: `parse-dvi (octets &key char-width)`, `page-marks`.

## Contract for the caller
- Positions are absolute DVI coordinates in sp: origin at the DVI reference point, y grows downward. Any 1in or h/v offset is the caller's job.
- A rule's (x, y) is its bottom left corner. Rules without positive width and height emit nothing.
- `move-to` emits movement with no mark. TeX82's `vlist_out` does this before entering a child box (`synch_v`), so it is needed to match `tex` byte for byte.
- The default comment is empty; pass LuaTeX's ` LuaTeX output YYYY.MM.DD:HHMM` string if wanted.
- DVI stores no character widths, so `parse-dvi` needs `char-width` `(font code) -> sp` for correct x positions.

## Test command
`agent-job -- nix develop -c sbcl --non-interactive --eval '(require :asdf)' --eval '(push (truename ".") asdf:*central-registry*)' --eval '(asdf:test-system "lisptex-dvi")'`

## Real output (forced rebuild of `lisptex-dvi`, then tests)
```
  0.107 ✔ LISPTEX.DVI.TESTS::WRITE-PARSE-ROUND-TRIP
  0.065 ✔ LISPTEX.DVI.TESTS::ROUND-TRIP-WITHOUT-OPTIMIZATION
  0.063 ✔ LISPTEX.DVI.TESTS::ROUND-TRIP-WITH-TINY-OUTPUT-WINDOW
  0.205 ✔ LISPTEX.DVI.TESTS::PARSE-THEN-WRITE-IS-BYTE-IDENTICAL
  0.080 ✔ LISPTEX.DVI.TESTS::OPTIMIZATION-NEVER-MOVES-ANYTHING
  0.242 ✔ LISPTEX.DVI.TESTS::DENSE-MOVEMENT-REUSE-PRESERVES-POSITIONS
  0.003 ✔ LISPTEX.DVI.TESTS::TEX82-SECTION-604-EXAMPLE
  0.011 ✔ LISPTEX.DVI.TESTS::MOVEMENT-ARGUMENT-WIDTHS
  0.004 ✔ LISPTEX.DVI.TESTS::FLUSHED-MOVEMENTS-ARE-NOT-REWRITTEN
  0.004 ✔ LISPTEX.DVI.TESTS::EMPTY-GROUP-IS-CANCELLED
  0.008 ✔ LISPTEX.DVI.TESTS::MALFORMED-INPUT-SIGNALS-DVI-ERROR
  0.245 ✔ LISPTEX.DVI.TESTS::TEX82-OUTPUT-IS-REPRODUCED-BYTE-FOR-BYTE
  0.259 ✔ LISPTEX.DVI.TESTS::LUATEX-OUTPUT-IS-REPRODUCED-BYTE-FOR-BYTE
;; Summary:
Passed:    31
Failed:     0
Skipped:    0
```

The two byte-for-byte tests compile a multi-page plain document with `tex` (`:tex`) and `luatex` (`:none`), parse it with TFM widths, rewrite it and compare. They skip if the binaries or `kpsewhich` are not on PATH or `LISPTEX_TEXBIN`.

Mutation check: disabling movement pruning fails the properties; disabling the register restriction is caught only by `dense-movement-reuse-preserves-positions`.

## Known gaps
- `buffer-size` defaults to 16384 (TeX Live's `tex`). The `dvigen.c` read declares 800; it was not checked whether LuaTeX overrides it at startup. It only affects `:tex` reuse and has no effect with `:none`.
- No right-to-left direction handling beyond `:advance-p nil` (`put_char`/`put_rule`).
- Not implemented from LuaTeX: the `dvi_output` callback special, the `opentype={enc=gid}` special and glyph-index output.
- Real-file parsing is tested with TFM fonts only.
- Parsed pages all carry the postamble's maximum width and height, since DVI has no per-page size.
- Not tested: fonts with number >= 65536, more than 65535 pages.
- `lisptex-dvi.asd` `test-op` signals an error on failure.
