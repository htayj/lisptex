# m3-tfm: fonts module, first part

## What exists

System `lisptex-fonts` (package `lisptex.fonts`, `src/fonts/`):

- TFM and OFM level 0 parser with every check of `read_tfm_info`, and a writer (`write-tfm`).
- Metrics: scaling with TeX's `store_scaled`, `at` size and `scaled` factor, the 2048pt fallback,
  font parameters, charlists, extensible recipes and LuaTeX's `vert_variants` order.
- Lig/kern: translation of programs into per-character lists, left and right boundary characters,
  all ligature opcodes, and LuaTeX's two passes (ligatures, then kerns) over a single-font word.
- VF/OVF parser (`do_vf`) and packet interpreter (`do_vf_packet`).

## Reference version

The source of truth is `reference/luatex/` (pinned svn74917, LuaTeX 1.22.0). Upstream `master`
differs in one observable way: `master` validates `char_info` words of nonexistent characters
(`width_index = 0`), while 1.22.0 skips them unchecked. This module follows 1.22.0.

## LuaTeX behaviour reproduced on purpose

- A kern between the left boundary and the first character is dropped.
- Ligature and kern steps for the same pair both exist; the ligature pass runs first, so
  program order between a ligature and a kern does not matter (unlike TeX82).
- Ligature opcodes 64..127 are stored as `op - 128`.
- A lig/kern program in which `next_char` equals the right boundary character matches both the
  boundary and the real character.

## Exported API

| Area | Symbols |
| --- | --- |
| Load | `load-tfm octets &key name size` (`size` as in TeX: sp, or minus the `scaled` factor) |
| Raw file | `parse-tfm`, `write-tfm`, `tfm-file`, `char-word`, `lk` and accessors |
| Font | `font-*` accessors, `find-char`, `char-exists-p`, `font-param`, `next-larger`, `recipe-variants` |
| Character | `metric-*`, `recipe-*`, `lig-*`, `kern-pair-*`, `+left-boundary+` (-1), `+right-boundary+` (-2) |
| Lig/kern | `apply-lig-kern`, `apply-ligatures`, `apply-kerns`, `find-ligature`, `find-kern`, `glyph`, `kern` |
| VF | `parse-vf octets font load-font`, `run-packet font-id code resolve`, `vf-*`, `local-font-*` |
| Arithmetic | `make-scaler`, `scale-fix`, `xn-over-d` |
| Conditions | `tfm-error`, `vf-error`, `vf-fatal-error` (`font-error-reason`), `font-size-too-large`, `vf-warning`, `ligature-loop` |

Caller obligations:

- `tfm-error`: the caller prints TeX's "not loadable" error and uses the null font.
- `vf-error`: LuaTeX ignores the rest of the VF; packets already built stay in `(font-vf font)`.
- `vf-fatal-error`: LuaTeX stops the run.
- `load-font` is called as `(name area scaled-size)` and returns `(values positive-id font)`.
- `apply-ligatures` signals `ligature-loop` after `max-steps` (10000). LuaTeX has no limit.

## Tests

Full run, with `tftopl` appended to `PATH` (the dev shell's `texliveSmall` does not ship it):

```sh
tools=$(nix build --no-link --print-out-paths --impure --expr \
  'with (builtins.getFlake "nixpkgs").legacyPackages.x86_64-linux;
   texliveBasic.withPackages (t: [ t.collection-fontutils ])' | grep -v -- -man)
agent-job -- nix develop -c bash -c "PATH=\$PATH:$tools/bin sbcl --non-interactive \
  --eval '(require :asdf)' --eval '(asdf:test-system \"lisptex-fonts\")'"
```

The run recorded here used a locally built superset of that environment
(`collection-fontutils`, `collection-luatex`, `tex`, `omegaware`,
`collection-fontsrecommended`, `knuth-local`); the shorter expression above was not run as written.
`tftopl` came from nixpkgs' registry `nixpkgs` flake, not from the project's pin. `luatex` and the
font files came from the dev shell.

```
;; Summary:
Passed:    111
Failed:     0
Skipped:    0
```

Plain `agent-job -- nix develop -c sbcl --non-interactive --eval '(require :asdf)' --eval
'(asdf:test-system "lisptex-fonts")'`:

```
;; Summary:
Passed:    56
Failed:     0
Skipped:    0
```

In the plain run the `tftopl` comparison prints `SKIP: tftopl or kpsewhich not on PATH`
(parachute does not count it under `Skipped`). The other 55 checks of the full run are that test.

Coverage of the properties:

- Writer/reader round trip; scaling against an exact rational model; `xn-over-d`.
- Lig/kern against an independent interpreter of the raw program, including looping programs.
- Against live `luatex`: 600 generated TFM/OFM via `font.read_tfm`; 1500 mutated files (same
  accept/reject decision and same contents); ligatures and kerns in typeset `\hbox`es for more
  than 1000 words, with and without `\noboundary`; 300 generated and 3 real VFs via `font.read_vf`.
- Against `tftopl`: cmr10, cmbx10, cmti10, cmtt10, cmmi10, cmsy10, cmex10, cmr5, lasy10, msam10,
  msbm10, ptmr7t, ecrm1000, tcrm1000.

`LISPTEX_KEEP_SCRATCH=1` keeps the oracle's working directories.

## Known gaps

- Lig/kern works on a run of character codes. Discretionaries (`handle_lig_nest`, disc cases of
  `handle_lig_word`), ghosts, mid-word `\noboundary`, `\discretionaryligaturemode` and the
  `ligaturing`/`kerning` callbacks belong with the node module and are not implemented.
- `run-packet` ignores font expansion (`ex_glyph`). Packet commands that only Lua-defined fonts
  produce (pdf, lua, image, node, scale) are not handled.
- `run-packet` positions have no oracle comparison (no backend yet); it has one unit test.
- The VF parser is not compared with `luatex` on malformed input, since `font.read_vf` is a
  separate code path from `do_vf`.
- `set_no_ligatures`, `\tagcode`, expansion and letterspacing are not implemented.
- `font.read_tfm` table conversion is only modelled inside the test oracle; the Lua `font`
  library will need it as real code.
