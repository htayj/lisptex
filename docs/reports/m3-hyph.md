# m3-hyph: per-language Liang hyphenation and exceptions

## What exists

- `lisptex-hyph.asd`: ASDF systems `lisptex-hyph` and `lisptex-hyph/tests` (no runtime dependencies outside SBCL).
- `src/hyph/`:
  - `package.lisp`: package `lisptex.hyph` and exported symbols.
  - `utf8.lisp`: UTF-8 byte-length accounting (`+max-pattern-bytes+` = 254), Unicode codepoint helpers, condition `hyph-error`, and LuaTeX's `normalize-hyphen-min` (`<= 0` or `>= 255` maps to `255`).
  - `patterns.lisp`: `hyphen-dict`, UTF-8 Liang pattern parser (`lang.patterns` syntax), linear-time BFS Aho-Corasick compiler with pre-merged right-aligned suffix level vectors in CSR flat fixnum arrays, `serialize-patterns` (`hnj_serialize`), and `hnj-match-levels`.
  - `language.lisp`: `language-table` (up to `+max-tex-languages+` = 16384, allocatable IDs `0..16382`, INITEX ASCII `lccode` defaults), `tex-language`, `hjcode`/`lccode` resolution (including `1..32` length-count modifiers and `\savinghyphcodes` snapshotting), `clean-hyphenation` / `lang-clean`, exception loading and serialization (`-`, `=`, `{pre}{post}{replace}`, `{pre}{post}{replace}[0-9]`), `hyphen-break` struct, `hyphenate-word`, `hyphenate-word-discretionaries`, and `apply-hyphenation-breaks`.
- `tests/hyph/`:
  - `package.lisp`: package `lisptex.hyph.tests`.
  - `properties.lisp`: `check-it` structured AST generators (multi-script 1/2/3/4-byte UTF-8 alphabet, pattern ASTs, exception ASTs) and model properties against an independent `O(N^2 * |P|)` naive quadratic substring pattern matcher, serialization round-trip, hyphen-min bounds, and exception-overrides-patterns invariants.
  - `unit.lisp`: deterministic unit tests for language ID allocation, `hjcode` vs `lccode` isolation, `clear_patterns` nil-vs-empty-string behavior, conflicting pattern overwrite, overlong (`>= 255` byte) pattern filtering, `normalize-hyphen-min`, `{pre}{post}{replace}[d]` penalty scaling, consecutive `{}{}{}` and `--`, `=` literal hyphens, `\uchyph`, `\hjcode` `1..32` length modifiers, and `skip-exception` restart recovery.
  - `oracle.lisp`: differential oracle tests against reference LuaTeX 1.22.0 (`lang.new()`, `lang.patterns()`, `lang.hyphenation()`, `lang.sethjcode()`, `lang.hyphenate()`) across all 20 real `hyph-utf8` pattern/exception sets in `pkgs.texliveSmall` (3,000 generated words) plus 200 generated `{pre}{post}{replace}[d]` discretionary languages (~700 words), comparing full interleaved glyph and discretionary `{pre, post, replace, penalty}` streams.

## Exported API (`lisptex.hyph`)

Constants, types, and conditions:
- `+max-tex-languages+` (`16384`), `+max-word-len+` (`65536`), `+max-pattern-bytes+` (`254`), `codepoint` (`(integer 0 #x10FFFF)`), `hyph-error`, `skip-exception` (restart).

| Symbol | Notes |
| --- | --- |
| `normalize-hyphen-min n` | LuaTeX `norm_min`: returns `255` when `n <= 0` or `n >= 255`, else `n` |
| `string-to-codepoints str`, `codepoints-to-string seq`, `utf8-byte-length str &optional start end` | Unicode scalar / UTF-8 helpers |
| `make-language-table`, `*language-table*`, `with-language-table`, `reset-language-table` | Per-engine language registry + INITEX `lccode` table |
| `set-lc-code cp val &optional table`, `get-lc-code cp &optional table` | Fallback lowercase table used when a language has no dedicated `hjcode` table |
| `lang-new &optional id table saving-hyph-codes` | LuaTeX `lang.new([id])`; signals `hyph-error` if out of range / full |
| `new-language n &optional table saving-hyph-codes`, `get-language n &optional table saving-hyph-codes` | C-level `texlang.c` constructors (return `nil` on invalid ID) |
| `lang-id`, `lang-pre-hyphen-char`, `lang-post-hyphen-char`, `lang-pre-exhyphen-char`, `lang-post-exhyphen-char`, `lang-hyphenation-min` | Per-language accessors (`setf`-able except `lang-id`) |
| `lang-set-hjcode lang cp &optional val`, `lang-get-hjcode lang cp`, `hj-codes-from-lc-codes lang` | Per-language `\hjcode` table; first `lang-set-hjcode` allocates an empty `hjcode` table (does not copy `lccode`, matching `textcodes.c`) |
| `lang-patterns lang &optional str`, `load-patterns`, `lang-clear-patterns`, `clear-patterns` | 1-arg `lang-patterns` serializes (`nil` before first load, `""` after clear); 2-arg loads UTF-8 Liang patterns |
| `lang-hyphenation lang &optional str`, `load-hyphenation`, `lang-clear-hyphenation`, `clear-hyphenation` | 1-arg `lang-hyphenation` returns `nil` or space-prefixed exception string; 2-arg loads exceptions |
| `lang-clean lang str`, `clean-hyphenation lang str` | LuaTeX `lang.clean`: strips `-`, turns `=` into `-`, reduces `{pre}{post}{replace}[d]` to `replace`, applies `hjcode` |
| `hyphen-break` (`position`, `replace-count`, `pre`, `post`, `replace`, `penalty`) | Discretionary break descriptor |
| `hyphenate-word lang codepoints &key left-hyphen-min right-hyphen-min uc-hyph hyphen-penalty exception-penalty` | Returns `(values break-positions hyphen-breaks)` for a word given as a list (or vector) of codepoints |
| `hyphenate-word-discretionaries lang codepoints &key ...` | Returns `hyphen-breaks` directly |
| `apply-hyphenation-breaks codepoints breaks` | Produces interleaved list of surviving codepoint integers and `hyphen-break` structs matching `lang.hyphenate` node output |

### Verified LuaTeX C-Source Subtleties

- **Conflicting patterns overwrite**: despite the warning message `"a conflicting pattern has been ignored"` in `hyphen.c` (`hyppat_insert`), LuaTeX frees the old `hyppat` and stores the new one; `lisptex.hyph` matches the actual overwrite behavior.
- **Repeated `hnj_hyphen_load` without `clear_patterns`**: upstream `hyphen.c` clears `dict->state_num` at the end of `hnj_hyphen_load` without resetting `dict->states`, leaving stale transitions ahead of newly added transitions in `states[0]` when `lang.patterns` is called incrementally without `clear_patterns`. `lisptex.hyph` recompiles the Aho-Corasick CSR automaton cleanly from `dict->patterns`, preserving exact agreement with the naive quadratic matcher across incremental loads while matching LuaTeX identically on single loads, `clear_patterns` + load, and format undump.
- **Exception gating vs break filtering**: in `texlang.c`, `wordlen >= lhmin + rhmin` and `(hmin <= 0 || wordlen >= hmin)` gate entering hyphenation even for exception words, but once entered, `do_exception` emits all exception breaks without filtering individual positions against `lhmin`/`rhmin`.
- **`\hjcode` in `1..32` when `hyphenation_min < 0`**: reproduces `texlang.c` lines 1042–1059 verbatim, including `if (hmin < 0) rhmin = 1;`.
- **Oracle invocation**: `texlua` (`luatex --luaonly`) leaves `node = nil` and segfaults on `lang.new()` because `hjcode_heads` / `lccode_head` are uninitialized in `--luaonly` mode. Running the generated Lua scripts via `luatex --ini --interaction=batchmode` (`\directlua{...; os.exit(0)}`) exercises `lang.new()` and `lang.hyphenate()` directly against LuaTeX 1.22.0 with zero output/log artifacts.

## Tests

Environment: `nix develop` (repo `flake.nix`: SBCL 2.6.8, `parachute`, `check-it`, `LuaTeX 1.22.0` + `hyph-utf8` from `pkgs.texliveSmall`).

Command:
```sh
agent-job -- nix develop -c sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-hyph")'
```

Real output:
```text
        ？ LISPTEX.HYPH.TESTS::HYPH-PROPERTIES
        ？   LISPTEX.HYPH.TESTS::AGREES-WITH-NAIVE-QUADRATIC-MATCHER
  0.301 ✔     (true (check-it (generator (pattern-trial-ast)) #'agrees-with-naive-p :regression-file ()))
  0.304 ✔   LISPTEX.HYPH.TESTS::AGREES-WITH-NAIVE-QUADRATIC-MATCHER
        ？   LISPTEX.HYPH.TESTS::PATTERN-SERIALIZATION-ROUND-TRIP
  0.101 ✔     (true (check-it (generator (pattern-trial-ast)) #'serialized-patterns-round-trip-p :regression-file ()))
  0.102 ✔   LISPTEX.HYPH.TESTS::PATTERN-SERIALIZATION-ROUND-TRIP
        ？   LISPTEX.HYPH.TESTS::HYPHEN-MIN-BOUNDS-PROPERTY
  0.125 ✔     (true (check-it (generator (pattern-trial-ast)) #'pattern-bounds-respected-p :regression-file ()))
  0.127 ✔   LISPTEX.HYPH.TESTS::HYPHEN-MIN-BOUNDS-PROPERTY
        ？   LISPTEX.HYPH.TESTS::EXCEPTIONS-OVERRIDE-PATTERNS
  0.157 ✔     (true (check-it (generator (exception-override-trial-ast)) #'exceptions-override-patterns-p :regression-file ()))
  0.159 ✔   LISPTEX.HYPH.TESTS::EXCEPTIONS-OVERRIDE-PATTERNS
  0.696 ✔ LISPTEX.HYPH.TESTS::HYPH-PROPERTIES
        ？ LISPTEX.HYPH.TESTS::HYPH-UNIT
  0.108 ✔ LISPTEX.HYPH.TESTS::HYPH-UNIT
        ？ LISPTEX.HYPH.TESTS::HYPH-ORACLE
        ？   LISPTEX.HYPH.TESTS::AGREES-WITH-LUATEX-ON-HYPH-UTF8-CORPUS
  0.000 ✔     (true (>= (length langs) 8))
  0.000 ✔     (is = (length cases) (hash-table-count oracle-map))
  0.000 ✔     (is equal '() (nreverse mismatches))
  1.184 ✔   LISPTEX.HYPH.TESTS::AGREES-WITH-LUATEX-ON-HYPH-UTF8-CORPUS
        ？   LISPTEX.HYPH.TESTS::AGREES-WITH-LUATEX-ON-GENERATED-DISCRETIONARIES
  0.000 ✔     (is = (length cases) (hash-table-count oracle-map))
  0.000 ✔     (is equal '() (nreverse mismatches))
  0.234 ✔   LISPTEX.HYPH.TESTS::AGREES-WITH-LUATEX-ON-GENERATED-DISCRETIONARIES
  1.418 ✔ LISPTEX.HYPH.TESTS::HYPH-ORACLE

;; Summary:
Passed:    82
Failed:     0
Skipped:    0
```

## Known gaps

- Paragraph node-list segmentation and mutation (`hnj_hyphenation`, `find_next_wordstart`, `valid_wordend`, `compound_word_break`, `\hyphenationbounds`, `\automatichyphenmode`, `\compoundhyphenmode`, and the `hyphenate` Lua callback) belong to the M3 node-list paragraph pipeline once the `node`, `font`, and `callback` modules exist; `hyphenate-word` and `apply-hyphenation-breaks` provide the per-word engine they call.
- Format serialization (`dump_language_data` / `undump_language_data`) is deferred to M6 (`lang-patterns` and `lang-hyphenation` already expose the exact serialized strings that `texlang.c` dumps).
- CFFI registration of the `lang` Lua library table (`luaopen_lang` in `llanglib.c`) belongs to the Lua bridge / M3 integration layer wrapping `lisptex.hyph`.
