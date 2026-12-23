# Report: m1-tokenizer

Module `tokens`: LuaTeX's input side. System `lisptex-tokens`, package `lisptex.tokens`, test system `lisptex-tokens/tests`.

## Status

- Offline suite: 127 assertions pass, 0 fail (16 property tests at 300 trials each; also clean at 20000 trials).
- Differential suite against the pinned `luatex` 1.22.0: 148 assertions pass, 0 fail, with 1500 generated cases per differential property.
- Six seeded bugs (mutants) were each caught by at least one test.

## What exists

| File | Contents |
| --- | --- |
| `lisptex-tokens.asd` | both systems; `asdf:test-system` fails the build on any test failure |
| `src/tokens/utf8.lisp` | `str2uni`/`uni2str` equivalents, including LuaTeX's lenient decoding |
| `src/tokens/token.lisp` | token packing (`cmd<<21 + chr`, `cs_token_flag = #x1FFFFFFF`), catcode and token constants |
| `src/tokens/catcodes.lisp` | catcode store: tables 0..32767, lazy creation, validity, init/save, group restore |
| `src/tokens/env.lisp` | engine protocol (generic functions) and `standalone-env` |
| `src/tokens/lines.lisp` | line sources: chunked reader, octets, string, stream, file, pseudo file |
| `src/tokens/input.lisp` | input stack, tokenizer state machine, `^^` notation, control sequence scanning |
| `src/tokens/print.lisp` | `show_token_list`/`print_cs` text (what `\detokenize` prints), `str_toks` |
| `tests/tokens/` | generators, two reference models, examples, properties, LuaTeX differential tests |

The code was written from `reference/luatex/tex/textoken.c`, `inputstack.c`, `textcodes.c`, `texfileio.c`, `utils/unistring.c`, `utils/managed-sa.c` semantics and `luatex.c` (`input_line`).

## Design

- **Tokens** are `(unsigned-byte 32)`; a token list is a `(simple-array (unsigned-byte 32) (*))`. `make-token` adds rather than ORs, so a `^^^^^^` code above 21 bits carries into the command field as in LuaTeX.
- **Control sequences** are ids supplied by the engine through `cs-intern`. Names are octets, not strings, because LuaTeX hashes raw bytes and a name can hold invalid UTF-8. Active characters are names prefixed with U+FFFF, as in LuaTeX; `active-cs` has a default method built on `cs-intern`.
- **Engine protocol**: the eqtb module supplies one object answering `cs-intern`, `cs-name`, `null-cs`, `par-cs`, `cs-meaning` (eq_type, equiv), `env-catcodes`, `current-catcode-table`, `end-line-char`, `escape-char`, `every-eof`, `file-ended`, `tokenizer-error`. `standalone-env` implements all of it with hash tables and records errors in a list.
- **One shared line buffer**, never cleared, with LuaTeX's `first`/`start`/`loc`/`limit` bookkeeping. This is deliberate: LuaTeX's lookahead after `^^` can read past the end of a line and sees leftovers of earlier lines; a per-level buffer gave different tokens than LuaTeX in generated cases.
- **Layering for expansion**: `get-next` sets `cur-cmd`/`cur-chr`/`cur-cs` and returns NIL when all input is exhausted; `get-token` also packs `cur-tok`; `back-input`, `push-token-list`, `push-macro` (parameter stack and `out_param` substitution), `take-raw-token` (for the `dont_expand` marker) and `input-align-state` are what `expand`/`macro_call` need.

## Exported API

- Tokens: `token`, `token-list`, `make-token-list`, `make-token`, `token-cmd`, `token-chr`, `cs-token`, `cs-token-p`, `token-cs`, `+cs-token-flag+`, `+chr-bits+`, `+chr-limit+`, `+biggest-char+`, `+cat-escape+` … `+cat-invalid+`, `+out-param-cmd+`, `+match-cmd+`, `+end-match-cmd+`, `+space-token+`, `+out-param-token+`, `+match-token+`, `+end-match-token+`, `+left-brace-limit+`, `+right-brace-limit+`.
- Catcodes: `make-catcode-store`, `catcode`, `set-catcode store table code value &optional level` (level ≤ 1 is global, LuaTeX's convention), `restore-catcodes store level`, `init-catcode-table`, `save-catcode-table`, `valid-catcode-table-p`, condition `invalid-catcode-table`.
- Protocol: the generic functions listed above, `standalone-env`, `standalone-errors`, `undefined-cs`, `active-cs-name`, `active-cs-name-char`.
- Sources: `source-read-line`, `source-last-line-p`, `source-close`, `make-line-reader`, `make-chunked-source`, `make-octets-source`, `make-string-source`, `make-stream-source`, `make-file-source`, `make-pseudo-file`.
- Input: `make-input`, `push-file in source &key kind name catcode-table eager`, `end-file-reading`, `end-input`, `push-token-list`, `push-macro`, `end-token-list`, `back-input`, `take-raw-token`, `get-next`, `get-token`, `collect-tokens`, accessors `input-cur-cmd`, `input-cur-chr`, `input-cur-cs`, `input-cur-tok`, `input-align-state`, `input-depth`, `input-state`, `input-no-new-cs`, state and token-type constants.
- Printing: `tokens-to-octets`, `tokens-to-string`, `octets-to-other-tokens`.
- UTF-8: `decode-utf8`, `utf8-size`, `push-utf8`, `codes-to-octets`, `string-to-octets`, `octets-to-codes`, `octets-to-string`.

`push-file` kinds: `:file` (first line read at once, as `start_input`), `:scantokens`, `:scantextokens` (no end-of-line character on the last line, no `\everyeof`), `:lua`, `:read` (delivers token 0 when the line ends). `catcode-table` may be a table number or `:detokenized`.

## LuaTeX behaviours found and reproduced

Each is pinned by an example test and confirmed against the binary.

- An empty file is one blank line (so `\par` under the default `\endlinechar`).
- `\endlinechar` is sampled when a file is opened for its first line, not when the line is tokenized.
- `x^^` at the end of a line with `\endlinechar=-1` gives `` ` `` (the lookahead reads the space `input_line` stores past the line).
- A superscript character that ends a line can pair with a byte left in the buffer by an earlier line.
- `^^^^zz` reports "needs four hex digits" and continues as `^^^` + rest; `^^^^^^ffffff` is accepted although above U+10FFFF.
- Invalid UTF-8 decodes to U+FFFD and advances three bytes, swallowing the following bytes (`FF a b c` reads as U+FFFD, `c`).
- `^^` notation inside a control sequence name rewrites the buffer in place; followed by a non-ASCII byte it drops that byte.
- Only spaces are trimmed from line ends, not tabs; `\r`, `\n` and `\r\n` all end a line.
- A table replaced by `\savecatcodetable`/`\initcatcodetable` inside a group loses its earlier save history but later local changes are still undone.

## Properties

Generators are integers, tuples and lists only, interpreted inside the test, so counterexamples shrink structurally.

| Property | Statement |
| --- | --- |
| `tokenizer-matches-model` | (catcode table, lines, endlinechar) tokenizes exactly as an independent TeXbook-chapter-8 model over code points |
| `hat-notation-is-transparent` | replacing any character by `^^c`, `^^xx`, `^^^^xxxx` or `^^^^^^xxxxxx`, in text or in a control sequence name, leaves the token stream unchanged |
| `stream-invariants-on-arbitrary-bytes` | on arbitrary bytes and tables: no Lisp error, only legal character commands, space tokens are always chr 32, never two spaces in a row, never a space after a control sequence that left the scanner skipping blanks |
| `tokens-independent-of-chunking` | the token stream does not depend on how the bytes arrive in read chunks |
| `tokens-independent-of-file-boundaries` | cutting a file at a line boundary into two stacked files gives the same stream |
| `lines-match-model-under-any-chunking` | line splitting equals a simple model for any chunking |
| `detokenize-then-tokenize-round-trips` | printing a generated token list and tokenizing the text under the same table gives the list back (parameter characters doubled) |
| `input-stack-matches-pushback-model` | any interleaving of `get-token`, `back-input` and `push-token-list` behaves as a pushback list over the base stream, and `align-state` balances |
| `catcode-tables-match-snapshot-model` | set local/global, group begin/end, save and init over several tables agree with a whole-table snapshot model |
| `token-packing`, `utf8-round-trip` | pack/unpack and encode/decode round trips |
| `oracle-agrees-on-pool-lines`, `oracle-agrees-on-arbitrary-bytes` | the token stream equals what `luatex --ini` reads via `token.get_next()` for the same table, `\endlinechar` and bytes |

Mutants checked (all caught): control word leaves state mid-line; trim tabs instead of spaces; restore globally overridden catcodes; wrong shift for `^^^^` in a name; blank line yields nothing; `back-input` brace accounting inverted.

A testing pitfall worth knowing for other modules: check-it caps `(integer lo hi)` at `check-it:*size*`, default 10, so values above 10 are never generated unless `*size*` is rebound. `holds` in `tests/tokens/support.lisp` rebinds it.

## Test commands and real output

Environment: `nix develop` from the repo flake (SBCL 2.6.8, parachute, check-it, LuaTeX 1.22.0).

Offline:

```sh
agent-job -- nix develop -c sbcl --noinform --non-interactive \
  --eval '(require :asdf)' --eval '(asdf:test-system :lisptex-tokens)'
```

```text
  0.020 ✔   LISPTEX.TOKENS.TESTS::TOKEN-PACKING
  0.007 ✔   LISPTEX.TOKENS.TESTS::UTF8-ROUND-TRIP
  0.005 ✔   LISPTEX.TOKENS.TESTS::UTF8-LENIENT-DECODING
  0.014 ✔   LISPTEX.TOKENS.TESTS::CATCODE-INITEX
  0.007 ✔   LISPTEX.TOKENS.TESTS::CATCODE-GROUPING-EXAMPLES
  0.115 ✔   LISPTEX.TOKENS.TESTS::CATCODE-TABLES-MATCH-SNAPSHOT-MODEL
  0.015 ✔   LISPTEX.TOKENS.TESTS::LINE-READING-EXAMPLES
  0.003 ✔   LISPTEX.TOKENS.TESTS::FILE-SOURCE
  0.011 ✔   LISPTEX.TOKENS.TESTS::LINES-MATCH-MODEL-UNDER-ANY-CHUNKING
  0.024 ✔   LISPTEX.TOKENS.TESTS::TOKENIZER-EXAMPLES
  0.003 ✔   LISPTEX.TOKENS.TESTS::EMPTY-FILE-IS-ONE-BLANK-LINE
  0.002 ✔   LISPTEX.TOKENS.TESTS::END-LINE-CHAR-IS-SAMPLED-WHEN-A-FILE-OPENS
  0.011 ✔   LISPTEX.TOKENS.TESTS::END-LINE-CHAR
  0.015 ✔   LISPTEX.TOKENS.TESTS::HAT-NOTATION-EXAMPLES
  0.015 ✔   LISPTEX.TOKENS.TESTS::HAT-NOTATION-QUIRKS
  0.006 ✔   LISPTEX.TOKENS.TESTS::INVALID-INPUT
  0.008 ✔   LISPTEX.TOKENS.TESTS::CATCODE-TABLE-SWITCHING
  0.015 ✔   LISPTEX.TOKENS.TESTS::TOKENIZER-MATCHES-MODEL
  0.021 ✔   LISPTEX.TOKENS.TESTS::HAT-NOTATION-IS-TRANSPARENT
  0.012 ✔   LISPTEX.TOKENS.TESTS::STREAM-INVARIANTS-ON-ARBITRARY-BYTES
  0.076 ✔   LISPTEX.TOKENS.TESTS::TOKENS-INDEPENDENT-OF-CHUNKING
  0.024 ✔   LISPTEX.TOKENS.TESTS::TOKENS-INDEPENDENT-OF-FILE-BOUNDARIES
  0.008 ✔   LISPTEX.TOKENS.TESTS::MACRO-PARAMETERS
  0.007 ✔   LISPTEX.TOKENS.TESTS::EVERY-EOF-AND-PSEUDO-FILES
  0.009 ✔   LISPTEX.TOKENS.TESTS::END-INPUT-AND-FILE-ENDED
  0.007 ✔   LISPTEX.TOKENS.TESTS::READ-LINES
  0.008 ✔   LISPTEX.TOKENS.TESTS::NO-NEW-CONTROL-SEQUENCES
  0.004 ✔   LISPTEX.TOKENS.TESTS::ALIGNMENT-TEMPLATE-END
  0.005 ✔   LISPTEX.TOKENS.TESTS::BACK-INPUT-KEEPS-V-TEMPLATE-LEVEL
  0.027 ✔   LISPTEX.TOKENS.TESTS::INPUT-STACK-MATCHES-PUSHBACK-MODEL
  0.018 ✔   LISPTEX.TOKENS.TESTS::DETOKENIZE-EXAMPLES
  0.029 ✔   LISPTEX.TOKENS.TESTS::DETOKENIZE-THEN-TOKENIZE-ROUND-TRIPS
  0.012 ✔   LISPTEX.TOKENS.TESTS::ORACLE
;; Summary:
Passed:   127
Failed:     0
Skipped:    0
```

The four oracle tests are skipped in this run; parachute counts each skip as a pass, so "Skipped: 0" is its accounting, not a claim that they ran.

With the LuaTeX oracle (one `luatex --ini` process per case, about 3 minutes at 1500 trials):

```sh
LISPTEX_ORACLE_TRIALS=1500 agent-job -- nix develop -c sbcl --noinform --non-interactive \
  --eval '(require :asdf)' --eval '(asdf:test-system :lisptex-tokens)'
```

```text
  0.871 ✔     LISPTEX.TOKENS.TESTS::ORACLE-PINNED-QUIRKS
  0.633 ✔     LISPTEX.TOKENS.TESTS::ORACLE-INVALID-UTF8
 86.227 ✔     LISPTEX.TOKENS.TESTS::ORACLE-AGREES-ON-POOL-LINES
 85.486 ✔     LISPTEX.TOKENS.TESTS::ORACLE-AGREES-ON-ARBITRARY-BYTES
Passed:   148
Failed:     0
Skipped:    0
```

`LISPTEX_TRIALS=<n>` changes the offline trial count (default 300).

## Known gaps

- **Outer macros and `dont_expand`**: `check_outer_validity` and the `dont_expand` branch of `get_next_tokenlist` need command codes owned by eqtb/expansion. Hooks are in place (`cs-meaning`, `file-ended`, `take-raw-token`, `input-no-new-cs`); the expansion module must wrap `get-next`.
- **Alignment templates**: `get-next` maintains `align-state` but does not insert the `v_j` template when `&`/`\cr` arrives at `align-state = 0`; the caller checks after each `get-next`.
- **Terminal input**: no interactive level. When the stack empties `get-next` returns NIL; the engine decides about "job aborted, no legal \end found".
- **Lua input** (`tex.print` family): the `:lua` kind and the per-line catcode table exist, but partial lines (`tex.sprint`), token and node injection, and LuaTeX's `> -0xFF` single-catcode override are M2 work.
- **Buffer leftovers**: bytes never written by any line read as 0 here. LuaTeX's buffer is uninitialised memory that also holds the command line, so a lookahead reaching such a byte is not guaranteed to match; none did in 3000 differential cases, where the surrounding driver file is replayed on both sides.
- **Oracle blind spot**: control sequence names containing a NUL byte cannot be predefined through the Lua token library, so those cases are passed over in the differential tests (they are covered by the offline model).
- **Error reporting**: errors go to `tokenizer-error` with a keyword; help texts, `deletions_allowed`, and the exact number of repeated "invalid utf-8 sequence" reports during control sequence rescans are not modelled.
- **Callbacks**: `process_input_buffer` and per-file reader callbacks are not called; a custom `source-read-line` method is the intended seam.
- **Performance**: hot paths carry type declarations, but the engine protocol is generic-function dispatch and `firm-up-line` copies each line once. Not measured.
- **Printing**: no `\newlinechar` handling and no length limit in `tokens-to-octets`; `\tracingonline`-style truncation belongs to the printer module.
- The differential tests leave a small `lisptex-tokens-oracle-*` directory in the system temp directory.
