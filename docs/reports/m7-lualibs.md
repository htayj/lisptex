# Report: m7-lualibs

A lisptex Lua state now has every name texlua has in its non-TeX libraries, and random call sequences give the same results in both. `lisptex-lua` strings are byte-exact.

## What exists

- `lisptex-lua`, changed:
  - Strings cross the binding as octets. UTF-8 is decoded only when asked for.
  - SBCL's float traps are masked while Lua runs and restored inside Lisp callbacks. Without this, `1/0` in Lua signalled a Lisp `division-by-zero` inside `lua_pcallk`. This goes beyond "byte-exact strings", so it is a separate commit.
- `src/lualibs/modules.nix`, plus 4 lines in `flake.nix`; `flake.lock` is unchanged. It builds one `lualibs.so`, found through `LISPTEX_LUALIBS`.
- `lisptex-lualibs` (`src/lualibs/`):
  - `libraries.lisp`: opens the libraries and holds the per-state settings.
  - `system.lisp`: the system calls behind `os`.
  - `support`, `string`, `fio` (`fio` and `sio`), `os`, `lua` and `searchers` `.lua`: LuaTeX's additions.
  - `core.lua`: what `luatex-core.lua` does to `io`, `os`, `lfs`, `md5` and others.
- `tests/lualibs/`: 17 oracle properties, 4 key-set comparisons, 12 unit tests.

### Why the C code is not taken from the nixpkgs Lua packages

They are not what LuaTeX uses: lpeg is 1.1.0 against LuaTeX's 1.0.1, lfs is 1.9.0 against a patched 1.7.0, `lua-zlib` has a different API, and lzlib, lgzip and slnunicode are missing. nixpkgs' Lua also lacks `bit32`, `module` and the old `math` functions. `lualibs.so` is therefore compiled from the TeX Live source that `pkgs.texlive.bin.luatex` pins, against nixpkgs' `lua5_3`.

`lgzip.c` has two memory-safety patches: a file is no longer freed twice after a failed close, and a failed read no longer adds -1 to a buffer length. Both bugs can crash texlua.

## API

### `lisptex.lua`: changes other modules must know about

This replaces what `m2-luabind.md` says about strings.

- `lua-to-lisp`, `lua-eval`, `lua-do-string`, `lua-do-file`, `lua-call`, `lua-wrap-lisp-function` and `lua-push-lisp-function` take `:strings`, one of `:octets` (default), `:utf-8` or `:latin-1`. `define-lua-library` and `define-lua-metatable` accept it as an option.
- **By default Lua strings now arrive as octet vectors, not Lisp strings.** `lua-call-global` and `lua-call-ref` always return octets.
- Converted tables use the hash test `lua-key-equal`, under which a Lisp string key equals its UTF-8 octets.
- `lua-to-string` and `lua-push-string` take `:encoding`. `lua-to-string` signals `lua-argument-error` on invalid UTF-8.
- Names, chunk names and file names may be strings or octets.
- Condition messages are decoded for reading, with U+FFFD for invalid bytes. `lua-condition-error-object` keeps the exact octets.
- New exports: `octets`, `lua-string-designator`, `lua-octets`, `lua-text`, `lua-key-equal`, `make-lua-table`, `lua-call`.

### `lisptex.lualibs`

- `(make-luatex-state &rest options)` returns a state and its `libraries` object. `(with-luatex-state (state libraries . options) ...)` also closes it.
- The engine should call `(open-libraries state &key ...)`, install its own libraries, then call `(finish-libraries state libraries)`. The options are:

| Option | Meaning |
|---|---|
| `:shell-escape` | `:unrestricted` (default), `:restricted` or `:disabled` |
| `:safer` | as `--safer` |
| `:debug-library` | whether `debug` is opened (default true) |
| `:kpse-used` | whether file access goes through the `kpse` table |
| `:command-filter` | function of a command, as `shell_cmd_is_allowed`: returns a status and the command to run |
| `:module-finder` | the kpse searcher hook: function of a name (octets) and `"lua"` or `"clua"`, returning a path or `nil` |
| `:startup-file`, `:self-directory`, `:arguments`, `:script-index` | `lua.startupfile`, `os.selfdir` and `arg` |

- With `:kpse-used t` and `:shell-escape :restricted`, the globals `kpse` and `texio` must exist before `finish-libraries`.
- Accessors: `libraries-shell-escape`, `-safer-p`, `-debug-library-p`, `-kpse-used-p`, `-command-filter`, `-module-finder`, `-call-level`, `-bytecodes`, `-names`, `-functions`. The last three hold `lua.bytecode`, `lua.name` and the functions table.
- `(set-arguments state arguments &key script-index)`; condition `modules-not-found`.

## Tests

    agent-job -- nix develop -c make test

    === summary ===
    PASS      lisptex-harness             8s
    PASS      lisptex-arith               2s
    PASS      lisptex                     0s
    PASS      lisptex-dvi                 2s
    PASS      lisptex-fonts               3s
    PASS      lisptex-lua                 1s
    PASS      lisptex-lualibs             4s
    PASS      lisptex-pdfobj              3s

Counts from the individual logs: `lisptex-lua` 158 passed, 0 failed; `lisptex-lualibs` 68 passed, 0 failed.

- Each property generates call sequences, runs them in a live texlua and in a lisptex state, and compares results, error messages and files exactly. `LUALIBS_TRIALS` sets the trials per property (default 150).
- Higher counts run by hand, all passing: 1500 to 8000 for the libraries that only compute; 300 to 400 for `gzip`, `lfs` and `os`.
- 16 bugs were planted in the Lua sources. 14 were caught at once. The other two (argument numbering in method-call errors, and `os.spawn` with a `[0]` entry) led to new generator cases, which catch them.

## Names compared with texlua

Compared with texlua, and with `luatex --ini` in its default (restricted), `--shell-escape` and `--no-shell-escape` modes. `--safer` was not compared by key set; a unit test covers part of it.

Inside this module's libraries nothing is missing and nothing is extra. The tables below belong to other modules and are absent. The number is how many names each holds, nested ones included.

- texlua: callback (3), ffi (23), font (16), fontloader (7), img (11), kpse (20), lang (15), ltn12 (27), mbox (8), mime (25), mplib (16), pdfe (36), pdfscanner (1), socket (190), status (3), tex (3), texconfig (0), texio (4), vf (12), zip (7).
- luatex adds node (218), pdf (106), token (42) and more of tex (120); it lacks ffi, mbox and socket in restricted mode.

`ffi`, `ltn12`, `mbox`, `mime`, `socket` and `zip` are not TeX libraries but were not in the brief. They need an owner.

## Known gaps

Differences from texlua:

- **Identifiers with bytes above 127.** TeX Live patches Lua to allow `local é = 1`; nixpkgs' Lua rejects it. LuaLaTeX packages may rely on this. I recommend building `liblua` with that patch in the flake.
- `tonumber` error messages differ, because LuaTeX's `ffi` wraps the function.
- Errors raised inside `luatex-core.lua` code carry our chunk name and line. The tests treat the two as equal.
- Errors from our Lua-written functions may name a different position or function when they are called as a tail call.
- `loadfile` and `dofile` do not report files to the recorder, and LuaTeX's batch-mode behaviour is not implemented.
- Negative `os.sleep` times are treated as 0.

LuaTeX behaviour that is undefined, crashes or hangs, so the generators avoid it:

- `string.explode` on strings containing NUL, `sio` multi-byte reads at position 0, and negative counts to `readbytes`.
- `unicode.utf8` and `unicode.grapheme` matching on malformed UTF-8, which can loop forever. All `unicode` tests therefore use valid UTF-8.
- `z:decompress` with input after the end of the stream, which never returns.
- `gzip`: reading a file opened for writing, closing one after reading past its end, and seeking twice without a write between.
- `lpeg.Cmt` inside `#patt` fails an assertion in lpeg 1.0.1 and **aborts the process, SBCL included**. texlua aborts too. Compiling with `NDEBUG` avoids it, but then results differ from texlua's abort, so I left it as upstream.

The infinite loops and the abort apply to lisptex as well, since it runs the same C code.

## For other test authors

- check-it clips `(integer lo hi)` to `check-it:*size*`, 10 by default, so `(integer 0 255)` only yields 0 to 10. Bind `*size*` higher.
- check-it shrinks constant lists destructively.
- ASDF timestamps have one-second resolution. A bug planted in the same second as a build is not recompiled, and so seems to survive.
