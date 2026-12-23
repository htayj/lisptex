# Report: m2-lualink

A lisptex Lua state now runs on the same Lua as LuaTeX, and has `kpse`, the kpse searchers and `lang`.

## liblua

`flake.nix` builds `liblua.so.5.3` from `libs/lua53/lua53-src` in `pkgs.texlive.bin.luatex.src` with the defines of `m4/kpse-lua53-flags.m4`, plus a `lua` binary for `scripts/env/verify.sh`. `LISPTEX_LUA_LIB`, `LISPTEX_LUA_INCLUDE` and `lualibs.so` use it. (The source is in `libs/lua53`, not `texk/web2c/luatexdir/lua53`.) `flake.lock` is unchanged.

Differences between that source and stock 5.3.6 (`TLpatches`):

| File | Change | Visible from Lua |
|---|---|---|
| `lctype.h` | bytes above 127 are letters | yes: identifiers, fields, labels, `3é` is a malformed number |
| `liolib.c` | includes `unistd.h` | no |
| `lopcodes.h`, `lundump.h` | symbols exported | no |

The defines also matter: `LUA_COMPAT_MODULE` and `LUA_COMPAT_5_2` give `module`, `bit32` and the old `math` functions, `LUAI_HASHLIMIT=6` changes string hashing, and the default search paths are upstream's instead of nixpkgs'. `prop-lua-patches` compares random chunks with texlua; it fails against stock nixpkgs Lua.

## lisptex-luakpse

- `(install-kpse-library state libraries &key instance make-instance record-input record-output)`: the global `kpse`, `kpse.new` objects, and the `require` searchers. Call it between `open-libraries` and `finish-libraries`. Pass `:instance` for a TeX run, leave it out for texlua behaviour. `check_permission` follows the libraries' shell-escape setting and command filter.
- `(install-lang-library state &key language-table current-language saving-hyph-codes hyphenate)`: the global `lang`. `current-language` is what `lang.clean(string)` uses (default: language 0). `hyphenate` is the raw function for `lang.hyphenate`; without it that function raises an error.
- `(lua-language state index)`, `kpse-binding-instance`, `lang-binding-table`.

## Changes in lualibs

- `libraries.lisp`: a module finder may return `:inactive`, which falls back to `package.path`.
- `searchers.lua`: errors from the stock searchers no longer carry this chunk's position, and module names are cut at NUL, as in `luainit.c`.
- `modules.nix`: takes `texlua` instead of `lua5_3`.

## Gaps

In other modules:

- **lisptex-kpse: `$progname` is per instance.** kpathsea keeps it in the process environment, so in LuaTeX a later `kpse.set_program_name(x, p)` or `kpse.new(x, p)` changes the paths that other instances have not yet initialised. The properties therefore drive either the default instance or one `kpse.new` object.
- **lisptex-kpse: `show_path` after a rename.** When the program name changes, kpathsea drops the format paths but still counts them as initialised, so `show_path` returns nil until a search rebuilds them. lisptex-kpse rebuilds them.
- **lisptex-kpse: first search with a `path`.** In LuaTeX the first search an instance makes with `lookup`'s `path` option looks at one element only, so `./pkg:.` misses a file in `.`; `mustexist` and `all` do find it, and so does every later search. lisptex-kpse searches all elements. The properties run one search first.
- **lisptex-hyph: malformed exceptions.** LuaTeX accepts `{a}{b}é{a}{b}` (its parser does not insist on a third `{`); `lisptex.hyph` skips it as a syntax error. The generators only make well-formed groups and lone characters.
- **lisptex-hyph: serialization order.** `lang.patterns()` and `lang.hyphenation()` return the same words as LuaTeX in a different order. The test compares them sorted. (LuaTeX's exception order is itself random.)

In this module:

- `lang` metatables and `kpse` objects have a `__gc` entry that releases the Lisp object. LuaTeX's `lang` metatable has none.
- `lang.sethjcode` ignores codes outside Unicode.
- `recorder` calls go to the `record-input` and `record-output` options; there is no default recorder.
- C modules are only tested with a file that fails to load.

Reference behaviour the generators avoid:

- `lookup`'s `subdir` is broken in LuaTeX 1.22.0: `lkpselib.c` frees each string while its list still points at it, so one subdirectory matches nothing and two can give each file twice. lisptex filters correctly; a unit test pins that.
- A negative DPI for a glyph format makes LuaTeX search millions of resolutions, using gigabytes.
- `kpse.set_program_name` or `kpse.new` with an executable that is not on `PATH` exits the process.
- `lang.new()` crashes texlua, so `lang` is compared with `luatex --ini`.

Every reference run is capped at 2 GB of address space and 60 seconds.

## Tests

Through `scripts/test/run-all.sh` in `nix develop`, one job at a time:

    JOBS=1 scripts/test/run-all.sh lisptex-lua lisptex-lualibs lisptex-luakpse lisptex-kpse lisptex-hyph

    === summary ===
    PASS      lisptex-lua                 1s
    PASS      lisptex-lualibs             3s
    PASS      lisptex-luakpse            28s
    PASS      lisptex-kpse               19s
    PASS      lisptex-hyph                3s

`lisptex-luakpse` has 9 tests: 5 oracle properties for `kpse`, the searchers and `lang`, the Lua patch property, 2 key-set comparisons and the `subdir` unit test. `LUAKPSE_TRIALS` sets the trials (default 100); a run at 400 gave `Passed: 9, Failed: 0`. The other modules' suites were not run.
