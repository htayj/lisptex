# Report: m8-lualibs

`lisptex --luaonly` now has every name of texlua's libraries that no other module owns, and luaotfload's font reader gives byte-identical tables in both for 26 fonts.

## For the lead

- **I edited `src/engine/lua.lisp`**, as agreed: only the lua-only branch of `run-startup-file`, which calls the new `hide-tex-tables`. `tex`, `token`, `node` and `pdf` are hidden, then `tex` becomes a table with `run`, `initialize` and `finish`. The exit line is untouched, so the merge with m7-enginefonts should be easy.
- **I also edited `lisptex.asd` and `src/main/`** (not in the brief). `src/main/libraries.lisp` registers lisptex-pdfe. It applies to every run, not only `--luaonly`, and uses `lisptex.engine::normal-warning`, which is not exported. It passes no `memory-document`, so `pdfe.new` with a third argument does not work yet.
- **`--socket` and `--nosocket` are not parsed.** The option parser should accept them, and `start-lua` should pass `:socket` to `open-libraries`.
- **nodelib's private wrapper can go.** `wrap_fn` now does the same.
- **`tex.run`, `tex.initialize` and `tex.finish` raise an error** in a script. In texlua they start TeX.

## Census

`tests/lualibs/census.lua` lists every name reachable from the globals, `package.loaded`, `package.preload`, the searchers and the metatables in the registry. texlua has 1880 lines. At the start 806 fewer were present here; now 278 are missing and 21 are extra.

| Library | Names | Missing | Extra |
|---|---|---|---|
| string, table, math, os, io, coroutine, debug, package, bit32, utf8 | 197 | 0 | 0 |
| lfs, fio, sio, lpeg, zlib, gzip, md5, sha2, unicode | 194 | 0 | 0 |
| lua, kpse, lang, status, texio, callback | 82 | 0 | 0 |
| socket, mime, ltn12, mbox (new) | 265 | 0 | 0 |
| zip, ffi (new) | 39 | 0 | 0 |
| pdfe (now registered) | 38 | 0 | 0 |
| tex, token, node | 459 | 0 | 0 |
| font | 22 | 16 | 0 |
| pdf | 107 | 107 | 0 |
| img | 13 | 13 | 0 |
| vf | 14 | 14 | 0 |
| mplib | 18 | 18 | 0 |
| fontloader | 9 | 9 | 0 |

The counts include nested names and the library's own line. `font` is m7-enginefonts' work; mplib and fontloader are separate tasks.

The other 101 missing names and all 21 extra ones are in the registry, which only `debug.getregistry` shows:

- Metatables of mplib, fontloader, `img` and `tex`, and the tables `lua.functions`, `lua.bytecodes.indirect` and `pdf.data`.
- The metatable of `pdfscanner` keeps its methods under `__index` instead of in itself.
- Our `lang`, `nest` and `pdfe` metatables have a `__gc`.

The key sets are also equal to luatex's with `--shell-escape`, `--no-shell-escape`, `--socket`, `--shell-escape --nosocket` and by default. `--safer` is covered by a probe of what is left.

## What changed

- **C libraries.** `lualibs.so` now also has LuaTeX's luasocket (with mime and the ten Lua files), luazip with TeX Live's zziplib, and luaffi. `flake.nix` is unchanged.
- **Gating**, as in LuaTeX:

| Library | Available |
|---|---|
| `ffi` | only with unrestricted shell escape and without `--safer` |
| `socket`, `mbox` | the same, or with `:socket t` |
| `mime`, `ltn12`, `zip` | always |

- **`os.selfdir`** was empty in the engine. It is now kpathsea's `SELFAUTOLOC`.
- **Tracebacks.** A library function that raises an error stays on the stack, so the traceback has `[C]: in function 'font.define'`. This relies on `src/engine/traceback.lua`; without it the frame carries the name but shows the binding's chunk.

## Tests

After merging master (bba26e1):

    lisptex-lualibs   Passed: 142  Failed: 0     (also with LUALIBS_TRIALS=1500)
    lisptex-lua       Passed: 161  Failed: 0
    lisptex-luakpse   Passed:  36  Failed: 0
    lisptex-nodelib   Passed: 337  Failed: 0
    lisptex-fontlib   Passed:  87  Failed: 0
    lisptex-pdfe      Passed:  46  Failed: 0
    lisptex-texlib    Passed:  16  Failed: 0
    lisptex           Passed:  55  Failed: 0
    lisptex-engine    Passed: 110  Failed: 0     (LISPTEX_ENGINE_TRIALS=10)

- New properties for mime, ltn12, socket (only the loopback address), zip and ffi, with wrong arguments and error messages. The existing properties cover the other libraries.
- Tracebacks: every function of `font` and `pdfe` with four kinds of wrong arguments. 52 calls raise an error in texlua, and all agree. With the old `wrap_fn` all 52 fail.
- `lisptex` compares the census of a `--luaonly` run with texlua's.

## Gate

After `make build`, inside `nix develop`: `tests/lualibs/gate/run.sh [FONT...]` (3.5 minutes).

It loads lualibs and the 15 fontloader files of `luaotfload-tool`, unmodified, and dumps six stages per font: info, the font as read, compacted, packed and expanded again, shapes, and streams. Keys are sorted, floats use `%.17g`, and shared tables are compared too.

    identical     3345618 bytes  lmroman10-regular.otf
    identical     4081757 bytes  lmroman10-italic.otf
    identical     3351807 bytes  lmsans10-bold.otf
    identical     2288389 bytes  lmmono10-regular.otf
    identical     3284414 bytes  lmromancaps10-regular.otf
    identical    14002176 bytes  latinmodern-math.otf
    identical     3202903 bytes  Philokalia-Regular.otf
    identical      392873 bytes  mpchessfont.ttf
    identical     4345556 bytes  texgyretermes-regular.otf
    identical     6280968 bytes  texgyrepagella-italic.otf
    identical     3742624 bytes  texgyreheros-bold.otf
    identical     3202939 bytes  texgyrecursor-regular.otf
    identical     3190297 bytes  texgyrechorus-mediumitalic.otf
    identical    10270500 bytes  texgyretermes-math.otf
    identical    10387621 bytes  texgyredejavu-math.otf
    identical    29270541 bytes  LibertinusSerif-Regular.otf
    identical    26324298 bytes  LibertinusSerif-Italic.otf
    identical    25842420 bytes  LibertinusSans-Bold.otf
    identical    72955208 bytes  LibertinusMath-Regular.otf
    identical     1974829 bytes  LibertinusKeyboard-Regular.otf
    identical   105189432 bytes  STIXTwoMath-Regular.otf (texlua run 2)
    identical    60666695 bytes  STIXTwoText-Regular.otf
    identical   365267692 bytes  HaranoAjiMincho-Regular.otf
    identical   155309859 bytes  InterVariable.ttf
    identical   155888910 bytes  InterVariable.ttf::weight=650
    identical   152501756 bytes  Inter.ttc
    identical      523870 bytes  lualibs merged, 10 runs: 1242 names
    identical      523890 bytes  lualibs separate, 10 runs: 1242 names

- **Fonts from outside the dev shell.** Its TeX Live has only Latin Modern, Philokalia and mpchess. The script fetches TeX Gyre, Libertinus, STIX Two and Haranoaji (CJK) from TeX Live in the pinned nixpkgs, and Inter (variable font and collection) from nixpkgs itself. The first run needs the network.
- **STIX Two Math varies between runs of texlua.** The reader orders the features of a lookup with `next` over script names, which depends on the hash seed of the process. Six runs of texlua gave two different dumps. The gate therefore accepts a dump that equals one of up to eight texlua runs in every byte, and prints which run it was if not the first.
- **The lualibs census runs ten times per engine and mode**, and all runs have to give the same names. Its first version could report 1242 or 1333 names, in both engines and both modes: it recorded the tables that exist before lualibs is loaded only down to a fixed depth, in the order of `next`. If it reached `socket.headers.canonic` by the longer path through `package.loaded`, the 91 names in it counted as new. That was a fault of the census, not a difference between the engines. It now records every table. Before the fix, 32 of 120 runs gave 1333 names; after it, none of 120.
- The key lister of the test suite (`keys.lisp`) had the same limit, and `census.lua` read the registry unsorted. Both are fixed; `census.lua` gives the same output in 15 runs of each engine.
- `math.initialseed`, which lualibs sets at random, is left out of the comparison.

## ffi

LuaTeX's `ffi` is luaffi, a C library that imitates LuaJIT's, not LuaJIT. It writes small machine-code stubs for calls and callbacks. Opening it replaces the globals `tonumber` and `type`, even where `ffi` is removed afterwards. That was the cause of the different `tonumber` messages in m7-lualibs.md, which are now equal.

It reads any address a program gives it. In texlua a bad address kills the process, and so does `ffi.offsetof` for a type without members. In SBCL the fault becomes a Lisp error ("Memory fault") and the image may be damaged.

## HarfBuzz

`luaharfbuzz` is not in texlua or luatex; only luahbtex has it, where it holds 29 names and reports HarfBuzz 14.5.1. luaotfload needs it only for `harf` mode.

I recommend linking LuaTeX's binding (`luaharfbuzz/src`, 2036 lines of C on the Lua C API) into `lualibs.so`, like the libraries above. With CFFI those types and their finalizers would have to be written again. HarfBuzz itself should be the version in the TeX Live source, as shaping results can change between versions. I have not tried to build it. `status.luatex_engine` would also have to say `luahbtex`, which luaotfload checks.

## Known gaps

- `loadfile` and `dofile` still do not report files to the recorder, and do not refuse standard input in batch mode.
- `socket` is compared without a network; http, ftp and smtp are only compared by name.
- The mbox functions have few comparisons with well-formed mail.
- `--safer` is compared for the libraries above, not name by name.
