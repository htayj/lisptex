# x-fixes4: fix-up batch 4

| Item | Result |
|---|---|
| 1. `lisptex.linebreak`, `char_warning` | The three calls are there; the engine gets them without a change |
| 2. `lisptex.fontlib`, API | `:wrapper` argument, `decode-text` and `encode-text` exported |
| 3. `lisptex.fontlib`, Lua table `vf` | All 12 functions; the engine must open the library |
| 4. `lisptex.shipout`, first use of a font | New generic function `font-used` |
| 5. `define_font`, `glyph_not_found` | The first was right already and has a test now; the second has a new function the engine must call |
| 6. Tail calls | Fixed in `lisptex.lua`; the private wrapper of nodelib is gone |

## For the engine

Nothing in `src/engine` was edited. Until these are done, items 3 and 5 have no effect in the engine.

- **Open the font library with the wrapper.** `guard-font-functions` in `nodelua.lisp` can go, and with it the use of `fl::*functions*`:

      (fl:open-font-library font-table state :wrapper #'guarded-function)

- **Open `vf`** next to it. The third argument is a function, since the shipper may be made later:

      (fl:open-vf-library font-table state (lambda () shipper) :wrapper #'guarded-function)

- **`run-packet-lua`**: `fl:push-packet-function table ref font char` pushes the function and its arguments and returns their number, or returns NIL and the octets of a string of Lua code. With it the method can use `with-lua-call`, `lua-load-chunk` (chunk name `=[vf command]`) and `lua-run-pushed`, so that errors are reported as by `luatex_error` and a pending exit is resumed. `call-packet-function` still signals conditions instead.
- **`so:font-used host font`** is the place for `fl:mark-font-used`. The slot `packet-font` and the bookkeeping in `font-definition` and `char-packet` can go.
- **`note-missing-glyph`**: push the callback, then call `(fl:call-glyph-not-found font-table font char)`. After an error it has printed the warning through `font-warning` and returns `:error` or `:fatal`. The engine then calls `luatex-error` with nil on the stack, since LuaTeX has popped the message by then and shows an error with an empty one.
- **`fl::decode-text` and `fl::encode-text`** can be `fl:`.
- **`lua::%lua-pcall`** in `lua.lisp` can be `lua:lua-raw-pcall state nargs nresults handler`, which takes the state instead of the pointer.
- **Fatal errors with the tag `overflow`** ("max level recursion of virtual fonts=100") come through `font-fatal-error` when `vf.char` recurses. LuaTeX prints "TeX capacity exceeded, sorry [...]" for them.
- **PDF back end**: it has to call `so:font-used` too, at the first character of a font. Its `place-packet-command` ignores `(:image ref)`, which `vf.image` sends as well.

## 1. Missing characters in paragraphs

`add-to-widths` and the main loop of `run-pass` call `pack:check-char` (now exported), so the line breaker uses the same host function as the packer: `pack:note-lost-char`, if `\tracinglostchars` exceeds 3.

Tests: 500 paragraphs per run against luatex, comparing the missing characters in order, the breaks and the display. They use `\tracinglostchars` 0 to 8, cmr10 with characters it lacks, a Lua font with 14 characters, discretionaries, and expansion.

Paragraphs with 90 or more missing characters are left out where each is an error, since LuaTeX ends the run at 100.

## 3. `vf`

- The functions work on the packet that `lisptex.shipout` is carrying out. The state of a packet is now a structure in the shipper instead of local variables of `packet-out`.
- As in LuaTeX, commands after a `lua` command do not see what it pushed: their position stays, but a later `pop` goes to the entry below what Lua pushed.
- `vf.char` does not treat a character that stands for itself specially, so it recurses until the limit.
- LuaTeX divides the expansion by 1000 twice in these functions. Only an expansion of 1000 thousandths or more has an effect.
- `vf.pdf` in DVI mode is the fatal error of `pdf.print`.

## 6. Tail calls

Lua keeps the frame of a function that ends in a tail call only if a C function is called. Our library functions were Lua functions around a callback, because a Lisp callback must not call `lua_error` itself: it would jump over Lisp frames.

They are now C functions: `src/lua/trampoline.lisp` writes 37 octets of x86-64 code into a page of its own per Lua state. The code calls the callback and then, if that failed, `lua_error`. The page is not writable once it is executable.

- **Other processors** still use the Lua wrapper, with the old behaviour in tail calls. I did not write code for them because I cannot test it here.
- **Positions**: `luaL_where` is done in Lisp. It skips frames of the Lua sources in `src/texlib`, `src/lualibs` and `src/luakpse`, as these stand for C code.
- **Not covered**: functions that are themselves written in Lua there (`tex.*`, `token.*`, `texio.*`, `status.*`, parts of `os`, `lua` and `kpse`) still lose the caller's frame in a tail call.
- `lua:+library-function-level+` is the `lua_getstack` level of a running library function (0, or 1 with the Lua wrapper).

## Tests that failed before

- **1**: with the calls taken out, all three new tests of `lisptex-linebreak` fail.
- **6**: with the Lua wrapper in place of the C function, 67 of 85 calls in tail position differ from luatex.
- **2, 3, 4 and the function for `glyph_not_found`** are new functions, so their tests could not run before.
- **`define_font` returning a numeric string** was right before: `load-font` returns 0, as LuaTeX does. The new test compares seven kinds of results and only guards this.

## What the `vf` tests compare

- Random pages: 15 runs of 20 pages per suite run (`FONTLIB_VF_RUNS`), DVI files octet by octet, and the missing characters and Lua errors in order. A quarter of the runs may contain commands that end the run, after which there is no DVI file; the test fails if fewer than a third of the runs give one. A longer run of 60 agreed too, with 42 DVI files compared. The characters mix `lua` commands with others, nest virtual fonts, use expansion and four box directions.
- 35 fixed programs, among them every function outside of a virtual character, too many and too few `pop`s, and endless recursion.
- 10 PDF pages for `vf.pdf` in its five modes and `vf.special`. In three of them both sides stop with an error.
- `vf.image` is compared only with something that is no image, since there is no `img` library.
- The names of the table are checked against LuaTeX's list, written down in the test. The census of `--luaonly` will show them once the engine opens the library.

`vf.char` of a code LuaTeX cannot print, such as -1, is not compared: its message for these is garbled ("(U+000/)").

## Test run

    scripts/test/build.sh
    LISPTEX_ENGINE_TRIALS=10, one suite at a time

    lisptex-fontlib      Passed: 154  Failed: 0
    lisptex-shipout      Passed: 105  Failed: 0
    lisptex-linebreak    Passed: 55  Failed: 0
    lisptex-pack         Passed: 54  Failed: 0
    lisptex-lua          Passed: 165  Failed: 0
    lisptex-nodelib      Passed: 422  Failed: 0
    lisptex-page         Passed: 82  Failed: 0
    lisptex-pdfbackend   Passed: 176  Failed: 0
    lisptex-lualibs      Passed: 163  Failed: 0
    lisptex-luakpse      Passed: 36  Failed: 0
    lisptex-pdfe         Passed: 46  Failed: 0
    lisptex-texlib       Passed: 16  Failed: 0
    lisptex              Passed: 218  Failed: 0
    lisptex-engine       Passed: 132  Failed: 0

The engine ran 440 programs in 44 families, and all agreed. It runs with its old calls into these modules, so this shows only that nothing broke.

Environment: the repo flake, through the machine-wide slot, with `TMPDIR=/home/taylor/.cache/lisptex-tmp`.
