# m1-commands: command codes, primitives and their meanings

System `lisptex-commands` (package `lisptex.commands`), depends on `lisptex-eqtb` for the command-code constants, the table and the base `print-cmd-chr`.

## What exists

| File (`src/commands/`) | Contents |
| --- | --- |
| `table.lisp` | Generated: the 157 command names in `commands.h` order, spelled as `token.commands()` spells them, and 728 primitives as `(name command chr offset origin)` in `commands.c` order |
| `generate/` | `generate.py` with `dump.lua`: command and chr from the engine, offset and origin from `commands.c` |
| `commands.lisp` | Name lists per set, installation, `print-cmd-chr`, `print_meaning` |

Regenerate, with `luatex` on the path:

```
python3 -I src/commands/generate/generate.py /home/taylor/projects/lisptex/reference/luatex
```

## API

- Codes: `*command-names*`, `command-name`, `command-code`. The numeric constants are the `+...-cmd+` exports of `lisptex.eqtb`.
- Sets: `*primitive-rows*`, `primitive-names` (`tex.primitives()`), `extra-primitives` (`tex.extraprimitives`, sets `:tex :core :etex :luatex`), `initially-defined-p`. Both lists come in LuaTeX's order.
- Installation: `make-primitive-eqtb` (use this), `install-primitives`, `enable-primitives` (`tex.enableprimitives`).
- Printing: `print-cmd-chr`, `print-meaning`, `meaning-string`, generic `host-print-mark`.

`install-primitives` on a table made with `:primitives nil` leaves the frozen control sequences unset, because `make-eqtb` sets them up while it builds the table.

Text that depends on engine data goes through the `lisptex.eqtb` host: `host-protected-macro-p`, `host-print-token-list` (macro body), `host-print-font-selector` (name and size), and `host-print-mark`.

## For the lead

- **Use `lisptex.commands:print-cmd-chr`, not the `lisptex.eqtb` one.** LuaTeX decodes `\Umathchardef` values as signed with truncating division, so `\Umathchardef\x="0 "80 "5` prints as `\Umathchar"1"80"000005`. The eqtb version prints class 0. Its own callers (`show-eqtb`, hence assignment tracing) still do; the fix belongs in `src/eqtb/show.lisp`.
- `lisptex.eqtb` already holds an identical primitive table (checked with `equal`) and an unexported default for `make-eqtb`. One of the two generated copies should go.
- LuaTeX 1.22.0 has no separate pdfTeX-derived origin: the `pdftex_command` bit is marked obsolete and the generated table has only `:tex`, `:core`, `:etex`, `:luatex` and `:no`. The two `:no` primitives are `\nolocalwhatsits` and `\nolocaldirs`.

## Tests

```
agent-job -- nix develop path:$PWD -c make test SYSTEMS=lisptex-commands
```

Last run (summary lines; `VERBOSE=1`):

```
Passed:  3243
Failed:     0
Skipped:    0
PASS      lisptex-commands           10s
```

`lisptex-eqtb` was run alongside and passed.

Against `luatex --ini`:

- `token.commands()` equals `*command-names*`.
- `tex.primitives()` and `tex.extraprimitives` for each set equal ours, in order.
- `token.is_defined`, `token.create` id, command and mode match the table for all 728 names, before enabling and after enabling with an empty and a `zz` prefix.
- `\meaning` of all 726 defined primitives equals `print-meaning`.
- Property: random `\let` to characters, `\chardef`, `\mathchardef`, `\Umathchardef`, register definitions, macros with prefixes, `\luadef`, fonts and undefined names give the same command, chr and `\meaning`. One-off run of 2000 trials with no counterexample.

## Known gaps

- Not compared with the engine: the `[unknown ...]` fallbacks, `node` and `\unless` pairs, font sizes, non-empty marks, and `\show` line breaks (checked by a unit test only).
- Macro bodies, font names and mark contents in the tests come from a stub host.
- Font chr values are not compared: ids depend on how many fonts the engine has loaded.
