# m3-pack: packing lists into boxes

## What exists

`lisptex-pack` (package `lisptex.pack`, `src/pack/`), on `lisptex-nodes`, `lisptex-fonts` and `lisptex-arith`. Ported from `packaging.c` and the dimension functions of `directions.c` and `texnodes.c`:

- `hpack` with all four modes, `vpackage`, `natural_sizes`.
- Direction changes inside lists, rotated boxes, `\glyphdimensionsmode`, `\mathsurroundmode`.
- Font expansion of glyphs, kerns and discretionaries; margin kerns.
- The Underfull, Loose, Tight and Overfull reports, with `\overfullrule`.
- Moving `\vadjust`, inserts and marks out of hboxes.
- The parts of `package` and `append_to_vlist` that do not need the save stack or the nest.

## Exported API

**`packer`** holds the parameters, callbacks and global variables of `packaging.c`. Make one with `make-packer`, and set its parameter slots before packing: this module does not read eqtb.

| Slots (`packer-...`) | Meaning |
|---|---|
| `fonts`, `printer` | A font source (below) and a nodes `printer`; without a printer nothing is reported |
| `hbadness hfuzz vbadness vfuzz overfull-rule box-max-depth adjust-spacing math-surround-mode glyph-dimensions-mode tracing-lost-chars text-direction body-direction` | TeX parameters, integers |
| `line`, `begin-line`, `output-active` | For reports. `begin-line` is `pack_begin_line`: positive for a paragraph, negative for an alignment |
| `adjust-tail`, `pre-adjust-tail` | Last nodes of the adjustment lists, NIL to leave the material in the box |
| `last-badness total-stretch total-shrink leftmost-char rightmost-char previous-char` | Results, and state for the line breaker |

**Packing**

| Function | Notes |
|---|---|
| `hpack packer list &key size mode direction` | Mode `:exactly`, `:additional`, `:cal-expand-ratio` or `:subst-ex-font`; `pack-mode` converts LuaTeX's numbers. Direction -1 is the current one |
| `vpack packer list &key size mode max-depth direction` | |
| `natural-sizes packer first end &key ratio sign order direction` | `node.dimensions`; returns width, height, depth |
| `range-sizes packer parent first &optional end` | `node.rangedimensions` |
| `filtered-hpack packer head tail ...`, `filtered-vpack packer list ...` | Run the hooks first |
| `package-hbox`, `package-vbox`, `package-vtop` | Finished `\hbox`, `\vbox`, `\vtop`. They replace the box's attributes by `:attributes`, so pass them |
| `append-to-vlist packer box tail previous-depth ...` | Returns the new tail and `\prevdepth` |
| `char-stretch char-shrink kern-stretch kern-shrink expand-glyphs margin-width new-margin-kern ignore-math-skip-p` | For the line breaker |

**Hooks** are slots of the packer: a function, NIL, or `:disabled` for a callback set to `false`.

| Hook | Called with | Returns |
|---|---|---|
| `hpack-quality` | kind, amount, box, first line, line | A rule to append, or NIL |
| `vpack-quality` | the same | Ignored |
| `hpack-filter` | list, group, size, mode, direction or NIL, attributes | A list, T to keep the old one, NIL to flush it |
| `vpack-filter`, `pre-output-filter` | the same, with the maximum depth after the mode | The same |
| `hyphenate`, `ligkern` | head, tail | Ignored; they change the list in place |
| `append-to-vlist` | box, location, previous depth, mirrored | A list, and a new depth or NIL |

A Lua filter that returns `nil` drops the list without flushing it, so the Lua module has to handle that case itself.

**Fonts.** Implement `char-dimensions`, `char-known-p`, `char-expansion`, `char-protrusion`, `font-expansion`, `font-quad` and, for `\tracinglostchars` above 3, `note-lost-char`. `font-table` implements them for fonts of `lisptex-fonts`: `add-font`, `set-font-expansion`, `set-char-expansion`, `set-char-protrusion`.

**Printer.** Besides the protocol of the nodes module, a log printer needs `put-fresh-line` (`print_nlp`), `begin-diagnostic` and `end-diagnostic`. The latter two have to handle `\tracingonline` and the warning history.

`pack-error` stands for LuaTeX's fatal errors.

## LuaTeX behaviour reproduced on purpose

- An overfull box has glue set 1.0 even without any shrink.
- `natural-sizes` ignores direction nodes; `hpack` obeys them.
- After choosing an expansion ratio, `hpack` packs again in the direction in effect at the end of the list.
- `:cal-expand-ratio` leaves margin kern glyphs expanded even if no ratio is chosen.
- `hpack_quality` set to `false` suppresses the overfull report but not the rule, and does not suppress the other reports.
- Dimension sums wrap at 32 bits. Set glue in `natural-sizes` saturates at 2^31-1 before it is added.

## Known gaps

- `-2^31` cannot be printed: `format-scaled` in `lisptex-arith` rejects it, where LuaTeX prints `--32768.0`. A report on a box with such a dimension signals an error. The tests skip those cases.
- An excess of -2^31 together with positive shrink can give a different badness.
- Vertical material inside a discretionary, with adjustment lists active, signals `pack-error`. By the C source LuaTeX would run off the list there; this was not run.
- Not compared with LuaTeX: the `append-to-vlist`, `pre-output-filter`, `hyphenate` and `ligkern` hooks, `\tracinglostchars`, and what goes to the terminal rather than the log.
- `scan_spec`, `scan_full_spec`, `begin_box`, `finish_vcenter`, `prune_page_top`, `vert_break` and `vsplit` are not part of this module.

## Tests

`agent-job -- nix develop -c make test SYSTEMS="lisptex-pack"`. `LISPTEX_PACK_TRIALS` sets the batches of 500 cases per property (default 4).

- `node.hpack`, `node.vpack`, `node.dimensions`, `node.rangedimensions` on generated lists: every kind of node named in the brief, four fonts (cmr10 and cmex10, three with expansion), all parameters above, and quality callbacks. Compared: all box fields, badness, the nodes of the list afterwards, callback arguments, and the log octet for octet.
- The same for `\hbox`, `\vbox` and `\vtop` made by TeX, including the migrated material. The `ligaturing` and `kerning` callbacks are disabled there.
- Reports in paragraphs, `\halign`, `\valign` and the output routine; interline glue of generated columns; arguments of the filter callbacks.
- Without the reference: set glue fills the requested width; filters; lost characters; errors.

Default run (`make test`, 10,000 generated packing cases):

```
Passed:    33
Failed:     0
Skipped:    0
PASS      lisptex-pack                4s
```

With 40 batches, 20,000 cases for each of the five properties: no failure.

23 bugs planted one at a time were all caught, some only after two additions: badness limits around 100, and direction nodes in lists with expanded fonts. An unmodified control passed.

Counterexamples found and pinned: an excess of exactly -2^31, and saturating glue in `natural-sizes`.

The tests use generators and the log printer of `lisptex-nodes/tests`, imported by name in `tests/pack/package.lisp`.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
