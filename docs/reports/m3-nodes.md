# m3-nodes: LuaTeX's node model

## What exists

- `lisptex-nodes` (package `lisptex.nodes`), depends on `lisptex-arith`. Ported from `texnodes.c/.h`, `lnodelib.c`, `printing.c`, `texmath.c`, `luanode.c`.
- All 50 node types and all whatsits, with LuaTeX's ids, subtype names and field names.
- Attribute lists with reference counts, the shared current list, and copy on write.
- `new`, `copy`, `copy-list`, `flush`, with usage counts per type.
- `show_box` and `short_display`, over a small printer protocol.

## Exported API

**Representation.** Nodes are structures; `node-id` and `node-subtype` are integers. Several types share a structure, so code that changes a node's type in place calls `retype-node`:

| Structure | Types |
|---|---|
| `box` | hlist, vlist, unset (`box-shrink` is the shift slot, as in C) |
| `kernel` | math_char, math_text_char, sub_box, sub_mlist |
| `choice` | style, choice |
| `noad` | noad; included by `radical`, `fraction`, `accent`, `fence` |
| `spacing` | included by `glue`, `glue-spec`, `math`: width, stretch, shrink, orders as integers 0-4 |

Each other type has its own structure (`glyph`, `kern`, `penalty`, `rule`, `disc`, `ins`, ...). Purely internal types (`temp`, `passive`, `delta`, ...) are bare `plain` nodes: the paragraph builder should define its own structures. Constants are `+glyph+`, `+hlist+`, `+pdf-literal+`, `+open-whatsit+` and so on.

**Tables.** `node-types`, `node-whatsits`, `node-fields id [subtype]`, `node-subtypes name-or-id`, `node-values name` return alists from integer to name.

**Fields by Lua name.** `(node-field node "width")`, setf-able, and `find-field`, whose reader and writer can be cached. Values are raw: the Lua `node` library must do the coercions of `lnodelib.c` (for example, the `penalty` setter of a disc keeps 16 bits).

**Memory.** `new-node`, `copy-node`, `copy-node-list head [end]`, `flush-node`, `flush-node-list`, `retype-node`, and constructors `new-glyph`, `new-character`, `raw-glyph`, `new-rule`, `new-null-box`, `new-disc`, `new-math`, `new-spec`, `new-glue`, `new-parameter-glue`, `new-kern`, `new-penalty`, `make-local-par`. TeX parameters are arguments. List helpers: `tail-of-list`, `fix-node-list`, `couple-nodes`, `uncouple-node`, `do-nodes`. `node-usage-string` is `status.node_mem_usage`.

**Attributes.** `set-attribute`, `unset-attribute`, `has-attribute`, `assign-attributes`, `current-attributes`, `set-list-attribute`, `attribute-pairs`.

**Printer.** `(show-box printer head)`, `show-node-list`, `short-display`. Subclass `printer` and implement:

- `put-code` (TeX's `print`), `put-text` (`tprint`), `put-line-break` (`print_ln`). They are separate because LuaTeX wraps log lines differently for the first two. `tests/nodes/log.lisp` has a log sink that reproduces that wrapping; the real log writer can start from it.
- `describe-font font` -> file name, control sequence name or NIL, size, design size; NIL for an invalid font.
- `put-tokens tokens`, `put-glyph glyph` (the `glyph_info` callback), `put-object number` (`\pdfrefobj`).

`stream-printer` and `show-box-to-string` write to plain streams.

## Contract for other modules

- Attribute registers: bind `*attribute-source*` to a function returning the set registers as `(number . value)` in ascending order, NIL until any was set. Call `invalidate-attribute-cache` on every change, including restores at group end.
- Token lists and Lua references are opaque and shared by copies. Set `*copy-datum*` and `*release-datum*` to count references or duplicate Lua registry entries.
- Node properties: `*node-copied*` and `*node-flushed*`.
- Flushing is needed for reference counts and usage statistics, not for memory.

## LuaTeX behaviour reproduced on purpose

- An unset attribute stays in the list with the value -0x7FFFFFFF.
- Copies of a fraction share the middle delimiter; copies of an insertion share the split skip.
- A negative language number spills into the `uchyph` bit.
- `node.subtypes(16)` and `(17)` return the PDF literal modes.
- `pdf_link_state` is missing from the usage string (LuaTeX's table is one entry short).
- A radical or fence without a delimiter shows `depth=39.0 "0`, read from static memory.

## Known gaps

- **Delimiters: `\showlists` cannot match in general.** LuaTeX reads three words past the end of a delimiter node when showing it, so real math lists print stray values such as `height=0.61241`, `class=40173` or `[ noaxis exact ]`. They depend on memory layout. This prints none of them; level 1 comparisons of math lists need a mask.
- A box whose direction was never set prints no direction. LuaTeX reads outside its table there.
- `\tracingonline < -2` (node numbers in displays) is not supported: nodes have no numbers. `node.direct` will need a handle table in the Lua module.
- Not ported: `short_display_n`, `actual_box_width`, SyncTeX fields, `check_node`, the "words of node memory" and "avail lists" statistics.
- The texts of errors and warnings are not compared with LuaTeX. Freed nodes are named by their Lisp printed form, not a number.
- `glue_spec` displays, `\pdfrefobj` and whatsits holding Lua references are implemented from the source but not compared with the reference.

## Tests

`agent-job -- nix develop -c make test SYSTEMS="lisptex-nodes"` takes about 6 s. `LISPTEX_NODES_TRIALS=80` raises the budget (default 8 batches).

- All tables of `node.types`, `whatsits`, `fields`, `subtypes`, `values`, for every id and name.
- `\showbox` of generated trees, built in LuaTeX through the node library and compared octet for octet with the log, including line wrapping, `\showboxdepth`, `\showboxbreadth`, `\escapechar`, `\tracingfonts` and `\newlinechar`. Whatsits and math lists also have their own properties, and every subtype from 0 to 110 is shown once.
- Random histories of attribute, copy, flush and nesting operations: results, list contents, which nodes share a list, and node counts after every step.
- Node counts after building, copying and flushing generated trees; language data; nodes made by TeX itself (`\insert`, `\discretionary`, leaders).

Default run:

```
Passed:  1174
Failed:     0
Skipped:    0
PASS      lisptex-nodes               6s
```

With 80 batches (20,000 general trees, 4,800 histories, 20,000 copied trees): same counts, 33 s.

14 bugs planted one at a time (attribute sharing, copying, flushing, limits, display details) all made the suite fail. The first version missed four of them because no generated tree contained math, and later one because errors in a property were not reported; both are fixed.

Counterexample found: LuaTeX prints negative delimiter codes as odd characters (`"/00`); reproduced.

## Environment

`nix develop` from the repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
