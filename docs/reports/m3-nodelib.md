# m3-nodelib: the Lua libraries node and node.direct

## What exists

`lisptex-nodelib` (package `lisptex.nodelib`, `src/nodelib/`), on `lisptex-nodes`, `lisptex-tokens`, `lisptex-lua`, `lisptex-pack`, `lisptex-shape` and `lisptex-linebreak`. Ported from `lua/lnodelib.c` of LuaTeX 1.22.0.

- All 89 names of `node` and all 129 of `node.direct`. The sorted key sets are equal to LuaTeX's: none missing, none extra.
- Node userdata with LuaTeX's metatable (`__index`, `__newindex`, `__tostring`, `__eq`), `node.direct` with integer handles, and LuaTeX's error messages.
- Properties tables, attribute lists, Lua values and token lists inside whatsits.
- `hpack`, `vpack`, `dimensions`, `rangedimensions`, `ligaturing`, `kerning`, `hyphenating`, `protrusion_skippable`, `prepend_prevdepth` and glyph dimensions run on the merged modules.

## Exported API

| Symbol | Notes |
|---|---|
| `open-node-library state &key hooks environment first-number ini-version-p` | Installs `node` and `node.direct` in a Lua state and returns the library. Numbers below `first-number` (100) are for static nodes |
| `close-node-library library` | Call it before closing the Lua state |
| `wire-packer library packer` | `hpack`, `vpack`, `dimensions`, `rangedimensions`, glyph dimensions |
| `wire-shaper library shaper` | `ligaturing`, `kerning`, `hyphenating` |
| `wire-interline-glue library function` | `prepend_prevdepth`. The function returns `\baselineskip`, `\lineskip` (glue specifications) and `\lineskiplimit` |
| `library-hook`, `hook-names`, `hook-documentation` | Everything else the engine has to supply |
| `node-number`, `numbered-node`, `register-static-node` | Nodes and their handles |
| `push-node`, `push-direct`, `node-argument` | For other Lua libraries that take or return nodes |
| `library-function-names`, `library-fix-node-lists`, `library-properties-enabled-p`, ... | |

`wire-packer` and `wire-shaper` take the object or a function that returns it. Give a function if TeX parameters have to be copied into it before each use. The shaper has to be the same object every time. The font source of the packer must know font 0.

### Hooks still to be wired

A call that needs a missing hook signals `not-wired`, which reaches Lua as `node library: hook ... is not wired`.

| Hook | Needed by |
|---|---|
| `:mlist-to-hlist`, `:make-extensible`, `:family-font` | The math functions, and the `font` and `small_font` fields of math nodes |
| `:get-box`, `:set-box`, `:named-box` | `node.direct.getbox`, `setbox` |
| `:expand-tokens` | Reading `\write` text that holds control sequences |
| `:userdata-token` | Token userdata as field values |
| `:append-node`, `:pop-tail` | `node.write`, `node.last_node`. By default a list of the library stands in for the current list |
| `:fatal-error`, `:warning` | LuaTeX's `normal_error` and `normal_warning`. By default a fatal error is a Lua error, which Lua code can catch |

## Needs from other modules

- `lisptex-nodes`: `define-node` passes `(:print-function nil)`, so the `print-object` method on `node` never applies to concrete nodes, and printing a linked node recurses until the stack is full. Dropping that option fixes it. This module binds `*print-level*` instead.
- `lisptex-nodes`: `new-node` gives an `unset` node direction -1; LuaTeX has 0. Corrected here.
- `lisptex-nodes`: a slot for the handle in the node structure would replace a hash table lookup per node pushed.
- `lisptex-shape`: please export `shaper-origin`. `lisptex-linebreak`: please export `cp-skipable-p`. Both are used with `::`.
- `lisptex-lua`: functions in Lisp have a Lua function around them, so an error in a tail call (`return node.f(bad)`) loses its position and function name, unlike with a C function.
- `lisptex-nodes` has one set of global hooks for copying and freeing, so only one node library can be open at a time.

## Known gaps

- A whatsit cannot change its subtype to one with other fields; this raises an error.
- `attr` and the action of a `pdf_start_link` refuse nodes of other types.
- `node.usedlist` lists only nodes that have been given a number.
- `length` and `count` with an end node that is not in the list raise an error; LuaTeX runs off the list. `getproperty` on something that is no node raises an error; LuaTeX crashes.
- Invalid UTF-8 in a string for a token field gives no TeX error.
- `node.direct.prepend_prevdepth` has its test for lists the wrong way round in LuaTeX and then reads fields that other nodes do not have. Here that raises an error.
- Not reproduced, as they are accidents of LuaTeX's memory: glue orders outside 0 to 4 in packed lists (an error here), infinite `glue_set` in `rangedimensions` (a floating-point error here), references to token lists missing after a `pdf_action` is copied, attribute 0 in lists that have only negative attributes, uninitialised words of `pseudo_line` and `shape`, `setglue` on a box with fewer than three values, and `node.direct.insert_before` with too few arguments.
- The gap of `lisptex-pack` for an excess of exactly -2^31 shows here too. `natural-sizes` also signals a type error if set glue adds up to -2^31, where LuaTeX saturates.
- `node.direct.insert_before` and `insert_after` without a new node return their first two arguments.

## Tests

`make test SYSTEMS="lisptex-nodelib"` takes about 35 s. `NODELIB_TRIALS` sets the cases per property (default 400). Scratch files honour `TMPDIR`; a luatex that does not answer within 20 s is stopped and counts as a failure.

- A case is a random sequence of steps over both APIs. `tests/nodelib/case.lua` interprets it in the reference luatex and in a Lua state with this library. Compared as text: every returned value, every error message, and all fields of all nodes left at the end, read through both APIs. Nodes are named in the order of their creation, as the two engines number them differently.
- 15 properties, one for each area (fields, accessors, lists, attributes, glue, packing, shaping, interline glue, protrusion, properties, the current list, whatsit data, types, wrong arguments) and one with everything mixed. Fonts are cmr10, cmti10 and `\nullfont`; language 1 has patterns and exceptions.
- Key sets, type and field tables, about 150 fixed expressions for argument handling, and fatal errors, all against luatex.
- Without the reference: unwired hooks, handle reuse, double frees, the lifetime of Lua data, static nodes.

Output of the test command:

```
PASS      lisptex-nodelib            31s
```

Larger runs, all without a difference on the last version of the generators or one that differs only in what it leaves out: packing 10,000 cases, shaping, list operations and the mixed property 8,000 each, the others 5,000 each.

The generators avoid what LuaTeX leaves undefined, and the values of the known gaps above.

Planted bugs: 28, one at a time, 400 cases each. 27 were caught, the one in the range of `first_glyph` only after a fixed case was added. The survivor gives the library its own node 0 instead of the shaper's. LuaTeX has one such node for both, but no test found a call where that shows.

`mlist_to_hlist`, `make_extensible`, `family_font` with real families, and font expansion (all fonts here have none) are not compared with luatex.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL, parachute, check-it.
