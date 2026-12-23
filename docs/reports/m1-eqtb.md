# m1-eqtb: table of equivalents, hash and save stack

System `lisptex-eqtb` (package `lisptex.eqtb`, depends on `lisptex-arith` for `print-scaled` and `print-glue`). Ported from the pinned LuaTeX 1.22.0 source in `reference/luatex/tex/`.

## What exists

| File (`src/eqtb/`) | Contents |
| --- | --- |
| `codes.lisp` | Generated: command, group, save-type, parameter and math-parameter codes, the table layout, and all 728 primitives with command, chr, offset and origin |
| `generate/` | `primitives.tex` (dumps primitives from the real engine) and `codes.py` (rewrites `codes.lisp` and the generated exports in `package.lisp`) |
| `host.lisp` | `host` class: the generic functions through which the table reaches input, nodes, tokens, fonts and the log |
| `sparse.lisp` | 21-bit sparse arrays with their own save stack (`managed-sa.c`) |
| `table.lisp` | The `eqtb` struct, LuaTeX's exact location layout, 65536 registers of each kind |
| `hash.lisp` | Name to location, `\csname`, `\begincsname`, active characters (U+FFFF prefix) |
| `primitives.lisp` | Primitive table kept apart from user meanings, `enable-primitive` (`tex.enableprimitives`) |
| `show.lisp` | `print-cmd-chr`, `show-eqtb`, `print-cs`, group and assignment trace text |
| `save.lisp` | Groups, local and global definitions, `\globaldefs`, `\aftergroup`, `unsave` |
| `charcodes.lisp` | cat/lc/uc/sf/hj/math/del codes, catcode tables, family fonts, math parameters |
| `init.lisp` | `make-eqtb`: the INITEX state |

## API

- Create: `(make-eqtb :host h :zero-glue g :hash-extra n :save-size n)`. Capacities default to TeX Live's `texmf.cnf` values.
- Entries: `eq-type`, `eq-level`, `equiv` for regions 1-4 and control sequences; `eq-word`, `eq-word-level` for integers and dimensions. `(setf ...)` on these is raw, with no save and no trace (what `\box` needs to void a register).
- Registers and parameters: `count-register`, `dimen-register`, `skip-register`, `mu-skip-register`, `toks-register`, `box-register`, `attribute-register`, `int-par`, `dimen-par`, `glue-par`.
- Assign: first `(resolve-global e flag)` for `\globaldefs`, then `assign` or `assign-word` with its result. The C names `eq-define`, `geq-define`, `eq-word-define`, `geq-word-define` are exported too.
- Groups: `new-save-level`, `unsave`, `save-for-after`, `current-group-level`, `current-group-type`, `cur-level`, `cur-group`, `cur-boundary`. For callers that keep data on the save stack: `saved-type`, `saved-level`, `saved-value`, `set-saved-record`, `(setf save-ptr)`.
- Names: `lookup-cs`, `lookup-active`, `make-csname`, `lookup-csname`, `cs-text`, `no-new-control-sequence`, `last-cs-name`, `find-primitive`, `install-primitive`, `enable-primitive`, `primitive-meaning-p`.
- Codes: `cat-code`/`set-cat-code` and the same pattern for `lc`, `uc`, `sf`, `hj`, `math`, `del`, `family-font`, `math-param`; `copy-cat-codes`, `initex-cat-codes`, `valid-cat-code-table-p`.
- Conditions: `capacity-exceeded`, `confusion`.

### Notes for integrators

- Null pointers are `nil`. Values are compared with `eql`, as LuaTeX compares pointers, so two equal but distinct glue objects trace as "changing", not "reassigning".
- Subclass `host`. The default methods are placeholders: `host-diagnostic` discards text and values print with `princ`.
- `host-diagnostic` receives `fresh-line-p`. It is false for assignment, restore and group traces: LuaTeX starts those on whatever line is open.
- `host-destroy` is called once per dropped reference to a macro, token list, glue, shape or box. Garbage-collected values can ignore it.
- Assigning a value identical to the current one also destroys a reference, as in C.
- `host-reinsert-token` gets tokens last-saved first; `more-p` means "put this in front of the previous one".
- `host-group-ending` is the place for `grp_stack`/`group_warning` and for dropping the attribute list cache.
- `make-csname` is always local, whatever `\globaldefs` says. Hyphenation codes ignore groups.
- Copying or initialising a catcode table discards values that open groups had saved for it.

## Tests

```sh
agent-job -- nix develop -c sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-eqtb")'
```

Output of the last run (one line per test, then the summary):

```
  1.873 ✔   assignments and groups match a persistent map
  0.745 ✔   no level exceeds the current one
  0.648 ✔   every reference is live or destroyed exactly once
  0.637 ✔   tracing does not change what assignments do
  0.268 ✔   names and locations correspond one to one
  0.009 ✔   nested groups
  0.020 ✔   value formats
  0.004 ✔   character codes and math data
  0.004 ✔   the escape character is read as each half is printed
  0.013 ✔   globaldefs
  0.017 ✔   csname defines \relax locally even under globaldefs
  0.006 ✔   active characters share the hash table under U+FFFF
  0.017 ✔   primitives keep their names when redefined
  0.011 ✔   print-cs spacing
  0.008 ✔   copying a category code table forgets its saved values
  0.006 ✔   hyphenation codes ignore groups and default to lccodes
  0.010 ✔   packed math codes
  0.033 ✔   capacity and confusion
 16.375 ✔   traces and final values match luatex
  0.127 ✔   control sequence ids match luatex
  0.321 ✔   colliding names get the same ids as in luatex
Passed:   402
Failed:     0
Skipped:    0
```

- Model property: random program trees run against a stack of immutable maps, comparing 26 observables after every operation, and the save stack state around every group.
- Reference property: every value handed to the table is either live or destroyed exactly once.
- Oracle property: random programs run through `luatex --ini` with `\tracingassigns`, `\tracingrestores` and `\tracinggroups` on. Every trace line and the final values must be equal.
- Hash: ids equal LuaTeX's for the control sequences INITEX defines and for about 6000 random names, including more than 50 collisions.
- One-off larger run: 10,000 model programs and 2,000 oracle programs, no counterexample.
- Mutation check on scratch copies: four bugs seeded in the save stack and sparse arrays were each caught. A fifth, not following hash chains, changed nothing observable, so the chain links were removed.

Informal timing: 1M groups with one saved assignment each in 0.14 s; 10M name lookups in 0.35 s.

## Known gaps

- No format dump or undump (M6).
- `\showgroups` (`show_save_groups`) needs the semantic nest, and `prepare_mag` needs error reporting; neither is ported. `print_save_stack` is never called in LuaTeX and was skipped.
- `group_warning` and `fixup_math_parameters` are host hooks only.
- `\setbox`, `\parshape`, `\textdir` and penalty-array traces are pinned from a real log or by format, not covered by the random oracle property. The box display itself belongs to the node module.
- A mu-glue math parameter traces as a node number in LuaTeX. Here it prints whatever the value prints as, unless the node module uses integer handles.
- Ids of user names match LuaTeX only if primitives are enabled and names first seen in the same order.
- The pinned source differs from TeX Live trunk (`number_fonts`, `mathoption` parameters). Rerun `generate/` when the pin moves; the usage is in `codes.py`.
