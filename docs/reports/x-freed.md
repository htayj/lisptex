# x-freed: `varlim-commands.pvt` warning on freed `math_char`

Verdict: **case (c)** — both LuaTeX and lisptex free the `math_char` node and its `attribute_list`. LuaTeX stays quiet on `varlim-commands.pvt` only because its per-size LIFO freelist (`free_chain[3]`) immediately hands the freed `math_char` slot (`100071`) back out to the next `math_char` (`l`), which carries a live attribute list.

Commit `99f5d3a` (`tb:host-destroy` for `+box-ref-cmd+` in `src/engine/build.lisp`) is right and matches LuaTeX's `eq_destroy`.

## What was changed

- **Attributes of freed nodes.** `node.set_attribute` and `node.unset_attribute` do nothing on a node that is freed. This is a deliberate difference: LuaTeX changes whatever node has the memory by then, or prints `node N has an attribute list that is free already` when nothing has reused it. lisptex is silent in both cases. The warnings stay for live nodes whose attribute list was freed.
- **Node numbers in messages.** Warnings and errors about nodes print the number that Lua sees, never a Lisp object.
- **`status.node_mem_usage`** returned an empty string. It returns LuaTeX's usage text now, and the counts at the start, after math and after insertions agree.
- **`node.usedlist`** is checked against LuaTeX by changes in the counts (`node-usedlist.tex`). It still lists the nodes that have a number for Lua, not all live nodes of the engine: listing all would need a registry of every allocation.

Tests: `freed-node-attributes.tex`, `node-usedlist.tex`, `status-node-mem-usage.tex`, the generated family `node-mem-usage` (20 of 20 agree), and unit tests in tests/nodes, tests/nodelib and tests/engine.

## Root cause (upstream bug in `latex-lab-unicode-math` + `luamml`)

`latex-lab-unicode-math.ltx` (lines 52–58) defines the four commands tested by `varlim-commands.pvt`:

```tex
\protected\def\varinjlim
  {\mathop{\Udelimiterunder 0 "2192 {\qopname\relax o{\luamml_ignore:\mathstrut lim}}}}
\protected\def\varprojlim
  {\mathop{\Udelimiterunder 0 "2190 {\qopname\relax o{\luamml_ignore:\mathstrut lim}}}}
\protected\def\varlimsup
  {\mathop{\overline{\qopname\relax o{\luamml_ignore:\mathstrut lim}}}}
\protected\def\varliminf
  {\mathop{\underline{\qopname\relax o{lim}}}}
```

1. `\mathstrut` expands to `\vphantom(` -> `\mathpalette\mathph@nt(`. Under LuaTeX, `latex-lab-math.ltx:1154` defines `\mathpalette` via `\ifcase\mathstyle`, so `\mathph@nt\textstyle(` runs once.
2. `\mathph@nt` (`latex-lab-testphase-text.sty:110–124`) executes:
   ```tex
   \setbox \z@ = \hbox {
     $ \m@th \textstyle { \let\mathph@nt\@kernel@mathph@nt ( }
       \UseTaggingSocket{math/luamml/save/nNn}{{mathphant} \textstyle {mphantom}} $
   }
   \UseTaggingSocket{math/luamml/finph@nt}{}{\finph@nt}
   ```
3. Normally (`math-phantom.lvt`, `smash.lvt`), `\l__luamml_flag_int` is `11` (bit 3 = structelem enabled), so `\luamml_save:nNn` (`luamml.sty:60–78`) sets `flag = 8 + 21 + 32*2 = 93` (`flag & 10 == 8`). Inside the inner `pre_mlist_to_hlist_filter`, `luamml-tex.lua:259` calls `write_struct(xml, true)` while the inner `math_char` `(` is still alive, setting `xml[':structnum']`. Later, the outer formula's `write_elem` hits `if tree[':structnum']` (`luamml-structelemwriter.lua:81`) and returns immediately via `struct_use_num`, never touching `tree[':nodes']`.
4. In `\varinjlim`, `\varprojlim`, and `\varlimsup`, `\luamml_ignore:` right before `\mathstrut` sets `\l__luamml_flag_int = 0` (clearing bit 3). `\luamml_save:nNn` then computes `\__luamml_maybe_structelem:` = `0` and sets `flag = 21 + 32*2 = 85` (bit 0 = 1, bit 1 = 0, bit 3 = 0). `luamml-tex.lua` therefore saves `xml = { [0]='mphantom', { [0]='mi', '(', [':nodes'] = { M } } }` into `labelled_mathml['mathphant']` **without** calling `write_struct(xml, true)`.
5. Immediately after `pre_mlist_to_hlist_filter` returns, `mlist_to_hlist` runs on the inner `$...$`, converts `M` into a glyph inside `\box0`, and **frees `M`**. `\finph@nt` then puts an empty `\box2` into a `sub_box` noad and attaches `consume_label'mathphant'` (still holding freed `M` in `[':nodes']`) to that `sub_box`'s node properties.
6. When `\qopname`'s inner math group ends, `unsave` -> `eq_destroy` flushes `\box0`, freeing the glyph for `(`.
7. At the closing `$` of the outer formula (`flag = 11`, bit 3 = 1), `write_struct` walks into `<mphantom><mi>(</mi></mphantom>`, sees no `':structnum'`, and calls `node.set_attribute(n[1], mc_type, mct)` and `node.set_attribute(n[1], mc_cnt, mcc)` on the already-freed `M`.

## Proof with memory indices and live node counts

Probes are saved under `/home/taylor/.cache/lisptex-tmp/x-freed/` (`probe3.{tex,lua}`, `probe4.{tex,lua}`, `probe4-min.tex`, and logs `{ref2,sub2,p4ref2,p4sub2,minref,minsub}.out`).

### 1. First formula `$\varinjlim_a$` (`probe4`, pass 2)

Wrapping `dump_list` in `pre_mlist_to_hlist_filter`, adding `post_mlist_to_hlist_filter`, and wrapping `node.set_attribute` yields:

**LuaTeX (`p4ref2.out`):**

| Stage | `status.node_mem_usage` (selected) | Saved `(` node (`100071`) | Saved attr (`1122`) |
|---|---|---|---|
| `BEFORE_DUMP #1` (inner `$...$`, `flag=85`) | `4 math_char, 1 sub_mlist, 2 glyph, 12 attribute_list, 27 attribute` | `direct=100071, type=math_char, char=40, attr=1122(0=0,4=31,5=2,6=7)` | `attribute_list` |
| `POST_MLIST #1` (right after inner `mlist_to_hlist`) | **`3 math_char, 0 sub_mlist, 3 glyph`**, `12 attribute_list, 27 attribute` | `direct=100071, type=math_char,` **`char=0`**, `attr=1122(...)` | `attribute_list` |
| `BEFORE_DUMP #2` (outer `$\varinjlim_a$`, `flag=11`) | **`4 math_char, 3 sub_mlist, 2 glyph`**, `13 attribute_list, 31 attribute` | `direct=100071, type=math_char,` **`char=108`**, **`attr=500(0=0,4=31,5=2,6=7)`** | **`attribute`** |

Key facts directly observed in LuaTeX:
- At `POST_MLIST #1`, live `math_char` drops `4 -> 3`, `glyph` rises `2 -> 3`, and `100071.char` changes `40 -> 0`. That zeroing is `assign_new_hlist` (`tex/mlist.c:2065`), which executes `math_list(nucleus(q)) = null` (overlapping `math_character(100071)` at `vlink(100071+2)`) and then `flush_node(100071)`, pushing `100071` onto `free_chain[3]` (`math_kernel_node_size = 3`).
- By `BEFORE_DUMP #2`, `glyph` has dropped back `3 -> 2` (proving `eq_destroy` freed `\box0` and its glyph) and the saved attribute-list slot `1122` now has `type == attribute` (proving `attr_list_ref(1122)` reached 0, `1122` was freed by `free_node_chain`, and the 2-word slot was reallocated as an `attribute` node).
- The 4 live `math_char` nodes in the outer mlist are `l` = **`100071`** (`char=108`, `attr=500`), `i` = `100080` (`char=105`), `m` = `100074` (`char=109`), and `𝑎` = `100077` (`char=119886`). Scanning `l` right after `\mathstrut` popped `100071` off `free_chain[3]`.
- `TREE_NODE` in the `sub_box` (`100033`) property table holds `direct=100071`, which now aliases `l`. `write_elem` therefore calls `node.set_attribute` on `100071` **four times**:
  1. From `<mphantom><mi>(</mi></mphantom>`: `(100071, 4, 164)` (`attr 500 -> 495`, no warning because `500` is live) and `(100071, 5, 3)`.
  2. From `<mi>lim</mi>`: `(100071, 4, 164)` (no-op) and `(100071, 5, 4)` (overwrites `5=3` with `5=4`, so the PDF is unaffected).

**lisptex (`p4sub2.out`):**
- `BEFORE_DUMP #1`: `(` is `direct=235`, `char=40`, `attr=236(0=0,4=31,5=2,6=7)`.
- `BEFORE_DUMP #2`: `l`, `i`, `m`, `𝑎` are fresh structs (`261`, `268`, `270`, `271`). `TREE_NODE` still holds `direct=235` (`#<KERNEL math_char/0 freed>`, `char=40`, `attr=236` whose `references` dropped to 0 when `eq_destroy` flushed `\box0`).
- `write_elem` calls `node.set_attribute(235, 4, 164)`, hitting `(zerop (attribute-list-references list))` in `src/nodes/attributes.lisp:192`, which prints the warning and sets `references` to 1 (so the next call `(235, 5, 3)` is silent).

### 2. Why Formula 1 warns in lisptex while Formulas 2–4 do not (`probe3`, `ref2.out` vs `sub2.out`)

- **Formulas 2 (`\varprojlim_a`) and 3 (`\varlimsup_a`):** LuaTeX reuses `(`'s slot for `l` in both (`100635` in Formula 2, `101026` in Formula 3; four `set_attribute` calls on `l` each). In lisptex, `(` (`437` and `710`) is freed and not reused (`l` is `518` and `853`), yet lisptex prints **no warning** because in both engines `(` shared its `attribute_list` with a still-live outer node — `\Udelimiterunder`'s `delim` in Formula 2 (`100841` in LuaTeX, `497` in lisptex) and the `\overline` noad in Formula 3 (`101808` / `832`) — keeping `references > 0` after `\box0` was destroyed.
- **Formula 1 (`\varinjlim_a`):** first-time font setup inside `\operator@font` closed a group between creating `\Udelimiterunder`'s `delim` (`attr=468` in LuaTeX, `294` in lisptex) and creating `(` (`attr=1122` / `236`), running `unsave` -> `attr_list_cache = cache_disabled`. Thus `(` received a fresh `attribute_list` referenced only inside `\box0`, so flushing `\box0` dropped its refcount to 0 in both engines. Before `99f5d3a`, lisptex leaked `\box0`, keeping `236`'s refcount `> 0`.
- **Formula 4 (`\varliminf_a`):** no `\mathstrut`, so no dangling node reference (`l` gets 2 `set_attribute` calls in both engines).

### 3. Minimal plain-primitive confirmation (`probe4-min.tex`)

```tex
\catcode`\{=1 \catcode`\}=2 \catcode`\$=3 \catcode`\#=6
\directlua{tex.enableprimitives('',tex.extraprimitives())}
\font\tenrm=cmr10
\textfont0=\tenrm \scriptfont0=\tenrm \scriptscriptfont0=\tenrm
\textfont1=\tenrm \scriptfont1=\tenrm \scriptscriptfont1=\tenrm
\attribute0=1
% mlist_to_hlist callback saves head.nucleus for phase 1 (no reuse) and phase 2 (reuse):
{\setbox0=\hbox{$a$}}
\directlua{check_no_reuse()}    % node.set_attribute(saved, 0, 2)
{\setbox0=\hbox{$a$}}
$b\directlua{check_reuse()}$    % b allocates a math_char before set_attribute
\end
```

Observed terminal output:
- **LuaTeX (`minref.out`):**
  ```
  PHASE1_SAVE direct=98 char=97 attr=72
  NO_REUSE_BEFORE direct=98 type=math_char char=0 attr=72
  warning  (nodes): node 98 has an attribute list that is free already, case 1
  NO_REUSE_AFTER
  PHASE2_SAVE direct=98 char=97 attr=72
  REUSE_BEFORE direct=98 type=math_char char=98 attr=72
  REUSE_AFTER
  ```
- **lisptex (`minsub.out`):**
  ```
  PHASE1_SAVE direct=101 char=97 attr=102
  NO_REUSE_BEFORE direct=101 type=math_char char=97 attr=102
  warning  (nodes): #<KERNEL math_char/0 freed {12041A2883}> has an attribute list that is free already, case 1
  NO_REUSE_AFTER
  PHASE2_SAVE direct=105 char=97 attr=106
  REUSE_BEFORE direct=105 type=math_char char=97 attr=106
  warning  (nodes): #<KERNEL math_char/0 freed {12041A4433}> has an attribute list that is free already, case 1
  REUSE_AFTER
  ```

When the freed slot is not reused (Case A), LuaTeX emits the exact same `case 1` warning as lisptex. When `b` reuses slot `98` (Case B), LuaTeX silently aliases `saved` to `b` (`char` changes `97 -> 98`) and emits no warning.

## Audit of (a) and (b) paths and ancillary notes

All freeing and attribute-refcount paths listed in the brief were compared against LuaTeX C sources:
- `box_end`, `begin_box` (`\box`, `\copy`, `\lastbox`, `\vsplit`), `eq_destroy`, `eq_define`/`geq_define`/`unsave` (including `invalidate-attribute-cache` in `host-group-ending`), `tex.box`/`tex.setbox`/`node.direct.setbox`, `\vcenter`/`\Udelimiterunder`/`\mathop`, `mlist_to_hlist` (`assign_new_hlist` / `free-noad`), `flush_node`, `delete_attribute_ref`, and `set_attribute` all match LuaTeX's lifetime and refcounting rules.

## Options considered (option 1 was taken)

1. **Option 1 (Recommended): Make `set-attribute` / `unset-attribute` a silent no-op when `(node-freed node)` is true** (keeping the `references == 0` warning when `(not (node-freed node))`).
   - **Why:** In lisptex a freed node is known-freed (`node-freed = t`), whereas LuaTeX's `set_attribute` cannot distinguish a freed-and-unreused node from a live node with a corrupt attribute list and only checks `attr_list_ref(p) == 0`. Ignoring `set-attribute` / `unset-attribute` on freed nodes:
     - resolves `varlim-commands.pvt` (and any similar benign use-after-free in TeX Live Lua packages) without mimicking C memory aliasing;
     - avoids reviving a freed `attribute-list`'s refcount to `1` and leaking newly inserted `attribute` nodes into `*usage*`;
     - is strictly safer than LuaTeX (never silently corrupts an unrelated newly-allocated node);
     - preserves the `case 1` / `case 2` warning for any *live* node whose attribute list was mistakenly freed (catching genuine engine refcounting bugs).
   - **Trade-off:** Diverges from LuaTeX on synthetic tests that explicitly call `node.set_attribute` on a freed, un-reused node (like `probe4-min.tex` Case A), where LuaTeX prints `warning (nodes): node N has an attribute list that is free already, case 1`. No existing test in `tests/nodes/` or `tests/nodelib/` tests that case.
   - If adopted, we should also fix the `case 1` / `case 2` warning format (for live nodes) to print `node ~d` (or avoid printing Lisp object addresses).

2. **Option 2: Keep the warning on freed nodes as-is** (and optionally fix the warning text to `node ~d` instead of `#<KERNEL ...>`).
   - **Why:** Matches LuaTeX on un-reused dangling handles (Case A) and surfaces the real upstream bug in `latex-lab-unicode-math` / `luamml`.
   - **Trade-off:** `varlim-commands.pvt` stays diverged on `terminal` and `main.log` (PDF identical) unless TeX Live fixes `\luamml_ignore:\mathstrut` / `luamml-structelemwriter.lua` or the harness/document accounts for the upstream bug.

3. **Option 3 (Not recommended): Replicate LuaTeX's per-size LIFO freelist (`free_chain[s]`) in `src/nodes/memory.lisp` + `src/nodelib/numbers.lisp`.**
   - **Why not:** Would require pooling every engine node allocation by LuaTeX's exact C word size and mutating/aliasing freed structs on reuse — intentionally reintroducing C use-after-free aliasing in Lisp. Brittle against any tiny allocation-order difference (if a different node landed in the reused slot, it could silently corrupt PDF tagging instead of matching LuaTeX's lucky overwrite).

## Commands run

- Build and baseline reproduction (`varlim-commands.pvt` diverges only on the `case 1` warning in `terminal` and `main.log`; `main.pdf` is `identical`):
  ```
  flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp \
    /home/taylor/worktrees/.lisptex-hold.sh agent-job -- timeout --kill-after=10 870 \
    nix develop -c bash -c 'scripts/test/build.sh && scripts/test/corpus.sh --tag=lvt --jobs=1 --keep latex2e/required/latex-lab/testfiles-math-luatex/varlim-commands.pvt'
  ```
- Memory-index and node-count probes on `lualatex`, `luatex --ini`, and `build/lisptex`:
  - `/home/taylor/.cache/lisptex-tmp/x-freed/run_probe3.sh` (all 4 formulas of `varlim-commands.pvt`)
  - `/home/taylor/.cache/lisptex-tmp/x-freed/run_probe4.sh` (`\varinjlim_a` with pre/post `mlist_to_hlist` tracking + `probe4-min.tex`)
