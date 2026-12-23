# m3-shape: hyphenation, ligatures and kerns over node lists

## What exists

`lisptex-shape` (package `lisptex.shape`), on `lisptex-nodes`, `lisptex-fonts` and `lisptex-hyph`. Ported from `lang/texlang.c` (`hnj_hyphenation`, `new_hyphenation`), `lang/hyphen.c` (`hnj_hyphen_hyphenate`) and `font/luafont.c` (`handle_ligaturing`, `handle_kerning`, `new_ligkern`).

- Hyphenation: word starts and ends, `\hyphenationbounds`, `\hyphenationmin`, hjcodes with lengths, exceptions with `{pre}{post}{replace}[n]`, explicit hyphens, compound words, all penalty modes.
- Ligatures: all cases across and inside discretionaries, boundary characters and nodes, `init`/`select` pairs, `\discretionaryligaturemode` 0 to 2.
- Kerns: around and inside discretionaries, removal of boundary characters and ghosts.

## Exported API

`make-shaper` holds what the passes read from the engine. All slots have setf-able `shaper-` accessors.

| Slot | Meaning |
| --- | --- |
| `find-font` | function from a font number to a `lisptex.fonts` font or NIL |
| `hyphen-char` | function from a font number to `\hyphenchar` |
| `languages` | a `lisptex.hyph` language table |
| `hyphen-penalty`, `ex-hyphen-penalty`, `automatic-hyphen-penalty`, `exception-penalty`, `hyphen-penalty-mode`, `ex-hyphen-char`, `automatic-hyphen-mode`, `compound-hyphen-mode`, `hyphenation-bounds`, `first-valid-language`, `discretionary-ligature-mode` | the TeX parameters |

| Function | LuaTeX |
| --- | --- |
| `new-hyphenation shaper head tail [callback]` | `new_hyphenation` |
| `new-ligkern shaper head tail &key ligaturing kerning` | `new_ligkern`, returns the new tail |
| `lang-hyphenate shaper head [tail]` | `lang.hyphenate`, returns head and tail |
| `node-ligaturing`, `node-kerning shaper head [tail]` | `node.ligaturing`, `node.kerning`, return head and tail |
| `hyphenate`, `ligature`, `kern-list` | `hnj_hyphenation`, `handle_ligaturing`, `handle_kerning` |

A callback is NIL (none), a function of head and tail, or `:disabled` (registered as `false`). HEAD is a dummy node before the list for all but the Lua functions. Constants name the subtypes of discretionaries, boundaries and kerns. `shape-error` is a continuable error for broken exceptions.

**Use one shaper for the whole run.** LuaTeX's null is a real node at address 0. The passes write to its links when they run off the start of a list, and read them back later, even in another paragraph. The shaper keeps that node.

## LuaTeX behaviour reproduced on purpose

- A kern or ligature at the start of a discretionary part is lost if the first node there has no prev link, which is the normal state of parts made by TeX or read by Lua. The kern stays reachable from node 0.
- If the first glyph of a word moves into the discretionary behind it, the rest of the list gets no ligatures (unless node 0 has a link, see above).
- Only the first formula in a list is skipped as a whole when looking for words.
- Between two adjacent discretionaries with an empty pre-break text, `init`/`select` pairs gain a `glue_spec` node, a copy of node 0.
- An exception can swallow the internal end marker, a penalty of subtype `word`, which then stays in the list.
- A character hyphenated before something other than a glyph takes its font and language from whatever fields lie at that place.

## Needs from other modules

- `lisptex-fonts`: the right boundary character must keep the ligatures and kerns of the TFM's boundary character (`copy_charinfo` copies them); `load-tfm` clears them. `program-code` in `src/shape/shaper.lisp` works around it and can go once that is fixed.
- `lisptex-hyph`: please export the pattern matcher (`hnj-match-levels`, `sequence-to-codepoint-vector`), the pattern dictionary (`tex-language-patterns`) and an exception lookup (`tex-language-exceptions`). `hyphenate-word` cannot serve compound words, so `src/shape/hyphenation.lisp` uses these internals with `::`.

## Known gaps

- Results that depend on LuaTeX's allocator are not reproduced: lists that still contain a node the pass has freed (after Lua cleared a prev link), and language data read from a node too short to have it (penalty, boundary, adjust, whatsit) or from a discretionary. The tests skip and count the former, and the generators avoid the latter.
- `apply-exception` on broken exceptions (`broken pattern n`) is not compared with LuaTeX.
- Callbacks are only tested against our own passes. The paths through `\hbox` and `\par` wait for the engine.
- Glyph expansion and SyncTeX fields are not touched. Fonts made in Lua are not tested.
- A ligature program that never ends hangs, as in LuaTeX.

## Tests

`make test SYSTEMS="lisptex-shape"` takes about 20 s. `LISPTEX_SHAPE_TRIALS=200` raises the budget (default 20 batches of 400 cases per generator). Scratch files honour `TMPDIR`; each LuaTeX run is limited to 5 s and 2 GB. The test system uses helpers of `lisptex-nodes/tests`.

- A case is a list of glyphs, discretionaries and other nodes with random TeX parameters and language settings. It runs through `lang.hyphenate`, `node.ligaturing` and `node.kerning` in LuaTeX and here. The lists are compared after every pass: all fields, attributes, components, prev links and the tails of discretionary parts. Half of the cases compare only the final list, since looking at a list from Lua changes it.
- Fonts: cmr10, cmti10, cmtt10, ecrm1000, ecti1000, cmr10 at 11pt without hyphenation, and six generated fonts per batch with dense programs, all useful ligature operators and both boundaries.
- One generator mixes everything; the other concentrates on words, exceptions, explicit hyphens and language switches.
- Many cases share one LuaTeX process, so what stays at address 0 is compared too.
- Pinned small lists, directed cases for formulas and for breaks after the last letter of a word, and the engine entry points against the single passes.

Default run:

```
13 of 8000 cases had no defined result
0 of 8000 cases had no defined result
Passed:   119
Failed:     0
Skipped:    0
PASS      lisptex-shape              15s
```

During development more than 130,000 further cases were compared, on earlier versions of the code.

22 bugs were planted one at a time; the tests found 21. The first version of the tests needed up to 17,000 cases for some of them and missed two (nested formulas, characters styled by a rule), which led to the second generator and two directed tests. Not all were run again on the final tests. The survivor drops the test of `\firstvalidlanguage` at the end of a word. As far as we can tell it only matters if a compound word changes to a language below that limit and that language has an exception ending in a hyphen.

## Environment

`nix develop` from the repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
