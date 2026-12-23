# m5-mlist: math lists into horizontal lists

## What exists

`lisptex-math` (package `lisptex.math`, `src/math/`), on `lisptex-arith`, `lisptex-nodes`, `lisptex-fonts` and `lisptex-pack`. A port of LuaTeX 1.22.0 `tex/mlist.c`, with the parts of `texmath.c` that hold math parameters and family fonts:

- `mlist_to_hlist`, both passes, for every noad type: simple noads of all thirteen subtypes (ord, the three op forms, bin, rel, open, close, punct, inner, under, over, vcenter), radicals (`\radical`, `\Uradical`, `\Uroot`, `\Uunderdelimiter`, `\Uoverdelimiter`, `\Udelimiterunder`, `\Udelimiterover`, `\Uhextensible`), fractions including skewed ones and all their options, accents (top, bottom, overlay, the fixed flags, the fraction), fences with `\middle` and the `\Uleft` options, style and choice nodes, and the glue, kern, rule and penalty nodes a math list may hold.
- Scripts: `make_scripts` with `\mathscriptsmode` 1 to 5, `\mathscriptboxmode`, `\mathscriptcharmode`, the no-script options and OpenType cut-in kerns.
- Operators: `make_op` with limits, nolimits, `\mathnolimitsmode` and `\Umathnolimitsubfactor`/`supfactor`.
- Delimiters: the search through `\delimiterfactor`/`\delimitershortfall`, successor chains, traditional extensible recipes, OpenType vertical and horizontal variants and parts, `\mathdelimitersmode`.
- Spacing between atoms from the `\Umath...spacing` tables, penalties (`\binoppenalty`, `\relpenalty`, `\prebinoppenalty`, `\prerelpenalty`, `\mathpenaltiesmode`), and the ord ligature and kern pass (`make_ord`).
- Italic corrections with `\mathitalicsmode`; `\mathrulesmode`, `\mathrulesfam`, `\mathrulethicknessmode`, `\mathdefaultsmode`, `\mathflattenmode`, `\mathdirection`, `\nokerns`, `\noligs`.
- The parameter table: 113 parameters in 8 styles, filled as `fixup_math_parameters` fills it from the `\fontdimen`s of families 2 and 3 or from OpenType MATH constants, with the defaults of `finalize_math_parameters` and the initial spacing table.
- Around a formula: the math nodes of `after_math` with `\mathsurround`, `\mathsurroundskip` and `\mathsurroundmode`, and the direction nodes of a formula that runs against the text.

Scanning math input (the rest of `texmath.c`) is not here. `flattened-kernel-p` gives the scanner the `\mathflattenmode` rule of `close_math_group`.

## Exported API

**State.** `make-math-state packer &rest settings` makes a `math-state`. It holds what `mlist.c` reads from eqtb, and this module does not read eqtb: the engine sets the slots.

| Slots (`math-state-...`) | Meaning |
|---|---|
| `packer` | A `lisptex.pack:packer`. Its font source serves this module too, and its `text-direction` is the direction of new boxes |
| `thin-mu-skip med-mu-skip thick-mu-skip` | Glue specs, or NIL for zero glue |
| `delimiter-factor delimiter-shortfall null-delimiter-space script-space` | |
| `bin-op-penalty rel-penalty pre-bin-op-penalty pre-rel-penalty penalties-mode` | |
| `italics-mode scripts-mode nolimits-mode delimiters-mode rules-mode rules-fam rule-thickness-mode script-box-mode script-char-mode defaults-mode flatten-mode` | The `\math...mode` parameters. `script-box-mode`, `script-char-mode` and `flatten-mode` start at 1 as in iniTeX |
| `direction old-math disable-lig disable-kern` | `\mathdirection`, `\matholdmode`, `\noligs`, `\nokerns` |
| `surround surround-mode surround-skip` | For `surround-node` |
| `error-hook` | Called with the message and help lines of an error LuaTeX recovers from; without it the error is signalled as a `math-error` warning |
| `char-warning` | Called with font and character for a missing character |
| `letter-p` | Whether a character has category 11, for the italic rules of OpenType fonts |
| `make-extensible-hook mlist-to-hlist-hook` | The callbacks; a function, NIL, or `:disabled` |

`(math-parameter state key style)` reads and sets `\Umath<key>` for a style; a spacing parameter holds a glue spec or one of `+thin-mu-skip-code+`, `+med-mu-skip-code+`, `+thick-mu-skip-code+`. `math-parameter-keys`, `math-parameter-name`, `math-parameter-code` and `spacing-parameter` name the parameters; `math-constant-names` and `math-constant-code` name the MATH constants.

`(setf (family-font state family size) font)` is `\textfont`, `\scriptfont` and `\scriptscriptfont`: it runs `fixup-math-parameters` as LuaTeX does. `finalize-math-parameters` is what TeX does on entering a formula. `initialize-math-spacing` fills the spacing table.

**Conversion**

| Function | Notes |
|---|---|
| `mlist-to-hlist state mlist style penalties` | Returns the hlist; the noads are freed |
| `run-mlist-to-hlist state mlist style penalties` | Finalizes the parameters and goes through `mlist-to-hlist-hook`, as TeX does at the end of a formula |
| `inline-math state mlist &key penalties` | The list of an inline formula: math nodes, direction nodes, and the converted list, with the text direction set to the math direction meanwhile |
| `surround-node state subtype` | One math node of `after_math` |
| `make-extensible state font char size min-overlap horizontal attributes` | `make_extensible`, for `node.extensible` and the like |
| `flattened-kernel-p state mlist` | Whether a braced group of this list loses its braces |

Styles are the numbers 0 to 7 (`+display-style+` ... `+cramped-script-script-style+`), with `cramped-style sub-style sup-style num-style denom-style style-size style-name`.

**Fonts.** Font data comes through generic functions on what the packer's font source returns from `find-font`: `font-at-size font-parameter-count font-parameter font-math-constant-count font-math-constant font-old-math-p font-skew-char`, and per character `char-present-p char-metrics char-vertical-italic char-top-accent char-tag char-successor char-variants char-has-kerns-p char-has-ligatures-p char-kern char-ligature char-math-kerns`. There are methods for the TFM fonts of `lisptex-fonts` and for `table-font`.

`make-table-font &key name size parameters math-constants old-math no-math characters` makes a font from plain tables with the keys of a LuaTeX font table: per character `:width :height :depth :italic :vert-italic :top-accent :next :extensible :vert-variants :horiz-variants :kerns :ligatures :mathkern`. With MATH constants it is an OpenType math font, without them a traditional one, with `no-math` one loaded with `nomath`.

`font-set` is a font source for both this module and the packer: `(add-font set number font &key skew-char)`.

`math-fatal-error` stands for LuaTeX's confusions and fatal errors.

## LuaTeX behaviour reproduced on purpose

- A parameter that is not set is reported every time `mlist.c` reads it, and it reads some several times: `\Umathaxis` four times for a fraction with a rule, a limit gap twice when the gap wins. The reads are in LuaTeX's order, including the arguments of `overbar`, which its compiler evaluates last to first. The message names the parameter by its C identifier, as in `\Umathlimit_below_vgap`.
- `cur_f`, `cur_c` and `cur_size` outlive a formula: they are slots of the state. Whether the offset between limits is dropped depends on the font of the character fetched last, which can be one of an earlier formula.
- Building an extensible repairs a recipe with negative fields or without a fixed part in the font itself, so the error comes once per character.
- An all-zero delimiter makes a null box that keeps the attribute list of a new box as well as the delimiter's.
- Limits around an operator of an OpenType font: LuaTeX looks for fences in the list of the nucleus after it has freed that list. Only what it reads from the first noad is reproduced.
- A spacing parameter set by `\Umath...spacing=\medmuskip` holds a copy of the glue, not the code for `\medmuskip`: the glue between the atoms then has subtype 0. This is the engine's to do when it assigns.
- A character of a font loaded with `nomath` has an accent attachment of zero, others have none unless the table gives one.

## Where this module departs from LuaTeX

- A recipe whose extenders add no length, such as an extender with a zero advance and an empty glyph: LuaTeX never returns. Here it is a `math-fatal-error`.
- Reading a `\fontdimen` beyond those the font has, as `fixup_math_parameters` does for the null font: LuaTeX reads memory past the array, here it is zero.

## Things the engine has to do

- The ligature and kerning passes over a finished `\hbox` take the glyphs of a formula too, in spite of the protection that `mlist.c` gives them: two neighbouring glyphs of one font are kerned, and ligatured if `mlist.c` did not get to them, as with `\noligs=1` or between atoms that are not ords. `$\mathrel x\mathrel y$` in a box gets the font kern of `xy`.
- TeX stops at 100 errors in a paragraph, and an unset math parameter can make dozens.
- After `\Umath...spacing=... minus 5fill` TeX looks ahead for another `l`, expanding what follows before it assigns.

## Tests

`tests/math/`, system `lisptex-math/tests`:

    flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp agent-job -- nix develop -c make test SYSTEMS="lisptex-math" JOBS=1

Output of that command with `SYSTEMS="lisptex-math lisptex-arith"`, at the last commit:

    env JOBS=1 scripts/test/run-all.sh lisptex-math lisptex-arith
    === summary ===
    PASS      lisptex-math                8s
    PASS      lisptex-arith               3s

`LISPTEX_MATH_TRIALS` sets the number of batches of 250 cases per property, 8 by default.

Fonts: cmr, cmmi, cmsy at 10, 7 and 5pt and cmex10 in families 0 to 3 as in plain TeX, and seven table fonts defined on both sides, in LuaTeX with `font.define`: three OpenType math fonts with all MATH constants, one with some missing, one with `oldmath`, a traditional font with 22 parameters and extensible recipes, and one with `nomath`. Their characters have italic corrections, accent attachments, successors, vertical and horizontal parts, math kern tables, kerns and ligatures.

**Oracle properties**

- `mlist-to-hlist-agrees-with-luatex`: random noad trees of every type, with random styles, penalties, mode parameters, `\Umath` parameters and family fonts, are built in LuaTeX with the node library and converted by `node.mlist_to_hlist`. Every node of the result, to any depth, with its subtype, dimensions, shift, glue setting and list, and the error messages in the log, must equal ours.
- `formulas-typeset-as-in-luatex`: random formula source is typeset by LuaTeX in `\hbox{$...$}` and shown with `\showbox`. The test builds the math list that TeX's scanner makes of that source, converts it with `inline-math`, kerns the glyphs as the engine's pass over the box does, packs the list and prints it with the nodes module's `show-box`. The texts must be equal. A formula whose result holds two neighbouring glyphs with a ligature is not compared, because the engine's ligature pass would change it: in a sample of 5,000 generated formulas this happened to none, since the generator leaves `\noligs` alone and puts characters with ligatures next to each other only as ords, which `mlist.c` ligatures itself. The test fails if that passes 2%.
- In both, a case on which LuaTeX stops at its hundredth error passes only if we count as many errors, and the cases after it are run again.
- `pinned-cases-agree-with-luatex`, `the-last-character-outlives-a-formula`: counterexamples found on the way, checked against LuaTeX.

**Without a reference:** the result is a doubly linked list without noads at any depth; a conversion gives the same result twice; the style functions and parameter names.

**How much the properties were run.** Besides the default budget, the last runs after the final change were two rounds of 10,000 node-level cases and 10,000 formulas each, and the round before that three, all without a difference. What the properties found on the way, each now fixed or pinned:

- a limit gap, the axis height and the fraction parameters are read several times, and each read reports the error again;
- the order of the errors of `\overline`;
- the accent attachment of a `nomath` font;
- `cur_f` carried over from the formula before;
- a quadratic loop in measuring extensibles, where LuaTeX adds integers and this module looked up font metrics: now one sum per repeat count;
- no direction nodes and wrong box directions for a formula against the text direction;
- in the test's own model of TeX: the copy made of `\medmuskip`, the lookahead after `fill`, double scripts on an accent that replaced its braces, the 100 error limit, and the passes over the box.

**Mutation check.** 29 bugs were planted one at a time in `src/math` (a wrong sign, constant, comparison, parameter or branch in scripts, delimiters, fractions, operators, accents, the second pass, the parameter fixup, the math kern lookup, the ord ligatures, the surround nodes) and the suite run with 4 batches. 27 did not pass: 26 made a test fail, and removing the guard against extenders without length made the suite hang until its time limit. At first the ligature types of `make_ord` passed, and the guard passed while no test font had such a recipe; the generators now make runs of neighbouring ords with ligatures of every type, which was checked by planting those bugs again, and the guard has a test of its own, which was not. The two that still pass:

- `>` for `>=` in the math kern lookup: it shows only when a script's height equals a height of the kern table exactly;
- the fence italic of limits, which is on the path that reads freed memory and is kept out of the generators.

Expression coverage of `src/math` under the generator, measured once with `sb-cover` before the table fonts were added, was 78 to 86% for the files that do not depend on OpenType data; the table fonts were added because the rest was not reached.

## Known gaps

- Inputs on which LuaTeX's own answer depends on stale memory are kept out of the generators, so they are untested:
  - limits on an operator whose nucleus is a list, with an OpenType font (the freed list above);
  - a delimiter over or under a nucleus (`\Uunderdelimiter` and its relatives) with an all-zero delimiter and a width: `do_delimiter` returns without saying whether it stacked the delimiter, and the caller reads the flag anyway. Here the flag is false.
  - a degree on a radical that is not a `\Uroot`, which TeX cannot make: LuaTeX does not return.
- The `mlist_to_hlist` and `make_extensible` callbacks are hooks without tests against Lua.
- Attribute lists are set as LuaTeX sets them, but the dumps of the tests do not compare them.
- Display math (`finish_displayed_math`, `\eqno`) is not here; it belongs with the engine's paragraph code.
- `\matholdmode` and `\mathpenaltiesmode` are passed through but not varied by the generators.

## Needs in other modules

- `lisptex.nodes.tests:run-luatex` has no time limit. LuaTeX can loop forever on bad input, which leaves a process running after the test. `tests/math/reference.lisp` has `run-reference`, the same with `timeout` and `ulimit -v`; it would be better placed in the nodes tests.
- `lisptex-shape` kerns only TFM fonts, so the formula test has its own few lines for the kerning pass over table fonts.

## Environment

The flake's `nix develop` shell: LuaTeX 1.22.0 (TeX Live 2025), SBCL 2.6.8.
