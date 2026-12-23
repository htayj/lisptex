# m4-shipout: ship_out and the DVI back end

## What exists

`lisptex-shipout` (package `lisptex.shipout`, `src/shipout/`), on `lisptex-nodes`, `lisptex-pack`, `lisptex-fonts`, `lisptex-dvi` and `lisptex-arith`. Ported from `pdf/pdfshipout.c`, `pdf/pdflistout.c`, `pdf/pdffont.c` (`output_one_char`), `font/vfpacket.c`, `tex/backend.c` and `dvi/dvigen.c` of LuaTeX 1.22.0:

- `ship_out` for pages and forms: the `[n]` text, `\tracingoutput`, the huge page check, page size and origin, `\deadcycles`, flushing, the page number callbacks.
- `hlist_out` and `vlist_out`: all four directions, dir nodes, glue rounding, the four kinds of leaders, rules, discretionaries, whatsits, `\savepos`.
- Virtual font packets, including font expansion.
- A back end protocol, and the DVI back end on it.

It does not depend on the engine.

| File | Contents |
|---|---|
| `host.lisp` | What the engine supplies, and `simple-host` |
| `backend.lisp` | The back end protocol and the `shipper` state |
| `geometry.lisp` | Directions, positions, glue rounding |
| `glyphs.lisp`, `lists.lisp` | The traversal |
| `ship.lisp`, `dvi.lisp` | The driver, the DVI back end |

## Use

```lisp
(defvar *shipper* (make-shipper host))      ; one per job
(ship-out *shipper* box)                    ; \shipout, tex.shipout; :form as third argument for forms
(finish-shipping *shipper* :fatal nil)      ; wrapup_backend, at the end of the job
```

`ship-out` takes the box over and flushes it. The caller handles a void box, and empties the register afterwards.

## Host protocol

Subclass `shipout-host` and implement:

| Generic function | Meaning |
|---|---|
| `parameter host name` | `:output-mode :tracing-output :tracing-stats :h-offset :v-offset :page-width :page-height :page-left-offset :page-right-offset :page-top-offset :page-direction :glyph-dimensions-mode :year :month :day :time :dvi-buffer-size` |
| `count-register host n` | `\count0` to `\count9` |
| `prepare-magnification host` | Call `lisptex.eqtb:prepare-magnification` and return `\mag` |
| `host-printer host` | A nodes printer that also has pack's `put-fresh-line`, `begin-diagnostic`, `end-diagnostic` |
| `output-offsets host`, `line-length host` | `term_offset` and `file_offset`; `max_print_line` |
| `hook host name` | Callbacks `:start-page-number :stop-page-number :stop-run`: a function, NIL, or `:disabled` for `false` |
| `report-shipout-error host id message help` | `print_err`, help, `error()` |
| `report-warning host tag message` | `normal_warning` |
| `print-error-line host text` | `print_err` alone. Has a default; override for `-file-line-error` |
| `reset-dead-cycles host` | `(setf (dead-cycles builder) 0)` of the page builder |
| `host-metrics host` | The font source the packer uses |
| `font-definition host font` | Name, checksum, size, design size |
| `char-packet host font char` | Virtual font packet, or NIL |
| `note-missing-glyph`, `memory-usage`, `update-terminal` | Optional |
| `run-stream-whatsit host node` | `\openout`, `\write`, `\closeout`; not called in leaders |
| `run-late-lua host node` | `\latelua` |
| `special-octets host node` | The text of a `\special`, expanded first if it is a late special |
| `open-output host extension` | Open the file, prompting if needed; returns the name to print |
| `write-output host octets` | Write and close it |
| `output-comment host` | `--output-comment`, or NIL |
| `make-output-backend host mode` | `:dvi` has a default method; `:pdf` is for the PDF module |

`simple-host` implements all of it with tables.

## Notes for the engine

- `shipout-error` is fatal in LuaTeX. Its kind is `:confusion`, `:overflow` or the tag of a `normal_error`. After one, call `(finish-shipping shipper :fatal t)`.
- During `\latelua`, `shipper-h` and `shipper-v` are what `pdf.getpos` returns. `shipper-last-h` and `shipper-last-v` are `\lastxpos` and `\lastypos`. `shipper-total-pages` is `status.total_pages`.
- `parameter`, `ship-out` and `prepare-magnification` are also names in `lisptex.page` or `lisptex.eqtb`. They are different functions, so do not `:use` these packages together.
- `\outputmode` is read at the first page and may not change after it.
- The DVI file stays in memory until `finish-shipping`.
- `:page-left-offset` and `:page-top-offset` only affect the page size. The box is placed by `\hoffset` and `\voffset`; the engine keeps the two pairs in step when either is assigned, as `assign_internal_value` does.

## Back end protocol

A back end is a subclass of `backend`. Methods get the shipper, whose `shipper-h`, `shipper-v` and `shipper-direction` say where the thing goes, in scaled points from the lower left corner of the page.

| Function | LuaTeX |
|---|---|
| `open-document`, `write-header`, `finish-document` | `open_file`, `write_header`, `finish_file` |
| `reference-point` | `set_reference_point`; the page size is in the shipper |
| `begin-page`, `end-page` | the same |
| `push-list`, `pop-list` | the same. Also the place for continued links (`append_link`) and `check_running_thread` |
| `place-glyph`, `place-rule` | `backend_out[glyph_node]`, `backend_out[rule_node]` |
| `place-special` | `backend_out_whatsit[special_node]` |
| `place-whatsit` | the whatsits numbered 16 and up; ignored by default |
| `place-packet-command` | `:special` and other virtual font commands; ignored by default |

Other shipper slots a PDF back end needs: `shipper-shipping` (`:page` or `:form`), `shipper-doing-leaders`, `shipper-depth` (`cur_s`), `shipper-page-width`, `shipper-page-height`. `width-to-end-direction` is `calculate_width_to_enddir`.

## LuaTeX behaviour reproduced on purpose

- Rules of subtypes 1 to 4 (box, image, empty and user rules; `\nohrule` makes empty ones) write their two dimensions to the DVI file without an opcode, so the file is damaged. LuaTeX does this.
- The width up to the end of a text direction uses glyph dimensions as packaging sees them (not negative, moved by the vertical offset according to `\glyphdimensionsmode`), while placing the glyph uses the plain metrics.
- `\latelua` and `\special` run in every copy of a leader box; `\write`, `\openout` and `\closeout` in none.
- Leader boxes in a vertical list are placed as if their direction were that of the list.
- A direction that is never ended reaches to the end of the list. An end without a beginning is ignored.
- Discretionaries are replaced in the shipped list itself.
- `movement` never reuses a distance (`:optimization :none` in `lisptex-dvi`).

## Needs from other modules

`dvi.lisp` uses two internals of `lisptex-dvi`, `out-four` and `(setf dvi-writer-h)`, for the rules without an opcode. An exported function for raw octets with an advance would replace them.

## Known gaps

- SyncTeX is not ported.
- With a PDF back end, `place-whatsit` gets everything `backend_out_whatsit` gets, but links, threads and `process_rule` are left to that module.
- After a fatal error directly inside an empty group, the push of that group is cancelled where LuaTeX writes push and pop.
- The writer in `lisptex-dvi` cannot take a preamble comment of more than 255 octets.
- `\special` in a virtual font is ignored in DVI mode. LuaTeX sends it to its PDF code there; not compared.
- Ported but not compared with LuaTeX: `\tracingstats`, the page number and stop callbacks, forms, Lua commands and nodes in virtual fonts, late specials, unmatched dir nodes, the end after a fatal error, 65536 pages.
- Specials in the tests are plain text. Expansion and `show_token_list` belong to the engine, including the cut with `\ETC.` in displays: pages with specials longer than 50 characters are not traced in the random runs.
- The error text of a huge page is compared up to its message line.

## Tests

```
TMPDIR=/home/taylor/.cache/lisptex-tmp flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 \
  agent-job -- nix develop -c make test JOBS=1 SYSTEMS="lisptex-shipout"
```

`LISPTEX_SHIPOUT_TRIALS` (default 400) sets the cases of the model property, `LISPTEX_SHIPOUT_RUNS` (12) the LuaTeX runs of each of the two oracle properties, `LISPTEX_SHIPOUT_PAGES` (25) the pages of a run. Reference runs have a 60 s timeout, `ulimit -v 2000000` and a pinned `SOURCE_DATE_EPOCH`.

Without the reference: every glyph and rule appears in the DVI file, in order and once per copy, where an independent model puts it. The model computes offsets from prefix sums, and knows TLT and TRT, nested boxes, shifts, glue of all orders, running rules and all leaders. Also: node counts return to what they were after shipping, hooks, fatal errors, and a second back end that records its calls.

Against LuaTeX: random boxes nested up to five deep, packed by `lisptex-pack` and rebuilt node by node through the `node` library, shipped with `\shipout` and `tex.shipout`. They contain glyphs of five fonts and a virtual one, missing characters, offsets, expansion, glue, kerns, math nodes, margin kerns, rules of many subtypes with indents, leaders of all kinds, discretionaries, nested text directions, specials, `\write` and `\latelua`, in all four directions. Offsets, page size, page direction, `\mag`, `\count0` to `\count9`, `\tracingoutput`, `\tracingonline` and `\glyphdimensionsmode` vary. Compared are

- the whole DVI file, octet for octet, nothing masked;
- terminal and log from the first page to the last, and the `Output written on` line;
- `pdf.getpos()`, `\lastxpos` and `\lastypos` in every `\latelua`.

Pinned cases add rules of subtypes 0 to 10, empty groups across the DVI buffer boundary, all characters of `ptmr7t`, virtual fonts with random packets, all pairs of nested directions, and a huge page.

Default run:

```
Passed:   105
Failed:     0
Skipped:    0
PASS      lisptex-shipout             8s
```

Larger run: 2,500 random runs (62,500 pages) and 20,000 model cases without a difference.

An earlier run of 600 stopped at one difference: glyphs with negative depth or a vertical offset inside a text direction in a vertical box. It was a bug in this module, is fixed, and is pinned in `text-directions-measure-glyphs-as-boxes`.

34 bugs were planted one at a time and checked with up to 40 random runs each. 33 were caught. The other one, expansion of movements in virtual characters, survived; `random-virtual-characters` was added and catches it. One caught bug, expansion of glyphs in text directions, is hit too rarely by the random runs, so `nested-text-directions` now covers it. The unmodified control passed. The random runs check mostly positions; the hooks, errors and forms rest on their examples.

## Environment

The repo flake: LuaTeX 1.22.0, SBCL 2.6.8, parachute, check-it.
