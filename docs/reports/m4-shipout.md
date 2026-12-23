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
| `parameter host name` | `:output-mode :tracing-output :tracing-stats :h-offset :v-offset :page-width :page-height :page-left-offset :page-right-offset :page-top-offset :page-direction :year :month :day :time :dvi-buffer-size` |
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

