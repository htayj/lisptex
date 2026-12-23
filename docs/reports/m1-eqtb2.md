# m1-eqtb2: one primitive table, `\showgroups`, `prepare_mag`, replayable traces

Branch `w/m1-eqtb2`. Changes `lisptex-eqtb` and `lisptex-commands`.

## For the lead

### Merging with m1-expand

- `lisptex.engine` `:use`s `lisptex.eqtb` and already defines `print-code`, `prepare-mag` and `show-save-groups`. The new exports are therefore called `print-code-point`, `prepare-magnification` and `write-save-groups`. The engine can replace its own versions with these when convenient.
- Every symbol exported before is still exported by both packages.
- `lisptex.commands:print-cmd-chr` and `*primitive-rows*` are now the same symbols as the `lisptex.eqtb` ones. A package can use both without a name conflict.
- `print-cmd-chr` declares its command as `(unsigned-byte 8)`; the commands version accepted any non-negative integer.

### Change needed in lisptex-print (not my module)

`host-diagnostic` still works and receives the same text. To break long trace lines as LuaTeX does, `src/print/adapters.lisp` needs this method (tried against `master`'s printer over 300 random programs, all equal to `luatex`):

```lisp
(defmethod lisptex.eqtb:host-diagnostic-operations ((host printing-host) operations fresh-line-p)
  (let ((p (host-printer host)))
    (with-diagnostic (p)
      (when fresh-line-p (print-nlp p))
      (loop for (kind . argument) in operations
            do (ecase kind
                 (:print (lprint p argument))
                 (:tprint (tprint p argument))
                 (:code (print-code p argument))
                 (:newline (print-ln p))
                 (:fresh-line (print-nlp p)))))))
```

Host print methods (`host-print-token-list`, `-box`, `-shape`, `-glue`) write to the stream they are given. Text written with ordinary stream functions counts as `print`. For what LuaTeX sends through `tprint` they must call `tprint-text`, and for a character code `print-code-point`. This matters: `show_token_list` prints `->` with `tprint`, and writing it as plain text breaks a long macro trace one byte early.

## What changed

- **One primitive table**: `*primitive-rows*` in `src/eqtb/codes.lisp`. `src/commands/table.lisp` keeps only the command names, and its generator is reduced to match. Both generators were rerun.
- **One `print-cmd-chr`**: in `src/eqtb/show.lisp`, with LuaTeX's signed decoding of `\Umathchar`, so `show-eqtb` and assignment tracing are fixed too.
- **Print operations**: `host-diagnostic-operations`, `call-with-print-operations` (also for `print-meaning` or `write-save-groups` output), `write-print-operations`, `tprint-text`, `print-code-point`.
- **`\showgroups`**: `(write-save-groups eqtb nest stream)`. `nest` is a vector of `(make-nest-level mode left-p)`, outermost first. Modes are `:vertical`, `:internal-vertical`, `:horizontal`, `:restricted-horizontal`, `:display-math`, `:math`. The caller does `print_nl("")` first and wraps it in a diagnostic.
- **`prepare_mag`**: `(prepare-magnification eqtb)`, with `true-inch`. Errors go to the new `host-error (host message help)`, which warns by default.

### Save stack records `write-save-groups` reads

Push these below `new-save-level`, as LuaTeX does (`set-saved-record`, then advance `save-ptr`):

| Group | Records, first pushed first |
| --- | --- |
| hbox, vbox, vtop | boxcontext, boxspec, boxdir, boxattr, boxpack |
| align (outer), vcenter | boxspec |
| insert, vadjust | saved-insert or saved-adjust |
| disc | saved-disc (part number) |
| math, math shift, math left | textdir |
| math choice | saved-choices, textdir |
| `\eqno`, `\leqno` | saved-eqno, textdir |

## LuaTeX behaviour reproduced, and one divergence

- The box context shown is not the box context: LuaTeX reads the record holding the `to`/`spread` size, so `\hbox to 10pt{` shows as `\moveright10.0pt\hbox to10.0pt{`.
- `\vadjust` groups show as `\insert` followed by the line number.
- **Divergence**: inside `\eqno`, LuaTeX reads the text direction node and prints `[unknown command code! (52, <node address>)]`. We print `\eqno` or `\leqno`.

## Tests

Each run took a slot and was capped, one suite at a time:

```sh
flock -w 7200 /home/taylor/worktrees/.lisptex-slot.$((RANDOM % 2)) agent-job -- nix develop path:$PWD -c \
  bash -c 'ulimit -v 16000000; timeout 2000 make test JOBS=1 SYSTEMS=lisptex-eqtb'
```

Last runs:

```
Passed:   752
Failed:     0
Skipped:    0
PASS      lisptex-eqtb              143s

Passed:  3243
Failed:     0
Skipped:    0
PASS      lisptex-commands           10s
```

New oracle tests against `luatex --ini`:

- `\tracingassigns`/`\tracingrestores` lines for `\Umathchardef`, `\Umathcode` and `\Udelcode`: every family 0-255, plus random programs. With the old decoding planted back, both failed.
- `\showgroups`: every opener from five starting modes, plus random nests.
- `prepare_mag`: error messages and the resulting `\mag`.
- Traces longer than `max_print_line=79`, replayed by a small line breaker in the test.

## Known gaps

- `\showgroups` for output groups is not compared with the engine. The `\setbox`, `\shipout` and `\leaders` context branches cannot be reached in LuaTeX because of the offset above, so they are untested.
- `true-inch` is checked by a unit test only.
- Long-line replay covers assignment and restore traces, not group traces, `\showgroups` or `\meaning`.
- `make test` with both systems and `JOBS` above 1 on an empty fasl cache failed once: both compiled `lisptex-arith` at the same time and one could not load the fasl.
- `docs/reports/m1-eqtb.md` and `m1-commands.md` still describe `\showgroups`, `prepare_mag` and the duplicate table as open.
