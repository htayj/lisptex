# x-limits: configurable limits and exact input stack maxima

## Configurable limits

lisptex had LuaTeX's limits as constants, so `max_print_line=1000 lualatex file.tex` still broke lines at column 79. They are read at the start of a run now, as `setup_bound_var` in mainbody.c does: from kpathsea (environment, texmf.cnf, `--cnf-line`), or from `texconfig` when a Lua init script has turned kpathsea off.

| Limits | Effect |
|---|---|
| `max_print_line`, `error_line`, `half_error_line` | line breaks on the terminal and in the log, the two context lines, the cuts of token lists |
| `stack_size`, `param_size`, `nest_size`, `save_size`, `max_in_open`, `expand_depth` | the capacity errors at the configured size |
| `buf_size` | grows as in LuaTeX; a line of a file that does not fit ends the run |
| `level_max`, `level_chr` | the input level in macro traces |
| `dvi_buf_size`, `hash_extra`, `max_strings`, `strings_free`, `pk_dpi` | the DVI buffer, the statistics, the `status` fields, the bounds |

Values are parsed like `atoi`, clamped to the inf and sup bounds of the source, and bad values give LuaTeX's `Bad value (N) in environment or texmf.cnf` message. The consistency checks end the run with `Ouch---my internal constants have been clobbered!`. A format does not carry the values of the run that dumped it. `trace_extra_newline` of `texconfig` has its effect too.

The harness still removes `max_print_line`, `error_line` and `half_error_line` from the environment of a run unless a test sets them.

## Input stack maxima

30 of the 1421 l3build tests differed from LuaTeX only in the first number of ` 74i,6n,80p,...b,272s stack positions`: 29 had one level too many and one (`m3fp-symbolic002`) one too few. Causes:

- `\aftergroup` tokens after the first one are put in front of the token list that is being read, as `reinsert_token` does; lisptex pushed a level for each.
- An empty token list is pushed as a level too; lisptex left it out.
- The new maximum is stored before the overflow is reported, so a full stack reports 10000i.
- A macro's level is pushed before its parameters are counted.

## Tests

- `tests/engine/programs/aftergroup-input-stack.tex`, `input-stack-overflow-stats.tex`
- `configurable-limits`: generated programs with random, boundary, clamped and bad values given through the environment, `--cnf-line` or both. 100 of 100 agree with LuaTeX.
- `format-does-not-carry-dumper-limits`: a format dumped under one set of limits and loaded under two others.
- Unit tests for the number parser, the printer widths and the token stack.

## Speed

`latex/beamer.tex` took 4.6 s in the check of this branch and 4.3 s before it. These are single runs under different load, so a small loss is possible and not measured.

## Gaps

- `configurable-limits` never sets `buf_size=99999999999`: LuaTeX clamps it to 100 MB and allocates that much.
- When LuaTeX itself is ended by a signal, a program counts as `crashed` and not as compared.
- `fix_mem_init` is not read: lisptex has no such memory.
