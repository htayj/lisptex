# Independent Review of `w/x-perf` Token-List Fast Paths (`r-perf`)

## Scope and Commits Audited

- **Pre-fix target reviewed:** `w/x-perf` at `3822a90` (merged into `w/r-perf`, compared with `git diff master...w/x-perf -- src/engine src/tokens src/eqtb`).
- **Post-fix target verified:** `w/x-perf` at `65bd841` (containing Bug #1 fix `5bd731f`, `Only ordinary characters are plain tokens: a raw token of Lua can carry any command`).
- **Primary code under review:** `do-listed-tokens`, `move-plain-tokens`, `skip-plain-tokens`, `get-next`, `resolve-outer-command` in `src/engine/input.lisp`, with callers in `src/engine/expand.lisp` (`macro-call`), `src/engine/scan.lisp` (`scan-general-text`, `scan-toks`), `src/engine/cond.lisp` (`pass-text`), plus `token-buffer` / `spare-buffer` in `src/engine/state.lisp`, `src/tokens/input.lisp`, `src/engine/errors.lisp`, `src/engine/dump.lisp`, and `src/texlib/status.lisp`.
- **LuaTeX 1.22 reference sources consulted:** `reference/luatex/tex/{textoken.c,expand.c,conditional.c,scanning.c,inputstack.c,align.c,commands.h,mainbody.c}` and `reference/luatex/lua/{lnewtokenlib.c,ltexlib.c,lstatslib.c}`.
- **Environment:** `flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp JOBS=1 agent-job -- nix develop -c ...`, comparing `luatex --ini` (LuaTeX 1.22.0) against `build/lisptex --ini` via `scripts/test/diff.sh --level=1 --timeout=20 --no-cache`.

---

## Confirmed Finding

### Bug #1 (confirmed on `3822a90`, reported to `x-perf` at `t2rp`, fixed in `5bd731f`): `skip-plain-tokens` skipped non-CS conditional tokens injected from Lua

**Location:** `src/engine/input.lisp`, `skip-plain-tokens` (pre-fix lines 305–315).

**Cause:**
In LuaTeX, `token.new(chr, cmd)` and `token.create(chr, cmd)` produce non-CS tokens encoded as `(cmd << 21) + chr` (`< cs_token_flag = #x1FFFFFFF`) for any command `0..156`. When injected into the input stream with `token.put_next` or `token.unchecked_put_next`, LuaTeX's `get_next_tokenlist` (`textoken.c:2076`) sets `cur_cmd = token_cmd(t)` and `cur_chr = token_chr(t)` (`cur_cs = 0`), and `pass_text` (`conditional.c:72`) checks `cur_cmd == fi_or_else_cmd` (140) and `cur_cmd == if_test_cmd` (139) regardless of whether `cur_cs` is zero.

Pre-fix `skip-plain-tokens` checked `+fi-or-else-cmd+` and `+if-test-cmd+` only in the `>= +cs-token-flag+` branch. In the non-CS (`< +cs-token-flag+`) branch it only handled `left_brace` (1), `right_brace` (2), and `tab_mark..car_ret` (4..5), silently skipping right past non-CS `if_test` (139) and `fi_or_else` (140) tokens (`\if...`, `\fi`, `\else`, `\or`).

**Reproducer:** `tests/engine/programs/perf-raw-conditionals.tex` (first 29 lines isolate the 5 failing subcases `1a`–`1e`):

```tex
\catcode`\{=1 \catcode`\}=2 \catcode`\#=6 \catcode`\&=4
\directlua{tex.enableprimitives('',tex.extraprimitives())}
\def\say#1{\immediate\write16{#1}}

\say{1a:[\expandafter\iffalse\directlua{
  local f = token.command_id('fi_or_else')
  token.put_next(token.create(120), token.new(3, f), token.create(65), token.new(2, f))
}]}
\say{1b:[\expandafter\iffalse\directlua{
  local f = token.command_id('fi_or_else')
  token.put_next(token.create(120), token.new(2, f))
}B]}
\say{1c:[\expandafter\iffalse\directlua{
  local t = token.command_id('if_test')
  token.put_next(token.create(120), token.new(14, t), token.create(121),
                 token.create('fi'), token.create('else'), token.create(67), token.create('fi'))
}]}
\def\caseone{\ifcase 1 }
\say{1d:[\expandafter\caseone\directlua{
  local f = token.command_id('fi_or_else')
  token.put_next(token.create(120), token.new(4, f), token.create(68), token.create('fi'))
}]}
\say{1e:[\expandafter\iffalse\directlua{
  local f = token.command_id('fi_or_else')
  token.unchecked_put_next({token.create(122), token.create(3, f), token.create(69), token.create(2, f)})
}]}
```

**Observed outputs before fix (`3822a90`):**

- `luatex --ini`: exit code `0`, terminal lines:
  ```text
  1a:[A]
  1b:[B]
  1c:[C]
  1d:[D]
  1e:[E]
  ```
- `build/lisptex --ini` (`3822a90`): exit code `1`, diverged on all five subcases:
  - `1a`: skipped raw `\else` and raw `\fi`, hitting `\endwrite` -> `! Incomplete \iffalse; all text was ignored after line 11.` + `Runaway text?` + `1a:[`.
  - `1b`: skipped raw `\fi` -> `! Incomplete \iffalse; all text was ignored after line 15.` + `Runaway text?` + `1b:[`.
  - `1c`: skipped nested raw `\iftrue`, closed outer `\iffalse` at inner `\fi` -> `! Extra \else.` + `! Extra \fi.` before `1c:[C]`.
  - `1d`: skipped raw `\or` straight to `\fi` -> `1d:[]` instead of `1d:[D]`.
  - `1e`: skipped raw `\else` and raw `\fi` via `token.create(chr, cmd)` + `token.unchecked_put_next` -> `! Incomplete \iffalse; all text was ignored after line 29.`.

**Fix and re-verification (`5bd731f` / `65bd841`):**
`x-perf` tightened both `move-plain-tokens` (plain non-CS commands restricted strictly to `7..12`) and `skip-plain-tokens` (stops on non-CS commands `4..5` and `>= 13`). Re-running `diff.sh` against the `65bd841` binary passes cleanly:
- `tests/engine/programs/perf-raw-conditionals.tex`: `clean: exit code 0, terminal, main.log agree`
- `tests/engine/programs/raw-conditional-tokens.tex`: `clean: exit code 0, terminal, main.log agree`

---

## Investigation of the 50-Minute Hang & Termination Audit

1. **Likely cause of the earlier 50-minute hang:** Before commit `0f80446`, `move-plain-tokens` only stopped on CS commands in `+tab-mark-cmd+..+car-ret-cmd+` (`4..5`), missing `+mac-param-cmd+` (`6`). When defining a macro inside another macro using a CS `\let` equal to `#` (a standard LaTeX3 / `expl3` idiom), `\hash 1` was copied verbatim instead of compiled to `out_param 1`. Any recursive macro whose termination checks `#1` would then test a fixed token and expand forever until killed.
2. **Audit of all loops in `w/x-perf`:**
   - `do-listed-tokens` (`src/engine/input.lisp`): unconditionally increments `index` by `1` while `(< index end)`. Always terminates.
   - `move-plain-tokens` / `skip-plain-tokens` callers (`pass-text`, `macro-call`, `scan-general-text`, `scan-toks`): every caller immediately executes `(get-next)` or `(get-token)` after the bulk step, consuming the stopping token (or popping an exhausted token list via `end-token-list`). Cannot stall on zero progress.
   - `store-tokens` (`src/engine/state.lisp`): `token-buffer-tokens` starts at length 32 and doubles via `grow-token-buffer`; always terminates.
   - `write-runs`, `write-differences`, `read-runs`, `read-differences`, `write-object`/`read-instance` (`src/engine/dump.lisp`): every run advances `start` by at least `1`; verified with format dump+load roundtrip.
   - `map-kpse-lines` (`src/kpse/cnf.lisp`): `start` advances to `end + 1` or `end + 2` every iteration (`end >= start`); always terminates.
   - **Pre-existing non-`x-perf` note:** `resolve-outer-command` (`src/engine/input.lisp:179`) loops `(take-raw-token input)` / `(end-token-list input)` after `+dont-expand-cmd+`, relying on `\noexpand`'s invariant that a CS token immediately follows in the same token list. This is untouched by `move-plain-tokens`/`skip-plain-tokens` (both stop at `>= +outer-call-cmd+`).

---

## Refuted Suspicions (Confirmed Clean by Differential Runs)

All 26 scratch programs (`t01`–`t26`, `t14b`, `t17` format roundtrip) and all 7 pinned programs (`tests/engine/programs/perf-*.tex`) were executed against both `luatex --ini` and `lisptex --ini` under `diff.sh --level=1 --timeout=20 --no-cache`. Every category below agreed identically on exit status, terminal, `.log`, and `.dvi`:

| Area / Suspicion | What was checked | Pinned program | Result |
|---|---|---|---|
| Parameter tokens & `\let` to `#`, `{`, `}`, space | `\let\hash=#`, `\let\athash=@` (cat 6), `##`, `\hash#`, `#\hash`, `\hash\hash`, illegal `#9`/`\hash x`; `\let\open={`, `\let\close=}` (must not change `unbalance` or `align_state`); `\let\sp= ` (must not be skipped as undelimited space); catcode 1/2 `[` `]`; `#[` hash-brace; `\def`, `\toks`, `\unexpanded`, `\detokenize`, delimited/braced args | `perf-plain-params-active.tex` | Clean (refuted) |
| Active characters | ASCII `~` and UTF-8 `é` (`U+00E9`) `\let` to `#`, `{`, `}`, space, `&`, `\cr`, `\fi`, `\else`, `\or`, `\iftrue`, `\outer`, `\protected`, undefined active char, `\partokenname~` | `perf-plain-params-active.tex`, `perf-outer-and-par.tex` | Clean (refuted) |
| `out_param` & `match` / `end_match` | `out_param` inside `\iffalse` (empty, plain, `\else`, nested `\iftrue...\fi`, 3-level nesting), inside `\def`, `\toks`, `\unexpanded`, delimited/braced args; non-CS `match` (13) and `end_match` (14) via `token.new` + `token.put_next` | `perf-plain-params-active.tex`, `perf-raw-conditionals.tex` | Clean (refuted) |
| `\outer` & `check_outer_validity` in every scanner status | Status 1 (`skipping`), 2 (`defining`, body + params), 3 (`matching`, delimited + braced + partial match), 4 (`aligning`), 5 (`absorbing`: `\toks`, `\unexpanded`, `\detokenize`); `\long\outer`, active `\outer`, `\suppressoutererror=1`, `chr=0` token-list space quirk | `perf-outer-and-par.tex` | Clean (refuted) |
| `\par`, `\let\par`, `\partokenname` | Non-long delimited & braced runaway after plain runs, `\long`, `\suppresslongerror=1`, `\let\mypar=\par` (allowed), `\let\par=\relax` (still forbidden via `par-token`), `\par` as delimiter (`#1\par!`), `\partokenname\mypar`, `\partokenname~` | `perf-outer-and-par.tex` | Clean (refuted) |
| Brace balance, `align_state`, tab marks & `\cr` at `align_state == 0` | Inside `\halign` and `\valign`: `{&}`, `{\cr}`, implicit `\open & \close`, `&`, `\cr`, `\crcr`, `\span`, `\let\myamp=&`, `\let\mycr=\cr` in `skip-plain-tokens` and `move-plain-tokens`; `u_template`/`v_template` plain runs, unbalanced `{`/`}` inside `\iffalse` in `u_template`, `u_template` exhaustion mid-run into cell, `\def` opened in `u_template` hitting `&` in cell macro, runaway `v_template` hitting `+frozen-end-template+`, `\omit`, periodic preamble, `\noalign`, nested `\halign` | `perf-align-and-templates.tex` | Clean (refuted) |
| `\noexpand` / `dont_expand` | `\expandafter\iffalse\noexpand\fi` / `\noexpand\else` / `\noexpand\out`, `\noexpand` on delimiters (`\noexpand;;`, `\noexpand\foo\foo`), `\noexpand\hash`, `\noexpand\cr` and `\noexpand\span` at `align_state == 0` | `perf-edef-and-delimiters.tex`, `perf-align-and-templates.tex` | Clean (refuted) |
| Protected macros & `\edef` (`scan-toks`) | `\protected`, `\protected\long`, `\protected\outer` in `\edef`, `\xdef`, `\expanded`; `\edef` with `\hash1`, expanded param digits (`\hash\one`, `\hash\prot`), `\the\toks0` containing `#`/`##`/`\hash`/`{}`/`\par`, `\unexpanded`, `\detokenize`, `\immediateassignment\edef`, `#{`, `\the\font`/`\count`/`\dimen`/`\skip`/`\everypar`/error | `perf-edef-and-delimiters.tex` | Clean (refuted) |
| Frozen CSs & `\csname\endcsname` | `+frozen-relax+`, `+frozen-primitive+`, `+frozen-end-template+`, `+frozen-fi+`, `+end-write+` (runaway `\iffalse`/`\delim` inside `\immediate\write16`), `\csname\endcsname` (`+null-cs+`) `\let` to `#`, `\fi`, `&` | `perf-boundaries-and-tracing.tex`, `perf-outer-and-par.tex`, `perf-align-and-templates.tex` | Clean (refuted) |
| `\fi`/`\else`/`\or`/`\if...` `\let` aliases | `\let\myfi=\fi`, `\myelse`, `\myor`, `\myif`, `\myiff`, `\myifcond`, `\unless\myif`, `\let\fi=\relax` in skipped token lists | `perf-boundaries-and-tracing.tex` | Clean (refuted) |
| End of token list & EOF mid-run | Macro/empty-macro/file/`\scantokens`/`\everyeof` boundaries mid-run, runaway EOF in `\scantokens`, `token.put_next` splitting `{...}` across list boundary | `perf-boundaries-and-tracing.tex` | Clean (refuted) |
| Lua-put non-CS command matrix & callbacks | `token.new` with `cmd = 0, 1, 2, 4, 6, 10 (chr 32 vs 65), 13, 14, 149, 151, 152`; `token.set_macro`; `tex.runtoks`; `token.scan_toks`; `token.scan_argument`; `\pdfvariable`; `input_level_string` & `process_input_buffer` callbacks | `perf-raw-conditionals.tex`, `perf-boundaries-and-tracing.tex` | Clean (refuted after `5bd731f`) |
| `macro-call` delimiters & KMP & brace stripping | Overlapping delimiters (`aa`, `aba`, `abab`, `abac`, `\foo\foo\bar`), compulsory prefix match/mismatch, 9 mixed params, space/implicit-space/`\par`/`\cr`/`&`/`\fi`/`\outer` delimiters, extra `}` with `\par` delimiter ("white lie"), single braced group stripping & `rbrace-ptr` across alternating params | `perf-edef-and-delimiters.tex` | Clean (refuted) |
| Tracing, `show_context`, runaway truncation & stack maxima | `\tracingcommands=3`, `\tracingmacros=2`, `\tracingifs=1`, `\tracingstats=1`; `show_context` & `runaway` truncation after >80-char plain runs; `\ifcsname` buffer boundary (`note-name-in-buffer`, raw log matched `4i,0n,1p,256b,14s` identically) and `status.max_*_stack` | `perf-boundaries-and-tracing.tex` (plus scratch `t13`, `t18`, `t26`) | Clean (refuted) |
| Input stack limit & tail recursion | 12,000-iteration tail recursion (low `max_in_stack`, confirms `end-token-list` cleanup); non-tail `\deep` overflowing `input stack size` (`10000`) with matching error/context | `perf-boundaries-and-tracing.tex`, `perf-stack-overflow.tex` | Clean (refuted) |
| Long runs, `hash_extra`, memory sharing & format v2 | 500-token runs (`grow-token-buffer`); 2,000 `\csname` entries forcing `hash_extra` CSs `\let` to `#`/`\fi`/`&`; nested `spare-buffer` with outer `\edef` runaway; `\lowercase`/`\uppercase`/`\toksapp`/`\tokspre` non-aliasing; format v2 `--ini` `\dump` + reload roundtrip (`t17-dump.tex`/`t17-load.tex` matched identically) | `perf-edef-and-delimiters.tex`, `perf-boundaries-and-tracing.tex` (plus scratch `t17`, `t19`) | Clean (refuted) |

---

## Pinned Programs Added

- `tests/engine/programs/perf-raw-conditionals.tex` (Bug #1 reproducer + non-CS command matrix)
- `tests/engine/programs/perf-plain-params-active.tex`
- `tests/engine/programs/perf-outer-and-par.tex`
- `tests/engine/programs/perf-align-and-templates.tex`
- `tests/engine/programs/perf-edef-and-delimiters.tex`
- `tests/engine/programs/perf-boundaries-and-tracing.tex`
- `tests/engine/programs/perf-stack-overflow.tex`

### Verification Command and Real Output

```sh
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 \
  env TMPDIR=/home/taylor/.cache/lisptex-tmp JOBS=1 \
  agent-job -- nix develop -c timeout 300 \
  scripts/test/diff.sh --level=1 --timeout=20 --no-cache \
  --subject=/home/taylor/worktrees/lisptex-x-perf/build/lisptex \
  tests/engine/programs/perf-*.tex \
  tests/engine/programs/raw-conditional-tokens.tex
```

```text
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-align-and-templates.tex: clean: exit code 1, terminal, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-boundaries-and-tracing.tex: clean: exit code 1, terminal, main.dvi, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-edef-and-delimiters.tex: clean: exit code 1, terminal, main.dvi, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-outer-and-par.tex: clean: exit code 1, terminal, main.dvi, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-plain-params-active.tex: clean: exit code 1, terminal, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-raw-conditionals.tex: clean: exit code 0, terminal, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/perf-stack-overflow.tex: clean: exit code 1, terminal, main.log agree
/home/taylor/worktrees/lisptex-r-perf/tests/engine/programs/raw-conditional-tokens.tex: clean: exit code 0, terminal, main.log agree
8 files, 0 diverged
```

---

## What Was Not Checked

- **Live `SIGINT` / interactive interrupt delivery:** Audited by C source inspection (`textoken.c`, `inputstack.c`: LuaTeX only calls `check_interrupt()` in `get_next_file` and `end_token_list`, never inside `get_next_tokenlist`, so skipping/moving plain tokens within a single token list does not change interrupt points), not tested with live OS signals.
- **Full LaTeX / `l3build` corpus runs & Level 2/3 PDF diffs:** Not run here (owned by `x-perf`'s gate runs and `m10-lvt`).
- **Performance profiling / memory footprint:** Out of scope for this correctness review.
- **Out-of-range Lua `token.new(chr, cmd)` (`cmd > 156`, or invalid `out_param` index outside a macro):** Invokes undefined behavior / out-of-bounds array indexing in C LuaTeX as well; not tested.
- **Randomized `check-it` engine property suite (`make test SYSTEMS="lisptex-engine"`):** Not run; verification focused on deterministic adversarial differential programs via `diff.sh`.
