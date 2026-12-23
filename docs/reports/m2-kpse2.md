# m2-kpse2: kpse and hyphenation parity gaps

Closes the five items under "Gaps / In other modules" of m2-lualink.md against LuaTeX 1.22.0.

## What changed

- **Program name (a).** kpathsea's putenv is the process environment, so `SELFAUTO*`, `progname` and `MAKETEX_*` are now written with `setenv`. Instances that are not yet initialised see the latest program name. Instances created with `:isolated-env-p`, and names present in the caller's `:env`, stay private.
- **show_path after a rename (b).** Returns nil until a search rebuilds the path.
- **First path search (c).** A search is cut off after a missed element when texmf.cnf has not been read by the time of the casefold check: that lookup of `texmf_casefold_search` loads the cnf files and clobbers kpathsea's single path-element iterator. It is not tied to "first search": a second search after a hit on element 1 is cut off too, and `all` and `mustexist` do not prevent it. A `$VAR` in the path reads the cnf early, so nothing is cut off. `find_file` with format `cnf` on a fresh instance is affected. `lookup` without a format now also initialises formats while guessing one, as lkpselib's `find_format` does.
- **Malformed exceptions (d).** `clean_hyphenation` and `do_exception` are followed as written: `{a}{b}c}` and `{a}x}c}` are accepted, and the application step no longer signals "broken pattern" errors. The over-long exception limit counts UTF-8 bytes, and parsing resumes inside the token as LuaTeX does.
- **Serialization order (e).** `lang.patterns()` is emitted in LuaTeX's order: hash bucket ascending, newest entry first within a bucket, a re-inserted key keeping its place.

The example in m2-lualink.md, `{a}{b}é{a}{b}`, is **rejected** by LuaTeX (the trailing `{b}` is incomplete), and by lisptex.

## Exported API

`lisptex-hyph` now also exports `hnj-match-levels`, `sequence-to-codepoint-vector`, `tex-language-patterns` and `tex-language-exceptions`. `src/shape/hyphenation.lisp` still reaches them with `::`; that file belongs to another module.

No other API changes.

## Tests

Oracle tests added: `progname-is-process-wide`, `show-path-after-rename`, `first-path-search` (tests/luakpse/kpse.lisp), `lang-over-long-exception` (tests/luakpse/lang.lisp), `exceptions-parse-and-apply-like-luatex` and `patterns-serialize-in-luatex-order` (tests/hyph/oracle.lisp). The luakpse generator restrictions for these gaps are removed.

Two existing kpse tests expected the old behaviour and were updated: `procedural-api-and-reset-progname` (show_path after a rename) and `oracle-luatex-luaonly-parity` (the order in which the second instance is created). Temporary files follow TMPDIR, and the hyph oracle subprocess now has `timeout 60` and `ulimit -v`.

Command, one system at a time:

```
flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 env TMPDIR=/home/taylor/.cache/lisptex-tmp agent-job -- nix develop -c \
  timeout 900 sbcl --dynamic-space-size 1500 --noinform --non-interactive --no-userinit --load scripts/test/run-system.lisp <system>
```

Output, after merging master (80fa308):

```
lisptex-kpse     Passed: 297  Failed: 0  Skipped: 0
lisptex-hyph     Passed:  86  Failed: 0  Skipped: 0
lisptex-luakpse  Passed:  34  Failed: 0  Skipped: 0
lisptex-shape    Passed: 119  Failed: 0  Skipped: 0
lisptex-lua      Passed: 158  Failed: 0  Skipped: 0
lisptex-lualibs  Passed:  68  Failed: 0  Skipped: 0
```

## Known gaps and differences

- `lang.hyphenation()` order is **not** deterministic in LuaTeX: it is Lua table iteration with a per-run seed, and three runs gave three orders. lisptex returns insertion order; tests compare sorted.
- LuaTeX prints "broken pattern N" when applying some malformed exceptions. The node result matches, but lisptex reports nothing.
- When the over-long limit falls inside a multibyte character, lisptex resumes after that character; LuaTeX resumes inside it.
- A malformed exception with an unterminated replacement group can give a replace count past the end of the word. lisptex clamps it to the word; by the source, LuaTeX could consume following nodes. No test covers this.
- kpse instances that are not isolated now change the Lisp process environment, and subprocesses inherit it. Tests that compare against a reference save and restore it.

## Reference behaviour deliberately not reproduced

- `kpse.lookup` with `subdir`: lkpselib frees the strings before kpathsea uses them.
- Negative DPI values.
- `lang.new()` crashes texlua, so `lang` is compared using `luatex --ini`.
- `kpse.set_program_name` / `kpse.new` with an executable not on PATH exits the process.
