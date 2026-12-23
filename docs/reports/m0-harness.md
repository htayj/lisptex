# m0-harness report

M0 gate: **met**. The reference `luatex` agrees with itself at levels 1 and 2, and the stub `lisptex` gives a red diff.

## What exists

| Path | Contents |
| --- | --- |
| `lisptex.asd`, `src/main/`, `tests/main/` | Umbrella system, stub engine and CLI (`lisptex.main`) |
| `harness/` | `lisptex-harness` system, `nodedump.lua`, samples, tests |
| `scripts/test/` | `build.sh`, `run-all.sh`, `diff.sh`, `gate.sh` |
| `Makefile` | `build`, `test`, `gate`, `diff` |

`lisptex` does not depend on the module systems yet, so an unfinished module cannot break the stub. Whoever wires in the first module adds the dependency.

## Commands

`make` exists only inside the nix shell.

```
agent-job -- nix develop -c make test                          # every lisptex*/tests system
agent-job -- nix develop -c make test SYSTEMS="lisptex-arith"  # selected systems
agent-job -- nix develop -c make gate                          # M0 gate
agent-job -- nix develop -c make build                         # build/lisptex
agent-job -- nix develop -c scripts/test/diff.sh [--level=2] [--self] [--keep] FILE.tex
```

`run-all.sh` finds `lisptex*.asd` at the root and in `harness/`. Each system runs in its own SBCL process, `JOBS` at a time (default 4), so one broken module does not hide the others. A system fails if it errors, times out (`TEST_TIMEOUT`, default 900 s), has any failing parachute report, or runs no parachute tests at all. A system with no `/tests` is listed as `NO TESTS`.

`diff.sh` exits 0 when clean, 1 on divergence, 2 on usage or setup errors. A missing engine is exit 2, never a red diff.

## Lisp API (`lisptex.harness`)

Depend on `lisptex-harness`. It is in `harness/`, so add that directory to `asdf:*central-registry*` when not using `run-all.sh`. The exports do not clash with parachute.

```lisp
(lisptex.harness:parity-p source &key level format stdin inputs arguments interaction timeout)
(lisptex.harness:check-parity (check-it:generator (list (integer 0 9))) #'render
                              :trials 100 :level 1)   ; prints the shrunk source and its diff
(lisptex.harness:compare source ...)                  ; -> comparison; clean-p, report-comparison
(lisptex.harness:run-engine (reference-engine) source ...) ; one engine: run-files, run-terminal
```

`source` is a string, a list of lines or a pathname. The subject is `$LISPTEX` or `build/lisptex`; the reference is `$LISPTEX_REFERENCE` or `luatex`. `:format` is `:ini` by default, `nil` lets the engine choose (as for `lualatex`).

## What is compared

- Exit status, terminal, log and every file written. `.dvi`, `.pdf`, `.fmt` and `.gz` are compared by presence only.
- Timeouts and signals always count as divergences, even if both engines do the same.
- Pinned, not masked: the clock, through `SOURCE_DATE_EPOCH=1000000000`, `FORCE_SOURCE_DATE=1`, `TZ=UTC`. **lisptex must honour these** for `\year`, `\time` and so on.
- Masked: banner line, run directory (even when wrapped at column 79), Lua addresses, memory and PDF statistics, PDF byte count.
- Not masked: the ` restricted system commands enabled.` line, texmf paths and DVI byte counts. lisptex has to reproduce them.

## nodedump.lua

`\directlua{dofile("nodedump.lua")}` replaces the `\shipout` primitive (also LaTeX's saved copy) with a Lua function that reads the box, writes it to `\jobname.nodes` and ships it. `--level=2` loads it in both engines. Output is one line per node: `type:subtype field=value ...`, dimensions in integer sp, glue with its effective width in the parent, attributes, and nested lists indented under `.field`. The DVI file is byte-identical with and without the dumper on `pages.tex`.

lisptex needs `token.scan_list`, `token.set_lua`, `token.create`, `tex.setbox`, `tex.shipout`, `node.fields` and `node.effective_glue` before level 2 can run.

## Known gaps

- `\write` nodes are dumped without their text, because reading that field in LuaTeX expands the tokens and runs any `\directlua` in them. The written files are compared instead.
- Control sequences in dumped token lists (`\mark`) print as `cs` without a name; the raw values are engine-internal pointers.
- A document that saves `\shipout` under another name before the dumper loads (a custom format) bypasses the dump. LaTeX is handled and tested.
- `luatex`'s `--output-format`, `--fmt` and `--halt-on-error` are parsed by the stub but have no effect.

## Environment

`nix develop` from the repo flake: LuaTeX 1.22.0 (TeX Live 2025), SBCL 2.6.8, parachute, check-it.

## Results

`make test SYSTEMS="lisptex lisptex-harness"` (22 and 99 checks, 0 failed):

```
=== summary ===
PASS      lisptex                     1s
PASS      lisptex-harness             8s
```

`make gate`:

```
--- luatex against itself, level 1
harness/samples/macros.tex: clean: exit code 1, terminal, main.log, side.out agree
harness/samples/volatile.tex: clean: exit code 0, terminal, main.log agree
harness/samples/pages.tex: clean: exit code 0, terminal, main.aux, main.dvi, main.log agree
3 files, 0 diverged
ok: exit 0
--- luatex against itself, level 2
harness/samples/macros.tex: clean: exit code 1, terminal, main.log, side.out agree
harness/samples/volatile.tex: clean: exit code 0, terminal, main.log agree
harness/samples/pages.tex: clean: exit code 0, terminal, main.aux, main.dvi, main.log, main.nodes agree
3 files, 0 diverged
ok: exit 0
--- stub lisptex against luatex
harness/samples/macros.tex: DIVERGED: terminal, main.log, side.out
--- luatex
+++ build/lisptex
== terminal
@@ -1,13 +1,3 @@
 <BANNER> (INITEX)
- restricted system commands enabled.
-(./main.tex ba 42 2001/9/9
-> 42.
-l.9 \showthe\count1
-                   
-! Undefined control sequence.
-l.10 \undefinedmacro
-                    
-)
-(see the transcript file for additional information)
-No pages of output.
+! lisptex: the engine is not implemented yet.
 Transcript written on main.log.
== main.log
@@ -1,22 +1,3 @@
 <BANNER> (INITEX)
- restricted system commands enabled.
 **main.tex
-(./main.tex ba 42 2001/9/9
-\openout3 = side.out
-
-> 42.
-l.9 \showthe\count1
-                   
-
-! Undefined control sequence.
-l.10 \undefinedmacro
-                    
-The control sequence at the end of the top line
-of your error message was never \def'ed. If you have
-misspelled it (e.g., `\hobx'), type `I' and the correct
-spelling (e.g., `I\hbox'). Otherwise just continue,
-and I'll forget about whatever was undefined.
-
-)
-No pages of output.
-
+! lisptex: the engine is not implemented yet.
== side.out: written only by the reference
1 file, 1 diverged
ok: exit 1
```

`make test` over the whole repo, while other workers were still editing. The three failures are outside this module:

```
=== summary ===
PASS      lisptex-harness             8s
PASS      lisptex-arith               2s
PASS      lisptex                     0s
PASS      lisptex-dvi                 2s
FAIL      lisptex-eqtb                1s
PASS      lisptex-fonts               2s
FAIL      lisptex-lua                 0s
PASS      lisptex-pdfobj              2s
FAIL      lisptex-tokens              1s
make: *** [Makefile:13: test] Error 1

=== lisptex-eqtb (exit 1) ===
SYMBOL-PACKAGE-LOCKED-ERROR: Lock on package COMMON-LISP violated when
                             defining COPY-TREE as a copier for TREE structure
                             while in package LISPTEX.EQTB.
See also:
=== lisptex-lua (exit 1) ===
LOAD-FOREIGN-LIBRARY-ERROR: Unable to load foreign library (LIB-416).
  Error opening shared object "/nix/store/9h9kmwgh29ybpmkrdxqggf6gk7ffybk4-lua-5.3.6/lib":
  /nix/store/9h9kmwgh29ybpmkrdxqggf6gk7ffybk4-lua-5.3.6/lib: cannot read file data: Is a directory.
=== lisptex-tokens (exit 1) ===
=== lisptex-tokens (exit 1) ===
SIMPLE-FILE-ERROR: Failed to find the TRUENAME of /home/taylor/projects/lisptex/tests/tokens/support.lisp:

                     No such file or directory
=== summary ===
```
