# Worker conventions

- Read docs/ROADMAP.md first. The reference is LuaTeX (see docs/ORACLE.md and docs/REFERENCE.md once they exist; LuaTeX source lands in reference/luatex/).
- One module = one ASDF system `lisptex-<mod>` defined in `lisptex-<mod>.asd` at the repo root, sources in `src/<mod>/`, tests in `tests/<mod>/`, test system `lisptex-<mod>/tests` in the same .asd, package `lisptex.<mod>`.
- Touch only the paths your brief says you own. Other workers edit this directory concurrently. Never edit another module; if you need something from it, depend on its documented exports or note the need in your report.
- Tests: parachute as runner, check-it for property-based tests with shrinking. Properties come before the code. Structured generators (trees, not strings) so counterexamples shrink.
- Environment: use `nix develop -c ...` if flake.nix exists and works; otherwise an ad hoc `nix shell` with sbcl and the needed sbclPackages. Record what you used.
- Run builds and tests via `agent-job -- COMMAND` (compound: `agent-job -- bash -c '...'`).
- Strict typing discipline: declare types on hot paths, no silent fixnum overflow where TeX semantics define overflow behaviour.
- No comments unless the code is structurally unusual and unclear.
- Do not git commit, push, or start other agents. Stay inside the repo.
- Finish by writing docs/reports/<name>.md (what exists, exported API, test command and its real output, known gaps) and `hc send <lead> "<one line + report path>"`.
- If you are ever told to commit: no `Co-Authored-By` trailer or any other AI attribution in commit messages.

## Worktree workers (wave 2 onward)

- If your working directory is a git worktree under /home/taylor/worktrees/, the "do not commit" rule is replaced: commit your work on your own branch in small logical commits as you go, plain messages, no AI attribution. Never merge, rebase onto, push, or touch other branches or the main checkout; the lead merges.
- LuaTeX study source is not in your worktree; read it at /home/taylor/projects/lisptex/reference/luatex/.
- Test entry points: `agent-job -- nix develop -c make test SYSTEMS="lisptex-<mod>"`, differential harness API in docs/reports/m0-harness.md. Reports of finished modules in docs/reports/ document the APIs you may depend on.
- A guard on this machine stops and asks a human whenever a shell command contains `rm` it cannot verify (loops, subshells, `bash -c`, variables). Nobody answers those prompts. Never use `rm` in compound commands: write scratch output to fresh `mktemp -d` directories, overwrite files with `>`, or use `mv`.
- The agent-job memory budget is shared by all workers. Run every oracle or reference subprocess with a wall-clock timeout and a memory cap (`timeout 60`, `ulimit -v`), and keep test concurrency low (`JOBS=1` or `2`). Reference C code can loop forever on some inputs (see docs/reports/m7-lualibs.md).
- The host is short of memory. Every build, test or reference run must take the single machine-wide slot first: `flock -w 14400 /home/taylor/worktrees/.lisptex-slot.0 agent-job -- nix develop -c ...`. Use small trial budgets while iterating and `sbcl --dynamic-space-size 1500` unless a run needs more. Never run two of your own jobs at once, use `JOBS=1`, and if a job is killed for memory, wait and retry rather than raising limits.
- /tmp is a small RAM-backed tmpfs and fills up. Run every job with `TMPDIR=/home/taylor/.cache/lisptex-tmp` set before `nix develop` (it creates its own scratch under $TMPDIR), and make test code honour TMPDIR instead of hard-coding /tmp.

## Differential tests and the corpus

- `scripts/test/diff.sh --level=N [--format=NAME] FILE.tex` compares lisptex with the reference: 1 text outputs, 2 also shipped-out node lists, 3 text outputs plus the PDF and DVI files. `--self` compares the reference with itself. `--help` lists the rest.
- Level 3 gives each PDF or DVI file a verdict: `identical`, `same-structure`, `same-pixels` or `different`. The first two pass; `--accept=` changes that. The definitions are in docs/reports/m10-level3.md.
- `scripts/test/corpus.sh [--tag=TAG]... [--level=N] [NAME]...` runs the documents of `harness/corpus`, with reruns until the auxiliary files are stable, and writes `build/corpus-summary.json`. Name a tag or a document while iterating; the whole corpus takes about a minute without the `lvt` part.
- Runs of the reference are cached in `~/.cache/lisptex-ref` (`LISPTEX_REF_CACHE`, `LISPTEX_REF_CACHE_MIB`). Use `--refresh` or `--no-cache` if a cached run is in doubt. The cache does not see changes to files that a document reads from outside its own inputs.
- A new corpus document gets a line in `harness/corpus/manifest.lisp`. It must bring its inputs along, must not depend on the clock, `\randomseed`, the order of Lua's `pairs` or the run directory, and `corpus.sh --self NAME` must call it `identical`. If a package draws random numbers, give the document a `:seed`.
- `scripts/test/import-lvt.sh` adds the l3build tests of LaTeX and L3 to the corpus under the tag `lvt`.

## Linting

- `make lint` (or `scripts/test/lint.sh [PATH]...`) runs Mallet 0.10.1 from the dev shell with `.mallet.lisp` and fails on any warning or version mismatch.
- Keep `.mallet.lisp` clean without adding blanket suppressions; narrow `handler-case` conditions rather than using `ignore-errors`, and use `let` instead of `let*` when bindings do not depend on earlier ones.
- `unused-imported-symbols` and `unused-local-nicknames` are disabled in `.mallet.lisp` because Mallet checks one file at a time and misses uses in sibling files of multi-file packages. Check package-wide usage before removing imports or nicknames.
