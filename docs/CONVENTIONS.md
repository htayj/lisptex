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
