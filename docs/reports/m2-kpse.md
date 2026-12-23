# Report: m2-kpse

## What Exists

- `lisptex-kpse.asd`: ASDF system `lisptex-kpse` (pure Common Lisp on SBCL using `sb-posix`; zero third-party runtime dependencies) and test system `lisptex-kpse/tests` (depends on `lisptex-kpse`, `parachute`, `check-it`).
- `src/kpse/` (package `lisptex.kpse`):
  - `package.lisp`: package definition and 94 exported symbols covering both procedural (`kpse.*` with `*default-kpse*`) and instance-oriented (`kpse-*` / `make-kpse` / `kpse-new`) APIs.
  - `types.lisp`: `+kpathsea-version+` (`"kpathsea version 6.4.1"`), `+default-texmfcnf+` (exact TeX Live `paths.h` `DEFAULT_TEXMFCNF` chain), condition `kpse-error`, `format-info`, `format-state`, `dir-node`, `dir-list-box`, `kpse-instance`, and `*default-kpse*`.
  - `formats.lisp`: all 59 Kpathsea 6.4.1 file formats (`gf`, `pk`, `bitmap font`, `tfm`, `afm`, `base`, `bib`, `bst`, `cnf`, `ls-R`, `fmt`, `map`, `mem`, `mf`, `mfpool`, `mft`, `mp`, `mppool`, `MetaPost support`, `ocp`, `ofm`, `opl`, `otp`, `ovf`, `ovp`, `graphic/figure`, `tex`, `TeX system documentation`, `texpool`, `TeX system sources`, `PostScript header`, `Troff fonts`, `type1 fonts`, `vf`, `dvips config`, `ist`, `truetype fonts`, `type42 fonts`, `web2c files`, `other text files`, `other binary files`, `misc fonts`, `web`, `cweb`, `enc files`, `cmap files`, `subfont definition files`, `opentype fonts`, `pdftex config`, `lig files`, `texmfscripts`, `lua`, `font feature files`, `cid maps`, `mlbib`, `mlbst`, `clua`, `ris`, `bltxml`) with exact variable chains, `suffixes`, `alt_suffixes`, `suffix_search_only` flags, `paths.h` defaults, binary-mode flags, `kpsewhich` abbreviations, and filename-based format guessing (`config.ps`, `pdftex.cfg`, `fmtutil.cnf`, `updmap.cfg`, `mktex.cnf`, `glyphlist.txt`, `texmf.cnf`, etc.).
  - `fs.lisp`: POSIX path & filesystem layer (`sb-posix:stat`, `sb-posix:access`, `sb-posix:opendir`/`readdir`, `st_nlink` leaf-directory caching, `texmf_casefold_search` fallback directory scan, `SELFAUTOLOC` / `SELFAUTODIR` / `SELFAUTOPARENT` / `SELFAUTOGRANDPARENT` symlink-resolved executable discovery, and automatic Nix TeX Live wrapper `TEXMFCNF` discovery when `TEXMFCNF` is unset in non-isolated environments).
  - `cnf.lisp`: `texmf.cnf` parser supporting `#` and `%` comments (at line start or preceded by whitespace), backslash line continuations, embedded NUL Tolerance, optional `.progname` qualifiers (rejecting invalid qualifiers containing `$`, `{`, `}`, `:`, `;`), optional `=`, `;` -> `:` value normalization, first-definition-wins precedence across multi-file `TEXMFCNF` chains, and `--cnf-line` (`kpse-apply-cnf-line`) overrides.
  - `expand.lisp`: 4-tier variable precedence (`ENV(VAR.prog)` > `ENV(VAR_prog)` > `ENV(VAR)` > `cnf(VAR.prog)` > `cnf(VAR)`), cycle-tracked `$VAR` vs `${VAR}` expansion (`$UNDEF` preserved literally, `${UNDEF}` expanded to `""`), `~` / `~user` / `!!~` tilde expansion, right-to-left Cartesian `{a,b}` / `{a:b}` brace expansion with iterative variable re-expansion, `KPSE_DOT` relative-path rewriting, leading/trailing/doubled empty-colon fallback splicing (`expand-default`), and recursive `//` + intermediate `//subdir` filesystem expansion with `dir-list-box` move-to-front caching.
  - `db.lisp`: `ls-R` (`ls-R` / `ls-r`, case-insensitive inode deduplication, hidden `/.` directory filtering) and `aliases` parsers and matchers (`db-match-p` supporting arbitrary `//` and intermediate `//subdir` matching against `TEXMFDBS` prefixes, plus `kpse-db-insert`).
  - `search.lisp`: format path initialization (`init-format`), first-search-before-`texmf.cnf` disk behavior (`%kpse-followup-search-p`), `!!` db-only enforcement, `must-exist` disk fallback, `texmf_casefold_search` fallback, `try_std_extension_first` candidate ordering, `texfonts.map` fontmap aliasing with recursive `include`, DPI-tolerant (`1 + floor(dpi/500)`) `pk`/`gf` glyph lookup (`<font>.<dpi>pk` and `dpi<dpi>/<font>.pk`, `TEXSIZES` fallback resolutions, fallback font), `-subdir` filtering, and `openin_any` / `openout_any` safe-filename validation (`a`, `r`, `p`, plus extended `TEXMFVAR` / `TEXMFSYSVAR` checks).
  - `api.lisp`: complete LuaTeX `kpse` procedural and object-oriented (`kpse.new`) API surface (`find-file`, `lookup`, `lookup-list`, `expand-var`, `expand-braces`, `expand-path`, `var-value`, `var-brace-value`, `show-path`, `readable-file`, `set-program-name`, `reset-program-name`, `init-prog`, `in-name-ok*`, `out-name-ok*`, `default-texmfcnf`, `version`, `record-input-file`, `record-output-file`, `check-permission`, and `find-lua-module` / `find-clua-module` dotted-to-slashed module resolution).
- `tests/kpse/` (package `lisptex.kpse.tests`):
  - `generators.lisp`: structured `check-it` AST generators with shrinking for nested brace trees, acyclic multi-file `texmf.cnf` + environment DAG scenarios, synthetic VFS trees with `ls-R`/`aliases`/unindexed files/hidden directories, and an indexer over the installed 23,678-entry TeX Live `ls-R`.
  - `properties.lisp`: 5 shrinking property suites (`brace-expansion-properties`, `cnf-precedence-and-invariance-properties`, `variable-cycle-termination-properties`, `ls-r-and-disk-equivalence-properties`, `safe-filename-properties`).
  - `oracle.lisp`: 5 differential oracle suites against live `kpsewhich` (Kpathsea 6.4.1) and `luatex --luaonly` (LuaTeX 1.22.0): random `texmf.cnf` + variable/brace expressions (`-expand-var`, `-expand-braces`, `-var-value`, `-var-brace-value`), all 59 formats x 4 program names (`-show-path`, 236 exact path comparisons), 100 random file queries sampled across installed TeX Live format buckets (varying progname, engine, stripped suffix, `-all`, `-must-exist`, `-subdir`), 40 random synthetic multi-tree VFS scenarios (`!!`, `ls-R`, `aliases`, unindexed files, `texmf_casefold_search`), and direct `luatex --luaonly` Lua `kpse.*` parity checks.
  - `unit.lisp`: deterministic ports of upstream `texk/kpathsea/tests/cnf*.test` and `kpsesafe.test`, plus `try_std_extension_first`, `KPSE_DOT`, DPI-tolerant `pk` glyph search, intermediate `//dpi600` `:path` lookup, `texfonts.map` `include` aliasing, `find-lua-module`, procedural `set-program-name` / `reset-program-name`, recorder callbacks, and `check-permission`.
- Cartulary ontology cluster: `kpathsea-6-4` (`http://192.168.7.152:7070/ui/#graph/kpathsea-6-4`) modeling Kpathsea 6.4.1 / LuaTeX `kpse` subsystems, expansion stages, lookup/safety operations, file formats, and invariants (0 frontier stubs, 0 gaps).

## Exported API (`lisptex.kpse`)

- **Constants, Specials & Conditions**: `+kpathsea-version+`, `+default-texmfcnf+`, `*default-kpse*`, `kpse-error`.
- **Instances & Program Lifecycle**: `kpse-instance`, `kpse-instance-p`, `kpse-program-name`, `kpse-invocation-name`, `kpse-invocation-short-name`, `make-kpse`, `kpse-new`, `set-program-name`, `reset-program-name`, `kpse-reset-program-name`, `apply-cnf-line`, `kpse-apply-cnf-line`, `init-prog`, `kpse-init-prog`, `default-texmfcnf`, `version`.
- **Formats**: `format-info`, `format-info-p`, `format-info-id`, `format-info-name`, `format-info-abbreviations`, `format-info-variables`, `format-info-suffixes`, `format-info-alt-suffixes`, `format-info-suffix-search-only-p`, `format-info-default-path`, `format-info-binmode-p`, `format-info-program`, `list-formats`, `find-format-info`, `resolve-format`, `guess-format-from-filename`.
- **Direct Parsers & DB Helpers**: `parse-cnf-line`, `parse-cnf-stream`, `parse-cnf-string`, `parse-cnf-file`, `parse-ls-r-stream`, `parse-ls-r-string`, `parse-ls-r-file`, `parse-aliases-stream`, `parse-aliases-string`, `parse-aliases-file`, `kpse-cnf-get`, `kpse-db-insert`.
- **Expansion & Inspection**: `expand-var`, `kpse-expand-var`, `expand-braces`, `kpse-expand-braces`, `expand-path`, `kpse-expand-path`, `var-value`, `kpse-var-value`, `var-brace-value`, `kpse-var-brace-value`, `show-path`, `kpse-show-path`.
- **File, Glyph & Module Lookup**: `find-file`, `kpse-find-file`, `lookup`, `kpse-lookup`, `lookup-list`, `kpse-lookup-list`, `readable-file`, `kpse-readable-file`, `find-lua-module`, `kpse-find-lua-module`, `find-clua-module`, `kpse-find-clua-module`.
- **Security, Permissions & Recording**: `in-name-ok`, `kpse-in-name-ok`, `in-name-ok-silent`, `kpse-in-name-ok-silent`, `in-name-ok-extended`, `kpse-in-name-ok-extended`, `in-name-ok-silent-extended`, `kpse-in-name-ok-silent-extended`, `out-name-ok`, `kpse-out-name-ok`, `out-name-ok-silent`, `kpse-out-name-ok-silent`, `out-name-ok-extended`, `kpse-out-name-ok-extended`, `out-name-ok-silent-extended`, `kpse-out-name-ok-silent-extended`, `check-permission`, `kpse-check-permission`, `record-input-file`, `kpse-record-input-file`, `record-output-file`, `kpse-record-output-file`.

## Test Command & Real Output

Environment: `nix develop` (repo `flake.nix`: SBCL 2.6.8, Parachute 1.5.0, check-it 0.1.0, Kpathsea 6.4.1 `kpsewhich` and LuaTeX 1.22.0 from `pkgs.texliveSmall`).

Command:
```sh
agent-job -- nix develop -c sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-system :lisptex-kpse :force t)' \
  --eval '(asdf:load-system :lisptex-kpse/tests :force t)' \
  --eval '(asdf:test-system :lisptex-kpse)'
```

Real output (all 9 source files and 5 test files compile with zero compiler warnings and zero compiler notes; all 14 suites / 296 assertions pass):
```text
        ？ LISPTEX.KPSE.TESTS::KPSE-SUITE
  0.020 ✔   LISPTEX.KPSE.TESTS::BRACE-EXPANSION-PROPERTIES
  0.144 ✔   LISPTEX.KPSE.TESTS::CNF-PRECEDENCE-AND-INVARIANCE-PROPERTIES
  0.029 ✔   LISPTEX.KPSE.TESTS::VARIABLE-CYCLE-TERMINATION-PROPERTIES
  0.123 ✔   LISPTEX.KPSE.TESTS::LS-R-AND-DISK-EQUIVALENCE-PROPERTIES
  0.066 ✔   LISPTEX.KPSE.TESTS::SAFE-FILENAME-PROPERTIES
  1.416 ✔   LISPTEX.KPSE.TESTS::ORACLE-RANDOM-VARIABLE-EXPRESSIONS
  7.693 ✔   LISPTEX.KPSE.TESTS::ORACLE-ALL-FORMATS-SHOW-PATH
  4.360 ✔   LISPTEX.KPSE.TESTS::ORACLE-TEXLIVE-SAMPLED-FILES
  1.530 ✔   LISPTEX.KPSE.TESTS::ORACLE-SYNTHETIC-VFS-TREES
  0.113 ✔   LISPTEX.KPSE.TESTS::ORACLE-LUATEX-LUAONLY-PARITY
  0.024 ✔   LISPTEX.KPSE.TESTS::UPSTREAM-CNF-REGRESSIONS
  0.045 ✔   LISPTEX.KPSE.TESTS::UPSTREAM-KPSESAFE-REGRESSIONS
  0.021 ✔   LISPTEX.KPSE.TESTS::EXTENSION-ORDER-KPSE-DOT-AND-GLYPHS
  0.018 ✔   LISPTEX.KPSE.TESTS::PROCEDURAL-API-AND-RESET-PROGNAME
 15.605 ✔ LISPTEX.KPSE.TESTS::KPSE-SUITE

;; Summary:
Passed:   296
Failed:     0
Skipped:    0
```

## Known Gaps

- **External `mktex*` subprocess execution (`mktexpk`, `mktextfm`, `mktextex`, `mktexmf`, `mktexfmt`, `mkocp`, `mkofm`)**: `format-info-program` metadata and `kpse-init-prog` program state are tracked, and `kpse-lookup` accepts `:mktexpk` / `:mktextex` / `:mktexmf` / `:mktextfm` keyword options for API compatibility with `lkpselib.c`, but `lisptex.kpse` intentionally does not spawn external `mktex*` shell scripts on lookup misses (matching LuaTeX's default disabled `mktex*` behavior and keeping lookups pure/side-effect-free).
- **Windows / Cygwin drive-letter and UNC path syntax**: Path separators and absolute-path predicates implement POSIX semantics (`/` directory separator, `:` and `;` path element delimiters outside braces), matching the Linux SBCL target platform.
- **Lua table binding (`luaopen_kpse`)**: Binding `lisptex.kpse` into a `lisptex.lua` state as Lua's `kpse` global library + `kpse.new` userdata metatable belongs to the M2 Lua library integration layer (`lisptex.kpse` exposes 1-to-1 Lisp entry points for every procedural and object method in `lkpselib.c`).
