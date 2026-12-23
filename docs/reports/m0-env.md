# Report: m0-env

## What Exists

- `flake.nix` & `flake.lock`: Flake dev shell pinning `nixpkgs` to `github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504` (`narHash = sha256-rZLrzrC6i+jnTAlvPZHogKDulY7WWDEv9hJeHieO7Zw=`). Provides:
  - Pinned TeX Live oracle: `pkgs.texliveSmall` (`texlive-2025-r78234-final-env`) supplying `luatex` 1.22.0 (dev id 7673), `lualatex` (`luahbtex` 1.22.0, dev id 7673), `kpsewhich` (kpathsea 6.4.1), `luaotfload` v3.29 (`2024-12-03`), `LaTeX2e <2025-11-01>`, `L3 <2026-01-19>`, `fontspec`, `amsmath`, `hyperref`, `tabularx`, and Latin Modern.
  - `sbcl` 2.6.8 wrapped with ASDF-loadable `alexandria` (1.0.1), `cffi` (`20260101-git`), `parachute` (1.5.0), and `check-it` (0.1.0, `20150709-git`).
  - `lua5_3` (5.3.6, headers + `liblua.so.5.3` + `pkg-config`), matching LuaTeX's embedded Lua 5.3.6.
  - `zlib` & `zlib.dev` (1.3.2, `zlib.h` + `libz.so.1` + `pkg-config`), matching LuaTeX's linked zlib 1.3.2.
  - `pkg-config`, `qpdf` (12.4.2), and `poppler-utils` (26.10.0, supplying `pdftoppm` and `pdftocairo` as PDF rasterizers).
- `.envrc`: `use flake`.
- `.gitignore`: ignores `/reference/luatex/`, `/.direnv/`, `/result*`, Common Lisp `.fasl` outputs, and editor/OS artifacts.
- `scripts/env/verify.sh`: end-to-end dev-shell verification script.
- `scripts/env/fetch-luatex-source.sh`: reproducible fetcher extracting `texk/web2c/luatexdir/` from the pinned `texlive-source` `svn74917` tarball (`sha256-QgUN5LOFeD6Jt0ENF6Uwi516D8PH+TXZ+MCO8bCTHqE=`) into `reference/luatex/`.
- `reference/luatex/`: populated (gitignored) LuaTeX 1.22.0 (`luatex_svn_revision 7673`) C source tree.
- `docs/ORACLE.md`: exact recorded versions of the pinned nixpkgs input, TeX Live / LuaTeX oracle, matching C source tarball, and dev-shell toolchain.
- `docs/REFERENCE.md`: milestone-by-milestone mapping of M1–M5 (plus quick pointers for M6–M9) to files and entry points in `reference/luatex/`.

## Exported Environment / Scripts

- `nix develop` exports:
  - `CL_SOURCE_REGISTRY` (prepends `$PWD` non-recursively so root `lisptex-*.asd` systems load without scanning `reference/luatex/` and without triggering ASDF's duplicate inherited-config error)
  - `LD_LIBRARY_PATH` (`lua5_3/lib` and `zlib/lib` for CFFI)
  - `C_INCLUDE_PATH` and `PKG_CONFIG_PATH` (`lua5_3` and `zlib.dev`)
  - `LISPTEX_TEXLIVE_ROOT`, `LISPTEX_LUA_INCLUDE`, `LISPTEX_LUA_LIB`, `LISPTEX_ZLIB_INCLUDE`, `LISPTEX_ZLIB_LIB`
- Scripts:
  - `scripts/env/verify.sh`
  - `scripts/env/fetch-luatex-source.sh`

## Test Commands & Real Output

### 1. Environment & Oracle Verification

Command:
```sh
agent-job -- nix develop -c bash scripts/env/verify.sh
```

Output:
```text
=== TeX Live oracle ===
This is LuaTeX, Version 1.22.0 (TeX Live 2025/nixos.org)
Development id: 7673

This is LuaHBTeX, Version 1.22.0 (TeX Live 2025/nixos.org)
Development id: 7673

kpathsea version 6.4.1
luaotfload.lua: /nix/store/mk7ph6hzpkyrh7pxqcwhkz8lfj2d40ry-texlive-2025-r78234-final-env-texmfdist/tex/luatex/luaotfload/luaotfload.lua
=== Lua 5.3 & zlib ===
Lua 5.3.6  Copyright (C) 1994-2020 Lua.org, PUC-Rio
5.3.6
-L/nix/store/9h9kmwgh29ybpmkrdxqggf6gk7ffybk4-lua-5.3.6/lib -llua
1.3.2
-L/nix/store/hka7hr5qp0n92dmfv6gdigcabx9dai9r-zlib-1.3.2-static/lib -L/nix/store/ji36842higmp6b06hbbpmzbd59g1c07c-zlib-1.3.2/lib -lz
=== PDF tools ===
qpdf version 12.4.2
pdftoppm version 26.10.0
=== SBCL & ASDF libraries ===
SBCL 2.6.8
LOADED ALEXANDRIA (1.0.1)
LOADED CFFI (unversioned)
LOADED PARACHUTE (1.5.0)
LOADED CHECK-IT (0.1.0)
CFFI libz zlibVersion: 1.3.2
CFFI liblua lua_version: 503.0d0
=== End-to-end oracle smoke (lualatex -> qpdf --check -> pdftoppm) ===
Smoke PDF validated with qpdf and rasterized to /tmp/nix-shell.FI1F7X/tmp.L4sPgUm204/page-1.png (4072 bytes).
ALL CHECKS PASSED.
```

### 2. LuaTeX Source Fetch & Version Match

Command:
```sh
agent-job -- bash scripts/env/fetch-luatex-source.sh
```

Output:
```text
Fetching pinned LuaTeX C source (nixpkgs 3ec636362e1816bc2f0888fa0fa2c69f1bc9e504, texlive-source svn74917)...
Tarball: /nix/store/sllprldicqvmcl2s2xn6bpy72invrpvq-svn74917.tar.gz
Extracted LuaTeX source to /home/taylor/projects/lisptex/reference/luatex
/home/taylor/projects/lisptex/reference/luatex/luatex_svnversion.h:#ifndef luatex_svn_revision_h
/home/taylor/projects/lisptex/reference/luatex/luatex_svnversion.h:#define luatex_svn_revision_h
/home/taylor/projects/lisptex/reference/luatex/luatex_svnversion.h:#define luatex_svn_revision 7673
```

## Known Gaps

- `texliveSmall` covers M0–M6 (`luatex`, `lualatex`, `kpsewhich`, `luaotfload`, `fontspec`, `amsmath`, `hyperref`, `tabularx`, Latin Modern). When M8 (OpenType font matrix: CJK, Arabic, color emoji) or M10 (`tikz`, `beamer`) begins, `flake.nix` will need those extra TeX Live packages/fonts added (e.g. via `texlive.combine` or `texliveMedium`/`texliveFull`) and `harfbuzz` headers/libs added to `packages` and `cLibPath`.
- `sbclPackages.check-it` emits two harmless ASDF deprecation/secondary-system style warnings on load from upstream `check-it.asd` (`20150709-git`); loading succeeds cleanly.
- `reference/luatex/` extracts `texk/web2c/luatexdir/` (53k LOC `tex/`, 34.5k LOC `lua/`, 22.3k LOC `font/`, etc.). If later milestones need the upstream `texk/kpathsea/` or `texk/web2c/mplibdir/` C sources, `scripts/env/fetch-luatex-source.sh` can easily extract those subtrees from the same already-pinned `svn74917.tar.gz` tarball.
