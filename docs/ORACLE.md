# Parity Oracle & Development Environment

This document pins the exact TeX Live / LuaTeX parity oracle and Common Lisp toolchain provided by `flake.nix`. All differential tests compare `lisptex` against this fixed target.

## Nixpkgs Pin

- **Input**: `github:NixOS/nixpkgs/3ec636362e1816bc2f0888fa0fa2c69f1bc9e504`
- **Lock file**: `flake.lock`
- **NAR hash**: `sha256-rZLrzrC6i+jnTAlvPZHogKDulY7WWDEv9hJeHieO7Zw=`

## Pinned TeX Live Oracle

Provided by `pkgs.texliveSmall` (`texlive-2025-r78234-final-env`).

| Component | Exact Version / Identifier |
| --- | --- |
| TeX Live distribution | TeX Live 2025 (`2025-r78234-final-env`) |
| `luatex` | `LuaTeX, Version 1.22.0 (TeX Live 2025/nixos.org)` |
| `lualatex` (`luahbtex`) | `LuaHBTeX, Version 1.22.0 (TeX Live 2025/nixos.org)` |
| LuaTeX development id | `7673` (`status.luatex_version = 122`, `status.luatex_revision = "0"`) |
| `kpathsea` (`kpsewhich`) | `6.4.1` |
| `LaTeX2e` format | `<2025-11-01>` |
| `L3 programming layer` | `<2026-01-19>` |
| `luaotfload` | `v3.29/2024-12-03` (rev `48139bd3b29cd45baf567b5f35b98ad2b9d7bccb`) |
| Oracle Lua interpreter | `Lua 5.3.6` |
| Oracle `mplib` | `2.11` |
| Oracle `zlib` | `1.3.2` |
| Oracle `libpng` | `1.6.59` |
| Oracle `libharfbuzz` (`luahbtex`) | `14.5.1` |

### Matching LuaTeX C Source

The `luatex` / `luahbtex` binaries in this TeX Live build are built from:

- **Repository / tag**: `https://github.com/TeX-Live/texlive-source/archive/refs/tags/svn74917.tar.gz`
- **Derivation**: `texlive-bin-big-2025`
- **Archive SRI hash**: `sha256-QgUN5LOFeD6Jt0ENF6Uwi516D8PH+TXZ+MCO8bCTHqE=`

Use `scripts/env/fetch-luatex-source.sh` to populate the gitignored `reference/luatex/` directory from this exact source.

## Development Shell Toolchain

| Package | Version | Purpose |
| --- | --- | --- |
| `sbcl` | `2.6.8` | Common Lisp runtime |
| `sbclPackages.alexandria` | `1.0.1` (`20241012-git`) | Utility library |
| `sbclPackages.cffi` | `20260101-git` | Foreign function interface (Lua 5.3, zlib, C libs) |
| `sbclPackages.parachute` | `1.5.0` (`20260101-git`) | Test runner |
| `sbclPackages.check-it` | `0.1.0` (`20150709-git`) | Property-based testing with shrinking |
| `lua5_3` | `5.3.6` | Lua 5.3 headers (`lua.h`, `lauxlib.h`, `lualib.h`) & `liblua.so.5.3` |
| `zlib` / `zlib.dev` | `1.3.2` | `zlib.h` & `libz.so.1` |
| `qpdf` | `12.4.2` | PDF structural validation (`qpdf --check`) and inspection |
| `poppler-utils` | `26.10.0` | PDF rasterizer (`pdftoppm`, `pdftocairo`) and PDF inspection tools |
| `pkg-config` | nixpkgs pin | C library flag discovery (`pkg-config lua zlib`) |

## Shell Environment Variables

Entering `nix develop` exports:

- `CL_SOURCE_REGISTRY`: prepends `$PWD` (non-recursive) so ASDF finds root `lisptex-*.asd` systems alongside the Nix-wrapped SBCL libraries without scanning `reference/luatex/`.
- `LD_LIBRARY_PATH`: includes `lua5_3/lib` and `zlib/lib` so `(cffi:load-foreign-library "liblua.so.5.3")` and `(cffi:load-foreign-library "libz.so.1")` work out of the box.
- `C_INCLUDE_PATH` and `PKG_CONFIG_PATH`: include Lua 5.3 and zlib headers and `.pc` files.
- `LISPTEX_TEXLIVE_ROOT`, `LISPTEX_LUA_INCLUDE`, `LISPTEX_LUA_LIB`, `LISPTEX_ZLIB_INCLUDE`, `LISPTEX_ZLIB_LIB`: explicit Nix store paths for build scripts or CFFI grovelers.

## Verification

Run the environment verification script under `agent-job`:

```sh
agent-job -- nix develop -c bash scripts/env/verify.sh
```

This checks `luatex`, `lualatex`, `kpsewhich`, `luaotfload.lua`, Lua 5.3 and zlib headers/`pkg-config`, `qpdf`, `pdftoppm`, SBCL ASDF loading of `:alexandria`, `:cffi`, `:parachute`, `:check-it`, CFFI foreign calls into `liblua.so.5.3` and `libz.so.1`, and an end-to-end `lualatex` -> `qpdf --check` -> `pdftoppm` smoke test.
