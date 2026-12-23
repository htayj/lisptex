#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
DEST="${REPO_ROOT}/reference/luatex"
NIXPKGS_REV="3ec636362e1816bc2f0888fa0fa2c69f1bc9e504"
SUBDIR="texlive-source-svn74917/texk/web2c/luatexdir"

echo "Fetching pinned LuaTeX C source (nixpkgs ${NIXPKGS_REV}, texlive-source svn74917)..."
TARBALL="$(nix build --no-link --print-out-paths "github:NixOS/nixpkgs/${NIXPKGS_REV}#texlive.bin.luatex.src")"
echo "Tarball: ${TARBALL}"

TMPD="$(mktemp -d)"
trap 'rm -rf "$TMPD"' EXIT

tar -xzf "${TARBALL}" -C "${TMPD}" "${SUBDIR}"

rm -rf "${DEST}"
mkdir -p "$(dirname "${DEST}")"
mv "${TMPD}/${SUBDIR}" "${DEST}"

echo "Extracted LuaTeX source to ${DEST}"
grep -E 'luatex_version|luatex_revision|luatex_svn_revision' "${DEST}/luatex.h" "${DEST}/luatex_svnversion.h" 2>/dev/null || true
