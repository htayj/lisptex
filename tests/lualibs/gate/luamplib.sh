#!/usr/bin/env bash
# Compare what luamplib does under texlua and `lisptex --luaonly'. Run inside `nix develop' after
# `make build'. Argument: luamplib.lua, instead of that of TeX Live in the pinned nixpkgs.
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
lisptex="${LISPTEX:-$here/../../../build/lisptex}"
out="$(mktemp -d "${TMPDIR:-/tmp}/luamplib-gate-XXXXXX")"
nixpkgs="github:NixOS/nixpkgs/$(jq -r .nodes.nixpkgs.locked.rev "$here/../../../flake.lock")"
ulimit -v "${GATE_KILOBYTES:-12000000}"
luamplib="${1:-$(nix build --no-link --print-out-paths "$nixpkgs#texlivePackages.luamplib.tex")/tex/luatex/luamplib/luamplib.lua}"

export TEXMF_OUTPUT_DIRECTORY="$out/cache" TEXMFVAR="$out/cache"
TEXINPUTS="$(dirname "$luamplib"):"
export TEXINPUTS
mkdir -p "$out"/{a,b,cache}
cd "$out" || exit 1
timeout 120 texlua "$here/luamplib.lua" "$out/a" "$luamplib" >"$out/a.txt" 2>&1
theirs=$?
timeout 120 "$lisptex" --luaonly "$here/luamplib.lua" "$out/b" "$luamplib" >"$out/b.txt" 2>&1
mine=$?
echo "exit codes: texlua $theirs, lisptex $mine; logs in $out"
grep -E '^(loaded|program)' "$out/a/log"
if ! grep -q '^loaded.true' "$out/a/log"; then
  echo "luamplib did not load"
  exit 1
fi
if [ "$mine" = 0 ] && [ "$theirs" = 0 ] && cmp "$out/a/log" "$out/b/log" && cmp "$out/a.txt" "$out/b.txt"; then
  echo "identical: $(stat -c %s "$out/a/log") bytes"
else
  echo DIFFERENT
  exit 1
fi
