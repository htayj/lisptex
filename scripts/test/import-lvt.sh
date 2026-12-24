#!/usr/bin/env bash
# import-lvt.sh [DIRECTORY]: make the .lvt tests under DIRECTORY/*/ part of the corpus, tag lvt.
# Without DIRECTORY, take those of the flake package lvt-tests.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
manifest="${LISPTEX_LVT_MANIFEST:-$HOME/.cache/lisptex-lvt/manifest.lisp}"
if [ "$#" -gt 0 ]; then
  source="$(cd "$1" && pwd)"
  mkdir -p "$(dirname "$manifest")"
else
  mkdir -p "$(dirname "$manifest")"
  source="$(nix build "path:$root#lvt-tests" --out-link "$(dirname "$manifest")/tests" --print-out-paths)"
fi
texlua "$root/scripts/test/import-lvt.lua" "$manifest" "$source"
