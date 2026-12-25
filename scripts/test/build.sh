#!/usr/bin/env bash
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
target="${1:-$root/build/lisptex}"
if [ "$#" -eq 0 ]; then
  mkdir -p "$root/build"
  echo '*' >"$root/build/.gitignore"
fi
partial="$(mktemp "$target.XXXXXX")"
trap 'rm -f "$partial"' EXIT
sbcl --noinform --non-interactive --no-userinit --load "$root/scripts/test/build.lisp" "$partial" </dev/null >&2
cp --sparse=always "$partial" "$partial.sparse"
chmod 755 "$partial.sparse"
mv "$partial.sparse" "$target"
echo "$target"
