#!/usr/bin/env bash
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
want_version="0.10.1"

if ! command -v mallet >/dev/null 2>&1; then
  echo "mallet is not on PATH" >&2
  exit 1
fi

if [ ! -w "${HOME:-/nonexistent}" ] && [ -n "${TMPDIR:-}" ]; then
  export HOME="$TMPDIR"
fi

version="$(mallet --version)"
if ! printf '%s\n' "$version" | grep -Eq "(^|[^0-9.])${want_version//./\\.}([^0-9.]|$)"; then
  echo "expected mallet $want_version, got: $version" >&2
  exit 1
fi

cd "$root"
if [ "$#" -gt 0 ]; then
  targets=("$@")
else
  targets=(src tests harness scripts lisptex*.asd)
fi

exec mallet --config "$root/.mallet.lisp" --format line --fail-on warning --no-color "${targets[@]}"
