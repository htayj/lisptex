#!/usr/bin/env bash
set -uo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
samples="$here/../../harness/samples"
documents=("$samples"/{macros,volatile,pages}.tex)
failed=0

expect() {
  local label="$1" wanted="$2"
  shift 2
  echo "--- $label"
  "$@"
  local code=$?
  if [ "$code" -eq "$wanted" ]; then
    echo "ok: exit $code"
  else
    echo "GATE FAILED: exit $code, wanted $wanted"
    failed=1
  fi
}

"$here/build.sh" >/dev/null 2>&1 || { echo "cannot build lisptex" >&2; exit 2; }
expect "luatex against itself, level 1" 0 "$here/diff.sh" --self --level=1 "${documents[@]}"
expect "luatex against itself, level 2" 0 "$here/diff.sh" --self --level=2 "${documents[@]}"
expect "luatex against itself, level 3, PDF" 0 "$here/diff.sh" --self --level=3 --pdf --no-cache "$samples/level3.tex"
expect "luahbtex against luatex, level 3, PDF" 1 "$here/diff.sh" --level=3 --pdf --subject=luahbtex "$samples/level3.tex"
expect "stub engine against luatex" 1 env LISPTEX="$here/../../harness/tests/stub-engine.sh" "$here/diff.sh" "${documents[@]:0:1}"
expect "lisptex against luatex on the macro sample" 0 "$here/diff.sh" "${documents[@]:0:1}"
exit "$failed"
