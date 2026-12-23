#!/usr/bin/env bash
set -uo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
jobs="${JOBS:-4}"
limit="${TEST_TIMEOUT:-900}"
logs="$(mktemp -d)"
trap 'rm -rf "$logs"' EXIT
kept=""
keep_in="${TMPDIR:-/tmp}"
keep_in="${keep_in%/}"
case "$keep_in" in
  */nix-shell.*) keep_in="${keep_in%/nix-shell.*}" ;;
esac

if [ "$#" -gt 0 ]; then
  systems=("$@")
else
  mapfile -t systems < <(cd "$root" && ls lisptex*.asd harness/lisptex*.asd 2>/dev/null \
    | sed 's|.*/||; s|\.asd$||')
fi
if [ "${#systems[@]}" -eq 0 ]; then
  echo "no lisptex systems found in $root" >&2
  exit 1
fi

run_one() {
  local start=$SECONDS
  timeout --kill-after=10 "$3" sbcl --noinform --non-interactive --no-userinit \
    --load "$1/scripts/test/run-system.lisp" "$4" >"$2/$4.log" 2>&1 </dev/null
  echo "$? $((SECONDS - start))" >"$2/$4.status"
}
export -f run_one

printf '%s\0' "${systems[@]}" \
  | xargs -0 -P "$jobs" -I{} bash -c 'run_one "$@"' _ "$root" "$logs" "$limit" {}

failed=0
summary=""
for system in "${systems[@]}"; do
  read -r code seconds <"$logs/$system.status" || { code=missing; seconds=0; }
  case "$code" in
    0) verdict=PASS ;;
    2) verdict="NO TESTS" ;;
    124 | 137) verdict="TIMEOUT"; failed=1 ;;
    *) verdict=FAIL; failed=1 ;;
  esac
  if [ "$code" != 0 ] && [ "$code" != 2 ] || [ -n "${VERBOSE:-}" ]; then
    echo "=== $system (exit $code) ==="
    tail -n "${TAIL:-80}" "$logs/$system.log"
  fi
  if [ "$code" != 0 ] && [ "$code" != 2 ] && [ -f "$logs/$system.log" ]; then
    if [ -z "$kept" ]; then
      kept="$(mktemp -d "$keep_in/lisptex-failed-XXXXXX")"
    fi
    if cp "$logs/$system.log" "$kept/$system.log"; then
      echo "=== whole log of $system: $kept/$system.log ==="
    fi
  fi
  summary+="$(printf '%-9s %-24s %4ss' "$verdict" "$system" "$seconds")"$'\n'
done
echo "=== summary ==="
printf '%s' "$summary"
exit "$failed"
