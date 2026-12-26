#!/usr/bin/env bash
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
case "${1:-}" in
  probe|sample|fetch|verify|report)
    exec python3 -B "$root/harness/arxiv/fetch.py" "$@"
    ;;
  *)
    exec sbcl --dynamic-space-size 1500 --noinform --non-interactive --no-userinit \
      --load "$root/harness/arxiv/runner.lisp" "$@" </dev/null
    ;;
esac
