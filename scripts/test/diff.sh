#!/usr/bin/env bash
exec sbcl --noinform --non-interactive --no-userinit \
  --load "$(dirname "${BASH_SOURCE[0]}")/diff.lisp" "$@" </dev/null
