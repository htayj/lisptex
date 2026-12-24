#!/usr/bin/env bash
exec sbcl --dynamic-space-size 1500 --noinform --non-interactive --no-userinit \
  --load "$(dirname "${BASH_SOURCE[0]}")/corpus.lisp" "$@" </dev/null
