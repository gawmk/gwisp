#!/bin/sh
# Usage: ./run.sh          play against the computer
cd "$(dirname "$0")" || exit 1

case "${1:-play}" in
  play) form='(gwisp:main)' ;;
  *) echo "usage: $0 [play]" >&2; exit 2 ;;
esac

exec sbcl --noinform --non-interactive \
  --eval '(require :asdf)' \
  --eval '(asdf:load-asd (truename "gwisp.asd"))' \
  --eval '(let ((*compile-verbose* nil) (*compile-print* nil)) (asdf:load-system :gwisp))' \
  --eval "$form"
