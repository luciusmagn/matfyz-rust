#!/bin/sh
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
case "${1:-introduction}" in
    introduction) lecture=introduction ;;
    ownership) lecture=lecture-01-ownership-borrowing ;;
    enums) lecture=lecture-02-enums-patterns-errors ;;
    traits) lecture=lecture-03-traits-generics-iterators ;;
    concurrency) lecture=lecture-04-concurrency-foundations ;;
    *) printf '%s\n' 'Usage: ./build.sh [introduction|ownership|enums|traits|concurrency]' >&2; exit 2 ;;
esac
exec sh "$ROOT/materials/2026/basic/$lecture/build.sh"
