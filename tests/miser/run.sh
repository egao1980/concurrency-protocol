#!/usr/bin/env bash
# Run the suites on a Miser build that Roswell does not manage.
#
#   tests/miser/run.sh threads|fibers|wasm
#
# threads, fibers: that kernel on the native VM. wasm: the kernel that the
# single-threaded WebAssembly VM chooses by itself, under Node.
#
# MISER_BUILD             directory with miser-vm, miser.mir, modules/, miser-worker.js
# CONCURRENCY_TEST_DEPS   ":"-separated directories with rove, atomic-protocol, ...
# MISER_ASDF              asdf.lisp, when the build has no ASDF module
# NODE                    Node 22 or later (default: node)
# CONCURRENCY_TEST_LIMIT  seconds before the run is stopped (default 200)
set -euo pipefail

mode=${1:?threads, fibers or wasm}
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
repo=$(CDPATH= cd -- "$here/../.." && pwd)
build=${MISER_BUILD:?directory of the Miser build}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

export CONCURRENCY_TEST_TREES="$repo:${CONCURRENCY_TEST_DEPS:-}:$build/modules"
export CONCURRENCY_TEST_FASLS="$work/fasl/"

limited() {
    perl -e 'alarm shift; exec @ARGV or die "cannot run $ARGV[0]\n"' \
        "${CONCURRENCY_TEST_LIMIT:-200}" "$@" </dev/null
}

case "$mode" in
    threads|fibers)
        CONCURRENCY_KERNEL=$mode limited "$build/miser-vm" "$build/miser.mir" -l "$here/run.lisp" ;;
    wasm)
        CONCURRENCY_WORLD="$work/world" limited "$build/miser-vm" "$build/miser.mir" -l "$here/run.lisp"
        limited "${NODE:-node}" "$here/run.js" "$build/miser-worker.js" "$work/world.mir" ;;
    *) printf 'unknown mode %s\n' "$mode" >&2; exit 2 ;;
esac
