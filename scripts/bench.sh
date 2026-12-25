#!/bin/sh
# Run a benchmark on a machine with no other tradecaml build or benchmark.
#   scripts/bench.sh lob_bench              # bench/lob_bench.exe
#   scripts/bench.sh lob_bench 4000000      # with arguments
# Builds first at background priority, then runs at normal priority (the
# performance cores), holding the lock for both.
set -e
cd "$(dirname "$0")/.."
. scripts/env.sh
name=$1
shift
cool dune build --root . -j "${JOBS:-2}" --profile release "bench/$name.exe"
quiet "_build/default/bench/$name.exe" "$@"
