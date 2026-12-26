#!/bin/sh
# Cool, quiet build of the main project.
#   scripts/build.sh                 # everything (release profile)
#   scripts/build.sh @demo           # just the demo
#   JOBS=4 scripts/build.sh          # more parallelism when on power and in a hurry
# Runs at macOS background priority (efficiency cores only) with 2 jobs by
# default, which keeps the laptop cool at the cost of slower builds. Works from a
# git worktree, and waits for any other build on this machine (see env.sh).
set -e
cd "$(dirname "$0")/.."
. scripts/env.sh
cool dune build --root . -j "${JOBS:-2}" --profile release "$@"
