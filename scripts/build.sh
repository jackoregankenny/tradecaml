#!/bin/sh
# Cool, quiet build of the main project.
#   scripts/build.sh                 # everything (release profile)
#   scripts/build.sh @demo           # just the demo
#   JOBS=4 scripts/build.sh          # more parallelism when on power and in a hurry
# Runs at macOS background priority (efficiency cores only) with 2 jobs by
# default, which keeps the laptop cool at the cost of slower builds.
set -e
cd "$(dirname "$0")/.."
eval "$(opam env --switch="$PWD/.oxcaml" --set-switch)"
exec taskpolicy -b dune build --root . -j "${JOBS:-2}" --profile release "$@"
