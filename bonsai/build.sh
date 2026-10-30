#!/bin/sh
# Build the Bonsai example (Bonsai v0.18 on the project's OxCaml switch).
# It is gated behind TRADECAML_BONSAI=1 so plain `dune build` skips its
# 1.3 MB bundle; the tradecaml.bonsai library itself always builds.
set -e
# Background priority + 2 jobs keeps the laptop cool (JOBS=N to override).
cd "$(dirname "$0")/.."
eval "$(opam env --switch="$PWD/.oxcaml" --set-switch)"
TRADECAML_BONSAI=1 taskpolicy -b dune build --root . -j "${JOBS:-2}" --profile release @bonsai/example/example "$@"
echo "serve: python3 -m http.server 8767 --directory _build/default/bonsai/example"
