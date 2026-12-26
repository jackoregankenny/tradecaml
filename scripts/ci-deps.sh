#!/bin/sh
# Install the complete development toolchain in the selected OxCaml switch.
set -eu
cd "$(dirname "$0")/.."
jane=v0.18~preview.130.106+341
jsoo=6.3.2+ox
# The vendored opam file has no version. Without one opam assigns the
# newest preview, which is incompatible with bonsai_web on OCaml 5.2.
opam pin add -yn --kind=path "ppx_css.$jane" .oxcaml/vendor/ppx_css

set -- dune.3.24.2 qcheck-core.0.91 \
  "js_of_ocaml.$jsoo" "js_of_ocaml-compiler.$jsoo" "js_of_ocaml-ppx.$jsoo" \
  "bonsai.$jane" "bonsai_web.$jane" "ppx_jane.$jane" "core.$jane"

# opam compiles everything it can before reporting a failed download, so
# one brief outage would waste half an hour. Fetch every source first, with
# the public opam cache behind each upstream host. Checksums still apply.
opam option --global 'archive-mirrors=["https://opam.ocaml.org/cache"]'
for try in 1 2 3; do
  if opam install -y --download-only "$@"; then break; fi
  if [ "$try" = 3 ]; then exit 1; fi
  sleep 30
done
opam install -y "$@"
