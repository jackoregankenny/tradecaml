#!/bin/sh
# Bootstrap a fresh CI opam root. Keep both repositories at the snapshots
# used to solve the 5.2 switch, including the transitive dependencies.
set -eu
opam init --bare -ny --disable-sandboxing default \
  'git+https://github.com/ocaml/opam-repository.git#d84cf31c7dc731a040a072ad455a629ac0909e30'
opam repository add ox \
  'git+https://github.com/oxcaml/opam-repository.git#afddc8337950dbc02863fe30ae58735a1cf2719f' --set-default
# The compiler fetches menhir from a server that is often down. Fall back to
# the public opam cache (checksums still apply), and try again on failure:
# downloads come first, so a failed one costs a minute.
opam option --global 'archive-mirrors=["https://opam.ocaml.org/cache"]'
for try in 1 2 3; do
  if opam switch create "$TRADECAML_SWITCH" -y --repos=ox,default \
    --packages=ocaml-variants.5.2.0+ox,oxcaml-compiler.5.2.0minus39; then exit 0; fi
  if opam switch list --short | grep -qx "$TRADECAML_SWITCH"; then
    opam switch remove -y "$TRADECAML_SWITCH"
  fi
  sleep 30
done
exit 1
