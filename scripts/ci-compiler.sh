#!/bin/sh
# Bootstrap a fresh CI opam root. Keep both repositories at the snapshots
# used to solve the 5.2 switch, including the transitive dependencies.
set -eu
opam init --bare -ny --disable-sandboxing default \
  'git+https://github.com/ocaml/opam-repository.git#d84cf31c7dc731a040a072ad455a629ac0909e30'
opam repository add ox \
  'git+https://github.com/oxcaml/opam-repository.git#afddc8337950dbc02863fe30ae58735a1cf2719f' --set-default
opam switch create "$TRADECAML_SWITCH" -y --repos=ox,default \
  --packages=ocaml-variants.5.2.0+ox,oxcaml-compiler.5.2.0minus39
