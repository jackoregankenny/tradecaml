#!/bin/sh
# Install tradecaml from this folder: first the OxCaml compiler, then tradecaml.
#   scripts/install.sh           # everything
#   scripts/install.sh native    # leave out the pieces that need a browser
# The compiler goes in .oxcaml here, apart from any other OCaml you have. It
# takes about half an hour, once. Run this again after a git pull to update.
set -eu
cd "$(dirname "$0")/.."

# Look for what the compiler needs now, before the slow part.
need="opam git curl make autoconf pkg-config rsync"
[ "$(uname)" != Darwin ] || need="$need automake"
missing=
for tool in $need; do
  command -v "$tool" >/dev/null || missing="$missing $tool"
done
if [ -n "$missing" ]; then
  echo "Install these first:$missing" >&2
  echo "  On a Mac:            brew install opam autoconf automake pkgconf" >&2
  echo "  On Ubuntu or Debian: sudo apt install build-essential git curl autoconf pkg-config rsync" >&2
  echo "  opam on Linux:       https://opam.ocaml.org/doc/Install.html" >&2
  exit 1
fi
[ -f "${OPAMROOT:-$HOME/.opam}/config" ] || opam init --bare --no-setup --yes
export OPAMFETCH="\"$PWD/scripts/fetch-source.sh\" %{url}% %{out}% %{checksum}%"

if [ ! -d .oxcaml/_opam ]; then
  # The exact versions tradecaml is tested with.
  opam repository add --dont-select tradecaml-ox \
    git+https://github.com/oxcaml/opam-repository.git#afddc8337950dbc02863fe30ae58735a1cf2719f
  opam repository add --dont-select tradecaml-base \
    git+https://github.com/ocaml/opam-repository.git#d84cf31c7dc731a040a072ad455a629ac0909e30
  # Macs with the newest tools offer a system call, pipe2, that older macOS lacks.
  ac_cv_func_pipe2=no opam switch create ./.oxcaml --yes \
    --packages=ocaml-variants.5.2.0+ox,oxcaml-compiler.5.2.0minus39 \
    --repos=tradecaml-ox,tradecaml-base
fi

packages="./tradecaml.opam ./tradecaml-web.opam"
[ "${1:-}" != native ] || packages=./tradecaml.opam
opam install --switch="$PWD/.oxcaml" --yes $packages

echo
echo "tradecaml is installed. Run this in each new terminal before you build with it:"
echo
echo "  eval \"\$(opam env --switch='$PWD/.oxcaml' --set-switch)\""
