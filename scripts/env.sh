# Sourced by the other scripts, from the repo root: selects the OxCaml switch
# and defines [cool] and [quiet].
#
# The switch is .oxcaml in this checkout, or the main checkout's when this is a
# git worktree; TRADECAML_SWITCH overrides both.
#
# Every build, test and benchmark on this machine takes one lock, so several
# checkouts never compile at once and nothing compiles during a benchmark.
if [ -n "${TRADECAML_SWITCH:-}" ]; then
  switch=$TRADECAML_SWITCH
elif [ -d .oxcaml/_opam ]; then
  switch=$PWD/.oxcaml
elif [ -n "${OPAMSWITCH:-}" ]; then
  switch=$OPAMSWITCH
elif [ -n "${OPAM_SWITCH_PREFIX:-}" ]; then
  switch= # Already selected by opam env or opam exec.
else
  switch=$(dirname "$(git rev-parse --path-format=absolute --git-common-dir)")/.oxcaml
  if [ ! -d "$switch/_opam" ]; then
    echo "error: no OxCaml switch found; see docs/building.md" >&2
    exit 1
  fi
fi
if [ -n "$switch" ]; then
  opam_env=$(opam env --shell=sh --switch="$switch" --set-switch)
  eval "$opam_env"
fi

lock=${TMPDIR:-/tmp}/tradecaml-build.lock
if command -v lockf >/dev/null; then locked() { lockf -k "$lock" "$@"; }
elif command -v flock >/dev/null; then locked() { flock "$lock" "$@"; }
else locked() { "$@"; }
fi

# [cool cmd]: under the lock at macOS background priority (efficiency cores).
# [quiet cmd]: under the lock at normal priority, for benchmarks.
if command -v taskpolicy >/dev/null; then cool() { locked taskpolicy -b "$@"; }
else cool() { locked "$@"; }
fi
quiet() { locked "$@"; }
