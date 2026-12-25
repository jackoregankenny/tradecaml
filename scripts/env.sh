# Sourced by the other scripts, from the repo root: selects the OxCaml switch
# and defines [cool] and [quiet].
#
# The switch is .oxcaml in this checkout, or the main checkout's when this is a
# git worktree; TRADECAML_SWITCH overrides both.
#
# Every build, test and benchmark on this machine takes one lock, so several
# checkouts never compile at once and nothing compiles during a benchmark.
switch=${TRADECAML_SWITCH:-$PWD/.oxcaml}
if [ ! -d "$switch/_opam" ]; then
  switch=$(dirname "$(git rev-parse --path-format=absolute --git-common-dir)")/.oxcaml
fi
if [ ! -d "$switch/_opam" ]; then
  echo "error: no OxCaml switch found; see docs/building.md" >&2
  exit 1
fi
eval "$(opam env --switch="$switch" --set-switch)"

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
