#!/bin/sh
# Build the demos and publish them to GitHub Pages (the gh-pages branch).
#   scripts/publish-demo.sh          # build and commit gh-pages locally
#   scripts/publish-demo.sh --push   # and push it
# The branch holds only built files, one commit deep, and never touches the
# working tree or the current branch.
set -e
cd "$(dirname "$0")/.."
scripts/build.sh @demo
scripts/bundle.sh
site=$(mktemp -d)
trap '/bin/rm -rf "$site"' EXIT
mkdir "$site/img"
install -m 644 _build/default/demo/*.html _build/default/demo/*.css _build/default/demo/*.bc.js "$site/"
# The chart as one file, for pages that don't use OCaml.
install -m 644 dist/tradecaml.js dist/tradecaml.d.ts "$site/"
install -m 644 _build/default/demo/img/* "$site/img/"
touch "$site/.nojekyll"
export GIT_INDEX_FILE="$site/.index"
git --work-tree="$site" add -f -- "$site"/*.html "$site"/*.css "$site"/*.js "$site"/*.d.ts "$site/img" "$site/.nojekyll"
commit=$(git commit-tree "$(git write-tree)" -m "Demos built from $(git rev-parse --short HEAD)")
git update-ref refs/heads/gh-pages "$commit"
echo "gh-pages is $(git rev-parse --short gh-pages): $(git ls-tree --name-only gh-pages | tr '\n' ' ')"
[ "${1:-}" != --push ] || git push --force origin gh-pages
