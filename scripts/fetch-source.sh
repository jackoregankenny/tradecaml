#!/bin/sh
# How opam downloads during scripts/install.sh: fetch-source.sh URL FILE CHECKSUM
# Try opam's own copy first, then the package's site, so that one site being
# down doesn't stop the install. opam checks the file afterwards.
get() { curl -fsSL --retry 3 --connect-timeout 20 -o "$file" "$1"; }

url=$1 file=$2 kind=${3%%=*} sum=${3#*=}
if [ -n "$sum" ]; then
  start=$(printf %.2s "$sum")
  get "https://opam.ocaml.org/cache/$kind/$start/$sum" 2>/dev/null && exit
fi
get "$url"
