set -eu
export LC_ALL=C
ocamlc=$1
shift
for cmi do
  shift
  set -- "$@" -I "${cmi%/*}"
done

set -- -c -color never -error-style contextual "$@"
for source in *.ml; do
  case "$source" in
    ok_*) "$ocamlc" "$@" "$source" ;;
    *)
      if error=$("$ocamlc" "$@" "$source" 2>&1); then
        echo "$source compiled unexpectedly" >&2
        exit 1
      fi
      printf '%s\n' "$error" | sed 's/ *$//; /^$/d'
      ;;
  esac
done
