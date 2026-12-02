#!/bin/sh
set -eu

if [ "$#" -ne 1 ]; then
    echo "Usage: exec.sh FILE.ro" >&2
    exit 2
fi

case "$1" in
    /*) file=$1 ;;
    *)  file=$PWD/$1 ;;
esac

repo_root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)
export PATH="$repo_root/_opam/bin:$PATH"
exec dune exec --root "$repo_root" learn/simplePatternMatching/exec.exe -- "$file"
