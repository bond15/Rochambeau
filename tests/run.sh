#!/bin/sh
set -eu

cd "$(dirname "$0")/.."
compiler=${OCAMLC:-./_opam/bin/ocamlc}
if [ ! -x "$compiler" ] && [ -z "${OCAMLC:-}" ]; then compiler=ocamlc; fi

build_dir=$(mktemp -d)
trap 'rm -f -- "$build_dir"/*.cmi "$build_dir"/*.cmo "$build_dir/kernel_tests"; rmdir -- "$build_dir"' EXIT

set --
for source in lib/core/syntax.ml lib/core/subst.ml lib/core/context.ml \
              lib/core/eval.ml lib/core/equal.ml lib/core/typecheck.ml tests/kernel_tests.ml
do
  module=$(basename "$source" .ml)
  object="$build_dir/$module.cmo"
  "$compiler" -I "$build_dir" -c -o "$object" "$source"
  set -- "$@" "$object"
done
"$compiler" -o "$build_dir/kernel_tests" "$@"
"$build_dir/kernel_tests"
