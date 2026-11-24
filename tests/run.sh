#!/bin/sh
set -eu

cd "$(dirname "$0")/.."
compiler=${OCAMLC:-./_opam/bin/ocamlc}
if [ ! -x "$compiler" ] && [ -z "${OCAMLC:-}" ]; then compiler=ocamlc; fi
if [ -d ./_opam/bin ]; then PATH="$PWD/_opam/bin:$PATH"; fi

build_dir=$(mktemp -d)
trap 'rm -f -- "$build_dir"/*.cmi "$build_dir"/*.cmo "$build_dir/parser.ml" "$build_dir/parser.mli" "$build_dir/lexer.ml" "$build_dir/kernel_tests"; rmdir -- "$build_dir"' EXIT
menhir --strict --base "$build_dir/parser" lib/surface/parser.mly
ocamllex -q -o "$build_dir/lexer.ml" lib/surface/lexer.mll

set --
for source in lib/core/syntax.ml lib/core/subst.ml lib/core/context.ml \
              lib/core/globals.ml lib/core/eval.ml lib/core/equal.ml lib/core/typecheck.ml \
              lib/surface/surface.ml lib/surface/elab.ml lib/surface/check.ml tests/surface_examples.ml \
              "$build_dir/parser.mli" "$build_dir/parser.ml" "$build_dir/lexer.ml" \
              tests/kernel_tests.ml tests/elab_tests.ml tests/parser_tests.ml
do
  case "$source" in
    *.mli) "$compiler" -I "$build_dir" -c "$source"; continue ;;
  esac
  module=$(basename "$source" .ml)
  object="$build_dir/$module.cmo"
  "$compiler" -I "$build_dir" -c -o "$object" "$source"
  set -- "$@" "$object"
done
"$compiler" -o "$build_dir/kernel_tests" "$@"
"$build_dir/kernel_tests"
dune runtest
