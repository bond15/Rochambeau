#!/bin/sh
set -eu

case "$#:${1:-}" in
  0:|1:--install) ;;
  *) echo "Usage: $0 [--install]" >&2; exit 2 ;;
esac

cd "$(dirname "$0")/../editors/vscode"
mkdir -p ../dist
vsix="$PWD/../dist/rochambeau.vsix"
npx --yes --package @vscode/vsce@4.1.1 vsce package --no-dependencies --out "$vsix"

if [ "${1:-}" = --install ]; then
  code --install-extension "$vsix" --force
fi
