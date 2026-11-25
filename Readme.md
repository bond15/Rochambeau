Rochambeau

From the repository root, install the build tools in the project's OCaml switch
and check a source file:

```sh
opam install dune menhir
opam exec -- dune exec -- rochambeau check examples/examples/basics.ro
```

Use `?` as the entire body of a declaration to see its local assumptions and
expected type. Open `examples/nonexamples/hole.ro` and press **Ctrl+C, Ctrl+L** in VS Code,
or run `rochambeau check examples/nonexamples/hole.ro`. A file with open goals exits with
status 1. Replacing `?` with `x` in this example completes the declaration.

The checker exits with status 0 on success, 1 for file or language errors,
and 2 for incorrect command usage. Run the kernel, parser, and CLI tests with:

```sh
sh tests/run.sh
```

Rebuild the VS Code syntax extension with `./scripts/build-vscode.sh` (requires
Node.js and npm). The package is written to `editors/dist/rochambeau.vsix`.
Use `./scripts/build-vscode.sh --install` to also install the rebuilt package
in VS Code, then run **Developer: Reload Window**.
