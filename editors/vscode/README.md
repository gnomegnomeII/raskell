# Raskell for VSCode

Syntax highlighting plus live diagnostics from the Raskell language server.

## Install (local, no marketplace)

```bash
ln -s "$(pwd)" ~/.vscode/extensions/raskell   # or copy the folder
```

Then reload VSCode. `.rhs` and `.rk` files get Raskell highlighting and
diagnostics (requires `raskell` on `$PATH`).

## What's included

- `syntaxes/raskell.tmLanguage.json` - TextMate grammar (comments, strings
  with `#{}` interpolation, numbers, keywords, types, `$globals`, `@ivars`,
  `:symbols`, operators)
- `language-configuration.json` - brackets, comments, indentation rules
- `extension.js` - a dependency-free LSP client that spawns `raskell lsp`,
  syncs open documents, and renders `publishDiagnostics` as VSCode squiggles

No npm dependencies: the client speaks JSON-RPC over stdio directly.
