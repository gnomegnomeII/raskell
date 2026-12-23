# Raskell for VSCode

Syntax highlighting plus language support from the Raskell language server:
diagnostics, completion, hover, and go-to-definition.

## Install (local, no marketplace)

```bash
ln -s "$(pwd)" ~/.vscode/extensions/raskell   # or copy the folder
```

Then reload VSCode. `.rhs` and `.rk` files get Raskell highlighting and the
language server starts when the first Raskell file opens (requires `raskell`
on `$PATH`, or set `raskell.executablePath`).

## Settings

- `raskell.executablePath` (default `"raskell"`) - path to the `raskell`
  executable. Changing it restarts the language server automatically.

## Commands

- **Raskell: Restart Language Server** - restart the server after rebuilding
  `raskell` or changing your environment.

## What's included

- `syntaxes/raskell.tmLanguage.json` - TextMate grammar (comments, strings
  with `#{}` interpolation, numbers, keywords, types, `$globals`, `@ivars`,
  `:symbols`, operators)
- `language-configuration.json` - brackets, comments, indentation rules
- `extension.js` - a dependency-free LSP client that spawns `raskell lsp`,
  syncs open documents, renders `publishDiagnostics` as VSCode squiggles,
  and wires completion, hover, and go-to-definition to the server

No npm dependencies: the client speaks JSON-RPC over stdio directly.
