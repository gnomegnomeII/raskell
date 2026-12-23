# Editor support, the language server, and the web IDE

Three ways to get Raskell in front of your eyes: the configs under
`editors/`, the language server (`raskell lsp`), and a small browser IDE
(`raskell web`).

## What's in editors/

```
editors/
  vim/      ftdetect/, ftplugin/, syntax/
  nvim/     lua/raskell.lua, lazyvim/raskell.lua
  vscode/   package.json, extension.js, language-configuration.json, syntaxes/
```

The LSP wiring expects `raskell` on `$PATH`.

## Vim

Copy `editors/vim/ftdetect`, `editors/vim/ftplugin` and `editors/vim/syntax`
into `~/.vim/`, or point a plugin manager at the folder:

```vim
Plug 'yourname/raskell', {'rtp': 'editors/vim'}
```

- `ftdetect/raskell.vim` maps `*.rhs`, `*.rk` and `*.rhspkg` to the
  `raskell` filetype.
- `syntax/raskell.vim` highlights keywords, `#` and `--` comments,
  numbers, types, `:symbols`, `$globals`, `@ivars`, strings and operators.
- `ftplugin/raskell.vim` sets `commentstring=# %s`, two-space indentation
  with spaces, `suffixesadd=.rhs,.rk`, and - if `raskell` is executable -
  `makeprg=raskell --typecheck %` with an error format to match.

## Neovim and LazyVim

Plain Neovim: copy `editors/nvim/lua/raskell.lua` into your
config's `lua/` directory and add `require('raskell')` to `init.lua`. It
registers `rhs`/`rk` as `raskell` (and `raskell.rhspkg` as `toml`), sets
buffer options on `FileType`, and starts `raskell lsp` when the executable
exists. On Neovim 0.11+ it uses the built-in `vim.lsp.config` /
`vim.lsp.enable`; older versions use `lspconfig`. The project root is found
by looking for `raskell.rhspkg`, `raskell.toml` or `.git`.

LazyVim: copy `editors/nvim/lazyvim/raskell.lua` into
`~/.config/nvim/lua/plugins/` and restart. It registers the `raskell` server
with `nvim-lspconfig` and enables it for Raskell buffers.

Requirements: Vim 9+ or Neovim 0.9+ (`lspconfig` is needed below 0.11).

## VSCode

There's no marketplace listing; install it locally by linking the folder
into your extensions directory and reloading:

```bash
ln -s "$(pwd)/editors/vscode" ~/.vscode/extensions/raskell
```

`package.json` contributes the `raskell` language (`.rhs`, `.rk`), a
TextMate grammar, and the language configuration (brackets, comments,
indentation). `extension.js` is a dependency-free LSP client:

- spawns `raskell lsp` (path configurable with `raskell.executablePath`)
- syncs open documents (`didOpen`, `didChange`, `didClose`)
- renders `publishDiagnostics` as squiggles
- wires up completion, hover, and go-to-definition providers
- registers a `raskell.restartLanguageServer` command

Rename and formatting are supported by the server but not exposed in this
client.

## The language server

```bash
raskell lsp        # same as raskell --lsp
```

It speaks JSON-RPC over stdio with `Content-Length` framing. On
`initialize` it reports these capabilities:

| capability | what it does |
|---|---|
| `textDocumentSync: 1` | full document sync |
| `documentFormattingProvider` | whole-document formatting |
| `renameProvider` | rename a symbol across the document |
| `hoverProvider` | hover text |
| `definitionProvider` | go to definition |
| `completionProvider` | completions, triggered by `.` |

Methods it handles: `initialize`, `initialized`, `shutdown`, `exit`,
`textDocument/didOpen`, `didChange`, `didSave`, `didClose`, `hover`,
`definition`, `completion`, `rename`, and `formatting`. Diagnostics are
pushed as `textDocument/publishDiagnostics` on open, change, and save; it
checks the buffer (parse and type check) and reports the first error.

The individual features are deliberately simple:

- hover returns the word under the cursor as `` `<word>` - Raskell identifier ``
- definition finds the first line where the word appears as a top-level
  name, or after `def` / `class` / `type`
- completion offers the language keywords plus identifiers already in the
  buffer
- rename returns edits for every whole-word occurrence of the symbol, as
  long as the word has a definition and the new name is a valid identifier
  that isn't a keyword
- formatting expands tabs to two spaces, trims trailing whitespace and
  trailing blank lines, and ends the file with a newline

## The web IDE

```bash
raskell web          # http://127.0.0.1:8080
raskell web 8090     # another port
```

It serves one HTML page: a text area with highlighting on the left and an
output pane on the right. **Check** posts the buffer to `/check` and shows
`{"errors":[...]}` from parsing and type checking; **Run** posts to `/run` and shows
`{"output":"..."}` after running the snippet through the same binary with
`-` (stdin). Any other GET path returns the page. Both POST endpoints
reject cross-origin requests with a 403 unless the `Origin` is
`http://127.0.0.1` or `http://localhost`.
