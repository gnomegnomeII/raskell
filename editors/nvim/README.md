# Raskell for Neovim / LazyVim

## Plain Neovim (0.10+)

Copy `lua/raskell.lua` into your config's `lua/` directory and require it
from `init.lua`:

```lua
require('raskell')
```

This registers the `.rhs` / `.rk` filetypes and starts `raskell lsp`
when a Raskell buffer opens (using Neovim's built-in LSP client on 0.11+,
or `lspconfig` on older versions).

## LazyVim

Copy `lazyvim/raskell.lua` into `~/.config/nvim/lua/plugins/` and restart.
LazyVim will pick it up, register the `raskell` LSP server and enable it for
Raskell buffers.

## Vim

Copy `vim/ftdetect`, `vim/syntax` and `vim/ftplugin` into `~/.vim/`, or use a
plugin manager:

```vim
Plug 'yourname/raskell', {'rtp': 'editors/vim'}
```

## Requirements

- `raskell` on `$PATH` (built with `make` in the repository root)
- Vim 9+ or Neovim 0.9+ (`lspconfig` needed below 0.11)
