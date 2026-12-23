# Raskell for Neovim / LazyVim

## Plain Neovim

Copy `lua/raskell.lua` and `lsp/raskell.lua` into your config, keeping the
layout (`lua/raskell.lua`, `lsp/raskell.lua`), then require it from `init.lua`:

```lua
require('raskell')
```

This registers the `.rhs` / `.rk` filetypes and starts `raskell lsp` when a
Raskell buffer opens. The shared config in `lsp/raskell.lua` advertises
completion, hover, and go-to-definition capabilities; Neovim 0.11+ also picks
it up automatically as `vim.lsp.config('raskell')`. Older versions go through
`vim.lsp.start` (or `lspconfig` before 0.8).

## LazyVim

Copy `lazyvim/raskell.lua` into `~/.config/nvim/lua/plugins/` and restart.
LazyVim will pick it up, register the `raskell` LSP server and enable it for
Raskell buffers.

## Vim

Copy `vim/ftdetect`, `vim/syntax`, `vim/ftplugin` and `vim/plugin` into
`~/.vim/`, or use a plugin manager:

```vim
Plug 'yourname/raskell', {'rtp': 'editors/vim'}
```

## Requirements

- `raskell` on `$PATH` (built with `make` in the repository root)
- Vim 9+ or Neovim 0.9+ (`lspconfig` needed below 0.8)
