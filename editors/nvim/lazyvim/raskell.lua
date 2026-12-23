return {
  {
    'neovim/nvim-lspconfig',
    opts = {
      servers = {
        raskell = {
          cmd = { 'raskell', 'lsp' },
          filetypes = { 'raskell' },
          root_dir = function(fname)
            return require('lspconfig.util').root_pattern('raskell.rhspkg', 'raskell.toml', '.git')(fname)
              or vim.fn.getcwd()
          end,
        },
      },
    },
  },
  {
    'nvim-treesitter/nvim-treesitter',
    opts = function(_, opts)
      vim.list_extend(opts.ensure_installed or {}, {})
    end,
  },
}
