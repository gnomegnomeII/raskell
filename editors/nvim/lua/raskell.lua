local function root_dir(fname)
  return vim.fs.root(fname, { 'raskell.rhspkg', 'raskell.toml', '.git' }) or vim.fn.getcwd()
end

vim.filetype.add({
  extension = {
    rhs = 'raskell',
    rk = 'raskell',
  },
  filename = {
    ['raskell.rhspkg'] = 'toml',
  },
})

local function start_lsp(bufnr)
  if vim.fn.executable('raskell') ~= 1 then
    return
  end
  local name = 'raskell'
  if vim.lsp.config and vim.lsp.enable then
    vim.lsp.config(name, {
      cmd = { 'raskell', 'lsp' },
      filetypes = { 'raskell' },
      root_dir = root_dir,
    })
    vim.lsp.enable(name)
  else
    local lspconfig = require('lspconfig')
    local configs = require('lspconfig.configs')
    if not configs.raskell then
      configs.raskell = {
        default_config = {
          cmd = { 'raskell', 'lsp' },
          filetypes = { 'raskell' },
          root_dir = root_dir,
        },
      }
    end
    lspconfig.raskell.setup({})
  end
end

vim.api.nvim_create_autocmd('FileType', {
  pattern = 'raskell',
  callback = function(ev)
    vim.bo[ev.buf].commentstring = '# %s'
    vim.bo[ev.buf].shiftwidth = 2
    vim.bo[ev.buf].expandtab = true
    start_lsp(ev.buf)
  end,
})

return {}
