-- Shared Raskell language server configuration.
--
-- Neovim 0.11+ picks this file up automatically as `vim.lsp.config('raskell')`
-- when this directory is on 'runtimepath'. It is also a plain
-- vim.lsp.start() config:
--
--   vim.lsp.start(require('lsp.raskell'), { bufnr = 0 })
--
-- Only capabilities the server actually implements are advertised:
-- completion, hover, go-to-definition, plus full document sync.

local capabilities = vim.lsp.protocol.make_client_capabilities()

capabilities.textDocument = capabilities.textDocument or {}

capabilities.textDocument.synchronization = vim.tbl_deep_extend('force',
  capabilities.textDocument.synchronization or {},
  { didSave = true })

capabilities.textDocument.completion = vim.tbl_deep_extend('force',
  capabilities.textDocument.completion or {},
  {
    contextSupport = false,
    completionItem = {
      snippetSupport = false,
      documentationFormat = { 'markdown', 'plaintext' },
    },
  })

capabilities.textDocument.hover = {
  contentFormat = { 'markdown', 'plaintext' },
}

local root_markers = { 'raskell.rhspkg', 'raskell.toml', '.git' }

---@type vim.lsp.Config
return {
  name = 'raskell',
  cmd = { 'raskell', 'lsp' },
  filetypes = { 'raskell' },
  root_markers = root_markers,
  root_dir = function(fname)
    if vim.fs and vim.fs.root then
      return vim.fs.root(fname, root_markers) or vim.fn.getcwd()
    end
    return vim.fn.getcwd()
  end,
  capabilities = capabilities,
}
