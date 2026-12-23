local root_markers = { 'raskell.rhspkg', 'raskell.toml', '.git' }

local function root_dir(fname)
  if vim.fs and vim.fs.root then
    return vim.fs.root(fname, root_markers) or vim.fn.getcwd()
  end
  return vim.fn.getcwd()
end

-- The shared LSP config lives in lsp/raskell.lua (also auto-discovered by
-- Neovim 0.11+ as vim.lsp.config('raskell')). That directory is not on
-- package.path, so load the file straight from 'runtimepath'.
local function load_lsp_config()
  local path = vim.api.nvim_get_runtime_file('lsp/raskell.lua', false)[1]
  if not path then
    return nil
  end
  local chunk, err = loadfile(path)
  if not chunk then
    vim.notify('raskell: could not load lsp/raskell.lua: ' .. tostring(err), vim.log.levels.WARN)
    return nil
  end
  local ok, config = pcall(chunk)
  if not ok or type(config) ~= 'table' then
    vim.notify('raskell: lsp/raskell.lua did not return a config table', vim.log.levels.WARN)
    return nil
  end
  return config
end

local lsp_config = load_lsp_config() or {
  name = 'raskell',
  cmd = { 'raskell', 'lsp' },
  filetypes = { 'raskell' },
  root_markers = root_markers,
}
lsp_config.root_dir = lsp_config.root_dir or root_dir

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
  if vim.lsp.config and vim.lsp.enable then
    vim.lsp.config('raskell', lsp_config)
    vim.lsp.enable('raskell')
  elseif vim.lsp.start then
    vim.lsp.start(lsp_config, { bufnr = bufnr })
  else
    local lspconfig = require('lspconfig')
    local configs = require('lspconfig.configs')
    if not configs.raskell then
      configs.raskell = {
        default_config = {
          cmd = lsp_config.cmd,
          filetypes = lsp_config.filetypes,
          root_dir = root_dir,
          capabilities = lsp_config.capabilities,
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
