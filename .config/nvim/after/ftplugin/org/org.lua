-- Options

vim.opt.shiftwidth = 2
vim.opt.tabstop = 2
vim.opt.colorcolumn = { 80 }
vim.opt.smartindent = false
vim.opt.breakindent = false
vim.opt.wrap = true
vim.opt.textwidth = 80
vim.opt.spell = true
vim.opt.spelllang = "en_gb"
vim.opt.spelloptions = "camel"

-- Autocmd

vim.api.nvim_create_autocmd("LspAttach", {
  callback = function(args)
    local client = vim.lsp.get_client_by_id(args.data.client_id)
    if not client or client.name ~= "org_lsp" then return end
    vim.wo.foldmethod = "expr"
    vim.wo.foldexpr = "v:lua.vim.lsp.foldexpr()"
    vim.wo.foldlevel = 99
    vim.lsp.completion.enable(true, client.id, args.buf, { autotrigger = true })
    vim.lsp.inlay_hint.enable(true, { bufnr = args.buf })
  end,
})

-- LSP

vim.lsp.enable("org_lsp")
-- vim.lsp.enable("org")
