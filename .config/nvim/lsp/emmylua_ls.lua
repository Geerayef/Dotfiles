---@type vim.lsp.Config
return {
  name = "EmmyLua LS",
  cmd = { "emmylua_ls" },
  filetypes = { "lua" },
  settings = { codeLens = { enable = true }, hint = { enable = true } },
  workspace_required = false,
}
