---@type vim.lsp.Config
return {
  name = "Ty LS",
  cmd = { "ty", "server" },
  filetypes = { "python" },
  capabilities = { offsetEncoding = { "utf-8", "utf-16" } },
  init_options = { experimental = { useUv = "on" } },
  settings = {
    ty = { disableLanguageServices = true },
  },
}
