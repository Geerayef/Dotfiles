---@type vim.lsp.Config
return {
  name = "BasedPyright LS",
  cmd = { "basedpyright-langserver", "--stdio" },
  filetypes = { "python" },
  capabilities = { offsetEncoding = { "utf-8", "utf-16" } },
  settings = {
    basedpyright = {
      disableOrganizeImports = true,
      analysis = {
        autoSearchPaths = true,
        diagnosticMode = "openFilesOnly",
      },
    },
  },
}
