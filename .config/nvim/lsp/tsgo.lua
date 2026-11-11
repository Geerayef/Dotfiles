---@type vim.lsp.Config
return {
  name = "TSGO LS",
  cmd = { "tsgo", "--lsp", "--stdio" },
  filetypes = { "javascript", "typescript" },
  settings = {
    typescript = {
      inlayHints = {
        parameterNames = { enabled = "literals", suppressWhenArgumentMatchesName = true },
        parameterTypes = { enabled = true },
        variableTypes = { enabled = true },
        propertyDeclarationTypes = { enabled = true },
        functionLikeReturnTypes = { enabled = true },
        enumMemberValues = { enabled = true },
      },
    },
  },
}
