vim.lsp.config("*", {
  single_file_support = true,
  on_attach = GRIM.lsp.on_attach(require("core.keys").LSP),
  root_dir = function(bufid, on)
    return on(GRIM.base.monad.maybe.from_maybe(nil, GRIM.fs.root(vim.api.nvim_buf_get_name(bufid))))
  end,
  root_markers = GRIM.fs.markers,
  capabilities = vim.tbl_deep_extend(
    "force",
    vim.lsp.protocol.make_client_capabilities() --[[@as lsp.ClientCapabilities]],
    {
      workspace = { didChangeWatchedFiles = { dynamicRegistration = true } },
      textDocument = {
        documentFormattingProvider = false,
        codelens = { enable = true },
        semanticTokens = { multilineTokenSupport = true },
        completion = {
          completionItem = {
            snippetSupport = true,
            resolveSupport = { properties = { "detail", "documentation", "additionalTextEdits" } },
          },
        },
      },
    } --[[@as lsp.ClientCapabilities]],
    (function()
      local ok, blink = pcall(require, "blink.cmp")
      if ok and blink.get_lsp_capabilities then
        return blink.get_lsp_capabilities(vim.lsp.config["*"].capabilities)
      end
    end)() --[[@as lsp.ClientCapabilities]]
  ) --[[@as lsp.ClientCapabilities]],
} --[[@as vim.lsp.Config]])
