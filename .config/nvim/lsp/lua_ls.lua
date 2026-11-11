--- @type vim.lsp.Config
return {
  name = "Lua LS",
  cmd = { "lua-language-server" },
  filetypes = { "lua" },
  root_markers = GRIM.static.root_markers,
  settings = {
    Lua = { codeLens = { enable = false }, hint = { enable = true, semicolon = "Disable" } },
  },
  on_init = function(client)
    if client.workspace_folders then
      local path = client.workspace_folders[1].name
      if
        path ~= vim.fn.stdpath("config")
        and (vim.uv.fs_stat(path .. "/.luarc.json") or vim.uv.fs_stat(path .. "/.luarc.jsonc"))
      then
        return
      end
    end
    client.config.settings.Lua = vim.tbl_deep_extend("force", client.config.settings.Lua, {
      runtime = { version = "LuaJIT", path = { "lua/?.lua", "lua/?/init.lua" } },
      workspace = { checkThirdParty = false, library = vim.api.nvim_get_runtime_file("", true) },
    })
  end,
}
