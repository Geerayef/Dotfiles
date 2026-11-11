if vim.g.vscode == nil then
  GRIM.line.status.setup({ theme = { sep = " " } })
  GRIM.line.tab.setup({})
  vim.opt.tabline = "%!v:lua.GRIM.line.tab.render()"
  vim.opt.statusline = "%{%v:lua.GRIM.line.status.render()%}"
end
