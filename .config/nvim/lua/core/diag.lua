local i = GRIM.static.icon
local severity = vim.diagnostic.severity
vim.diagnostic.config({
  virtual_text = false,
  virtual_lines = false,
  severity_sort = true,
  float = { scope = "cursor", source = true, border = GRIM.static.border_simple },
  signs = {
    text = {
      [severity.HINT] = i.diagnostics.hint_empty,
      [severity.INFO] = i.diagnostics.info_empty,
      [severity.WARN] = i.diagnostics.warn_empty,
      [severity.ERROR] = i.diagnostics.error_empty,
    },
  },
  status = {
    format = function(counts)
      local d = {
        [severity.HINT] = { i.diagnostics.hint_empty, "DiagnosticHint" },
        [severity.INFO] = { i.diagnostics.info_empty, "DiagnosticInfo" },
        [severity.WARN] = { i.diagnostics.warn_empty, "DiagnosticWarn" },
        [severity.ERROR] = { i.diagnostics.error_empty, "DiagnosticError" },
      }
      return table.concat(
        vim
          .iter(vim.tbl_keys(counts))
          :map(function(s) return ("%%#%s#%s %s"):format(d[s][2], d[s][1], counts[s]) end)
          :totable(),
        " "
      )
    end,
  },
})
