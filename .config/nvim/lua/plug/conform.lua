vim.o.formatexpr = "v:lua.require'conform'.formatexpr()"
return {
  "stevearc/conform.nvim",
  cmd = "ConformInfo",
  keys = {
    {
      "<leader>f",
      function() require("conform").format({ async = true, lsp_fallback = true }) end,
      mode = "n",
      desc = "[F]ormat current buffer",
    },
  },
  ---@module "conform"
  opts = {
    formatters_by_ft = {
      c = { "clang-format" },
      cpp = { "clang-format" },
      ocaml = { "ocamlformat" },
      dune = { "dune" },
      haskell = { "fourmolu" },
      cabal = { "cabal-gild" },
      rust = { "rustfmt" },
      go = { "gofumpt" },
      lua = { "stylua" },
      python = { "ruff_format", "ruff_organize_imports" },
      fish = { "fish_indent" },
      sh = { "shfmt" },
      bash = { "shfmt" },
      hurl = { "hurlfmt" },
      markdown = { "mdformat" },
      mdx = { "mdformat" },
      yaml = { "yamlfmt" },
      toml = { "taplo" },
      json = { "biome" },
      jsonc = { "biome" },
      html = { "biome" },
      javascript = { "biome", "biome-organise-imports" },
      javascriptreact = { "biome", "biome-organise-imports" },
      typescript = { "biome", "biome-organise-imports" },
      typescriptreact = { "biome", "biome-organise-imports" },
      css = { "biome" },
      scss = { "biome" },
    },
    formatters = {
      ["clang-format"] = { prepend_args = { "--style=file" } },
      dune = { command = "dune", args = { "format-dune-file" } },
      shfmt = {
        inherit = false,
        command = "shfmt",
        args = { "-i", "2", "-s", "-bn", "-ci", "--filename", "$FILENAME" },
      },
      ["cabal-gild"] = {
        command = "cabal-gild",
        args = { "--crlf=strict", "--stdin", "$FILENAME" },
        stdin = true,
      },
      gofumpt = { prepend_args = { "-e", "-extra" } },
      mdformat = {
        prepend_args = {
          "--end-of-line",
          "lf",
          "--wrap",
          (function()
            local tw = vim.api.nvim_get_option_value("textwidth", { filetype = "markdown" })
            if tw == 0 then
              tw = vim.api.nvim_get_option_value("colorcolumn", { filetype = "markdown" })
            end
            return tostring(tw)
          end)(),
        },
      },
    },
  },
}
