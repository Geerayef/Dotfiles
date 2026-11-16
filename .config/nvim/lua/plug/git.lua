return {
  { "tpope/vim-fugitive", cmd = { "G", "Git" } },
  {
    "rbong/vim-flog",
    cmd = "Flog",
    cond = vim.g.vscode == nil,
    dependencies = "tpope/vim-fugitive",
  },
  {
    "lewis6991/gitsigns.nvim",
    event = "VeryLazy",
    cond = vim.g.vscode == nil,
    opts = { numhl = false, preview_config = { border = GRIM.static.border } },
  },
  {
    "NeogitOrg/neogit",
    cmd = "Neogit",
    cond = vim.g.vscode == nil,
    opts = {
      graph_style = "unicode",
      kind = "replace",
      integrations = { fzf_lua = true, diffview = true },
      signs = {
        hunk = { GRIM.static.icon.ui.arrow_right, GRIM.static.icon.ui.arrow_down },
        item = { GRIM.static.icon.ui.arrow_right, GRIM.static.icon.ui.arrow_down },
        section = { GRIM.static.icon.ui.arrow_right, GRIM.static.icon.ui.arrow_down },
      },
    },
  },
  {
    "dlyongemallo/diffview.nvim",
    cmd = {
      "DiffviewOpen",
      "DiffviewClose",
      "DiffviewToggleFiles",
      "DiffviewFocusFiles",
      "DiffviewRefresh",
      "DiffviewFileHistory",
    },
    cond = vim.g.vscode == nil,
    opts = {
      show_help_hints = true,
      view = { file_history = { layout = "diff1_plain" } },
      file_panel = {
        listing_style = "list",
        win_config = {
          type = "float",
          width = math.floor(vim.api.nvim_win_get_width(0) * 0.4),
          height = math.floor(vim.api.nvim_win_get_height(0) * 0.5),
          col = vim.o.columns * 0.25,
          row = vim.o.lines * 0.25,
        },
      },
      file_history_panel = {
        listing_style = "list",
        commit_subject_max_length = 80,
        win_config = {
          type = "float",
          width = math.floor(vim.api.nvim_win_get_width(0) * 0.8),
          height = math.floor(vim.api.nvim_win_get_height(0) * 0.5),
          col = vim.o.columns * 0.1,
          row = vim.o.lines * 0.25,
        },
      },
    },
  },
}
