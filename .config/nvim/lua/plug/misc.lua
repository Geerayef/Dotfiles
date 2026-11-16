return {
  { "nvim-lua/plenary.nvim", lazy = true, version = nil },
  { "tpope/vim-sleuth", event = "BufReadPost" },
  { "tpope/vim-eunuch", event = "CmdlineEnter" },
  { "tpope/vim-repeat", event = "CursorHold" },
  { "tpope/vim-surround", event = "CursorHold" },
  { "lewis6991/fileline.nvim" },
  { "windwp/nvim-autopairs", event = "BufModifiedSet", opts = true },
  { "numToStr/Comment.nvim", event = "CursorHold", opts = true },
  { "phelipetls/jsonpath.nvim", ft = "json", opts = true },
  {
    "andrewferrier/debugprint.nvim",
    version = "*",
    lazy = false,
    opts = { print_tag = " >>> [DEBUG]" },
  },
  {
    "echasnovski/mini.ai",
    version = false,
    event = "VeryLazy",
    dependencies = "nvim-treesitter/nvim-treesitter-textobjects",
  },
  {
    "mbbill/undotree",
    event = "VeryLazy",
    cond = vim.g.vscode == nil,
    config = function()
      vim.g.undotree_WindowLayout = 4
      vim.g.undotree_ShortIndicators = 1
      vim.g.undotree_SplitWidth = 64
      vim.g.undotree_SetFocusWhenToggle = 1
      vim.g.undotree_HelpLine = 0
    end,
  },
  {
    "folke/flash.nvim",
    version = false,
    lazy = true,
    opts = {
      labels = "asdfghjklzxcvbnmqwertyuiop",
      label = {
        uppercase = false,
        current = false,
        after = false,
        before = true,
        rainbow = { enabled = true, shade = 1 },
      },
      jump = { history = true, register = true, nohlsearch = true, autojump = true },
      modes = {
        search = { enabled = true },
        char = { jump_labels = true, label = { exclude = "hjkliadcor" }, multi_line = false },
      },
      highlight = { groups = { label = "CurSearch" } },
    },
  },
  -- { "nvimtools/hydra.nvim" },
  { "MunifTanjim/nui.nvim", lazy = true },
  { "nvim-tree/nvim-web-devicons", lazy = true, opts = { variant = vim.o.background } },
  { "stevearc/quicker.nvim", ft = "qf", opts = { borders = { vert = "│" } } },
  {
    "shortcuts/no-neck-pain.nvim",
    cmd = "NoNeckPain",
    cond = vim.g.vscode == nil,
    opts = {
      width = math.ceil(vim.api.nvim_win_get_width(vim.api.nvim_get_current_win()) / 2.5),
      integrations = {},
      buffers = {
        scratchPad = { enabled = true, pathToFile = "~/notes/inbox.org" },
        bo = { filetype = "org" },
      },
    },
  },
  {
    "lukas-reineke/virt-column.nvim",
    event = "VeryLazy",
    cond = vim.g.vscode == nil,
    opts = { char = "│" },
  },
  {
    "lukas-reineke/indent-blankline.nvim",
    main = "ibl",
    event = "VeryLazy",
    cond = vim.g.vscode == nil,
    opts = { indent = { char = "│" } },
  },
  {
    "norcalli/nvim-colorizer.lua",
    cmd = "ColorizerToggle",
    opts = { ["*"] = { RRGGBBAA = true, rgb_fn = true, hsl_fn = true } },
  },
  {
    "rachartier/tiny-inline-diagnostic.nvim",
    event = "VeryLazy",
    priority = 1000,
    opts = {
      preset = "minimal",
      options = {
        show_source = { enabled = true, if_many = false },
        add_messages = { display_count = true, show_multiple_glyphs = false },
        multilines = { enabled = true, always_show = true },
      },
      hi = { arrow = "@type" },
      signs = {
        diag = GRIM.static.icon.ui.diamond,
        arrow = "    " .. GRIM.static.icon.ui.angle_left_l,
      },
    },
  },
}
