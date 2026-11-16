local autocmd = vim.api.nvim_create_autocmd
local augroup = vim.api.nvim_create_augroup

--- ~ Tree-Sitter auto-start
autocmd("FileType", {
  desc = "Automatically start Tree-Sitter",
  pattern = GRIM.static.treesitter_grammars,
  group = augroup("AutoTreeSitter", { clear = true }),
  callback = function() vim.treesitter.start() end,
})

--- ~ Large-file performance
autocmd("BufReadPre", {
  desc = "Better handle large files.",
  group = augroup("LargeFileSettings", { clear = true }),
  pattern = "*",
  callback = function(info)
    vim.b.bigfile = false
    if GRIM.fs.is_large(info.buf) then
      vim.b.bigfile = true
      vim.opt_local.spell = false
      vim.opt_local.swapfile = false
      vim.opt_local.undofile = false
      vim.opt_local.breakindent = false
      vim.opt_local.colorcolumn = ""
      vim.opt_local.statuscolumn = ""
      vim.opt_local.signcolumn = "no"
      vim.opt_local.foldcolumn = "0"
      vim.opt_local.winbar = ""
      vim.opt_local.syntax = ""
      autocmd("BufReadPost", {
        once = true,
        buffer = info.buf,
        callback = function()
          vim.opt_local.syntax = ""
          return true
        end,
      })
    end
  end,
})

--- ~ Highlight on yank
autocmd("TextYankPost", {
  desc = "Highlight yanked text.",
  group = augroup("YankHighlight", { clear = true }),
  pattern = "*",
  callback = function() vim.hl.on_yank({ higroup = "CursorLineNr" }) end,
})

--- ~ Auto cd
autocmd({ "TabEnter", "BufEnter", "BufWinEnter" }, {
  desc = "Automatically change current working directory based on predefined markers.",
  group = augroup("AutoCWD", { clear = true }),
  pattern = "*",
  callback = function(info)
    if info.file == "" or vim.bo[info.buf].bt ~= "" then return end
    local win = vim.api.nvim_get_current_win()
    vim.schedule(function()
      if
        not vim.api.nvim_buf_is_valid(info.buf)
        or not vim.api.nvim_win_is_valid(win)
        or vim.api.nvim_win_get_buf(win) ~= info.buf
      then
        return
      end
      vim.api.nvim_win_call(win, function()
        local Maybe = GRIM.base.monad.maybe
        local cwd = vim.fn.getcwd(0)
        Maybe.iter(
          function(dir) pcall(vim.cmd.cd, dir) end,
          Maybe.filter(function(dir) return dir ~= cwd end, GRIM.fs.root(info.file))
        )
      end)
    end)
  end,
})

--- ~ Close special buffers with `q`
autocmd("FileType", {
  desc = "Close specific buffers with `q`.",
  group = augroup("qCloseSpecialFT", { clear = true }),
  pattern = table.concat({
    "qf",
    "git",
    "lazy",
    "help",
    "fugitive",
    "checkhealth",
    "NeogitStatus",
  }, ","),
  callback = function()
    vim.keymap.set("n", "q", "<C-w>c", {
      buffer = 0,
      desc = "Close current buffer.",
    })
  end,
})

--- ~ GRIM progress: the floats of LSP progress (the module gives its events as data)
if vim.g.vscode == nil then GRIM.effect.subscribe("GRIM.progress", GRIM.progress.subscriptions) end

--- ~ GRIM line: the events that its caches need (the modules give them as data)
if vim.g.vscode == nil then GRIM.effect.subscribe("GRIM.line", GRIM.line.subscriptions) end

--- ~ Apply custom UI highlights
autocmd("ColorScheme", {
  desc = "Apply custom highlights after loading the main colorscheme.",
  group = augroup("CustomHighlights", { clear = true }),
  pattern = "*",
  callback = function()
    local road = require("clrs.road")
    local rb, rp = road.base, road.palette
    local hl = vim.api.nvim_set_hl
    if string.match(vim.g.theme, "^mfd") ~= nil then
      -- UI
      hl(0, "NormalFloat", { link = "Normal" })
      hl(0, "FloatBorder", { link = "Normal" })
      hl(0, "PmenuSel", { cterm = { bold = true }, bold = true, fg = rb.mintCream })
      hl(0, "PmenuMatch", { cterm = { bold = true }, bold = true, fg = rb.lotusYellow })
      hl(0, "CurSearch", { bg = rb.citron, fg = rb.dragonInk, bold = true })
      hl(0, "CursorLineNr", { fg = rb.lotusYellow, bold = true })
      -- Syntax
      hl(0, "Function", { cterm = { bold = true }, bold = true, fg = rp.lotusYellow[500] })
      hl(0, "@function", { cterm = { bold = true }, bold = true, fg = rp.lotusYellow[500] })
      hl(0, "@function.call", { fg = rp.lotusYellow[500] })
      hl(0, "@function.macro", { cterm = { bold = true }, bold = true, fg = rp.lotusYellow[500] })
      hl(0, "@function.builtin", {
        cterm = { bold = true, italic = true },
        bold = true,
        italic = true,
        fg = rp.lotusYellow[500],
      })
      hl(0, "@lsp.type.function", {
        cterm = { bold = true },
        bold = true,
        fg = rp.lotusYellow[500],
      })
      hl(0, "@method", { cterm = { bold = true }, bold = true, fg = rp.lotusYellow[500] })
      hl(0, "@method.call", { fg = rp.lotusYellow[500] })
      hl(0, "@lsp.type.method", { cterm = { bold = true }, bold = true, fg = rp.lotusYellow[500] })
      -- Org
      hl(0, "@org.agenda.scheduled", { fg = rb.citron })
      hl(0, "@org.code", { link = "@string" })
      hl(0, "@org.verbatim", { link = "@type" })
    end
    if string.match(vim.g.theme, "^kintsugi") ~= nil then
      hl(0, "FloatBorder", { fg = rp.mintCream[300] })
    end
    if vim.g.theme == "yugen" then
      -- UI
      hl(0, "Normal", { fg = rb.mintCream, bg = rb.dragonInk })
      hl(0, "NormalNC", { link = "Normal" })
      hl(0, "NormalFloat", { link = "Normal" })
      hl(0, "FloatBorder", { link = "Normal" })
      hl(0, "Cursor", { fg = rb.dragonInk, bg = rb.lotusYellow, bold = true })
      hl(0, "CursorLine", { bg = rp.jet[200] })
      hl(0, "CursorLineNr", { fg = rb.lotusYellow, bold = true })
      hl(0, "SignColumn", { link = "Normal" })
      hl(0, "Search", { bg = rb.raisinBlack, fg = rb.citron })
      hl(0, "CurSearch", { bg = rb.citron, fg = rb.dragonInk, bold = true })
      hl(0, "IncSearch", { bg = rb.raisinBlack, fg = rb.cadetGray })
      hl(0, "MatchParen", { fg = rb.mintCream, bold = true, underline = true })
      hl(0, "WinSeparator", { link = "Normal" })
      hl(0, "TabLineSel", { fg = rb.lotusYellow })
      hl(0, "Visual", { fg = rb.citron, bg = rb.raisinBlack })
      hl(0, "StatusLine", { bg = rb.dragonInk })
      hl(0, "StatusLineNC", { bg = rb.dragonInk })
      hl(0, "StatusLineTerm", { link = "StatusLine" })
      hl(0, "StatusLineTermNC", { link = "StatusLineNC" })
      hl(0, "PmenuSel", { fg = rb.citron, bg = rb.jet, bold = true })
      hl(0, "RenderMarkdownCode", { bg = rb.dragonInk })
      hl(0, "GitSignsCurrentLineBlame", { link = "Comment" })
      hl(0, "LspSignatureActiveParameter", {
        fg = rp.lotusYellow[500],
        bg = rb.dragonInk,
        bold = true,
      })
      hl(0, "ActionPreviewTitle", {
        fg = rp.lotusYellow[500],
        bg = rb.dragonInk,
        bold = true,
      })
      hl(0, "DiagnosticError", { fg = rp.rustyRed[200] })
      -- Syntax
      vim.cmd.highlight({ args = { "Keyword", "cterm=bold", "gui=bold" } })
      hl(0, "@keyword", { bold = true })
      hl(0, "Comment", { fg = rp.dragonInk[800], italic = true })
      hl(0, "Function", { fg = rp.lotusYellow[500] })
      hl(0, "@function", { fg = rp.lotusYellow[500] })
      hl(0, "@function.call", { fg = rp.lotusYellow[500] })
      hl(0, "@function.macro", { fg = rp.lotusYellow[500] })
      hl(0, "@function.builtin", { fg = rp.lotusYellow[500] })
      -- Org
      hl(0, "@org.agenda.scheduled", { fg = rb.citron })
      hl(0, "@org.code", { link = "@string" })
      hl(0, "@org.verbatim", { link = "@type" })
    end
  end,
})
