vim.g.loaded_node_provider = 0
vim.g.loaded_perl_provider = 0
vim.g.loaded_ruby_provider = 0
vim.g.loaded_python3_provider = 0

local o = vim.opt

o.shell = "fish"
o.shortmess:append("IWSsac")
if vim.fn.executable("rg") == 1 then o.grepprg = "rg --vimgrep -uu --color=never -S --trim --" end

-- ~ File
vim.cmd.syntax("on")
vim.cmd.filetype({ args = { "plugin", "indent", "on" } })
o.fileformats = "unix"
o.fileencoding = "utf-8"
o.undofile = true

-- ~ Edit
o.tabstop = 4
o.softtabstop = -1
o.shiftwidth = 4
o.expandtab = true
o.smarttab = true
o.autoindent = true
o.smartindent = true
o.smartcase = true
o.ignorecase = true
o.wrap = true
o.linebreak = true
o.breakindent = true
o.breakindentopt = "list:-1"
o.textwidth = 80
o.showbreak = "  "
o.complete:append("f,i,kspell")
o.completeopt = "fuzzy,menuone,noselect,noinsert,popup"
o.showfulltag = true
o.virtualedit = "block"

-- ~ UI
o.termguicolors = true
o.background = "dark"
o.number = true
o.relativenumber = true
o.numberwidth = 8
o.cursorline = true
o.cursorlineopt = "both"
o.title = false
o.showtabline = 1
o.laststatus = 3
o.showcmd = false
o.cmdheight = 1
o.showmode = false
o.showmatch = true
o.switchbuf = "usetab,uselast,useopen"
o.signcolumn = "yes"
o.colorcolumn = "80"
o.ruler = false
o.pumblend = 0
o.pumborder = "single"
o.list = true
o.conceallevel = 2
o.guifont = "Ioskeley,Iosevka,IosevkaTerm NFM:h16"
o.linespace = 8
o.winborder = "single"
if vim.g.vscode == nil then
  require("vim._core.ui2").enable({
    enable = true,
    msg = {
      targets = {
        [""] = "cmd",
        confirm = "cmd",
        echo = "cmd",
        echoerr = "pager",
        echomsg = "msg",
        empty = "cmd",
        emsg = "pager",
        wmsg = "msg",
        list_cmd = "pager",
        lua_error = "pager",
        lua_print = "msg",
        progress = "msg",
        quickfix = "msg",
        rpc_error = "pager",
        search_cmd = "msg",
        search_count = "msg",
        shell_cmd = "pager",
        shell_err = "pager",
        shell_out = "pager",
        shell_ret = "pager",
        undo = "msg",
        verbose = "pager",
        wildlist = "cmd",
      },
      -- cmd = { height = 0.5 },
      -- dialog = { height = 0.5 },
      -- msg = { height = 0.4, width = 0.5, timeout = 5000 },
      -- pager = { height = 1 },
    },
  })
end
o.wildmenu = true
o.wildmode = "longest,full,noselect"
o.wildoptions = "pum"
o.wildignore:append({
  ".javac",
  "node_modules",
  "*.pyc",
  ".aux",
  ".out",
  ".toc",
  ".o",
  ".obj",
  ".dll",
  ".exe",
  ".so",
  ".a",
  ".lib",
  ".pyo",
  ".pyd",
  ".swp",
  ".swo",
  ".class",
  ".DS_Store",
  ".git",
  ".hg",
  ".orig",
})

-- ~ Behaviour
o.exrc = true
o.lazyredraw = false
o.updatetime = 100
o.belloff = "all"
o.visualbell = true
o.errorbells = false
o.splitright = true
o.splitbelow = true
o.scroll = 10
o.scrolloff = 4
o.sidescrolloff = 4
o.foldenable = true
o.foldmethod = "marker"
o.inccommand = "split"
o.hlsearch = true
o.incsearch = true
o.mouse = ""
o.sessionoptions = "buffers,curdir,folds,tabpages,localoptions"
o.synmaxcol = 256
o.shada = "!,'256,/16384,:16384,s16,h,r/tmp/,r/private/"
o.suffixesadd:append({ ".java", ".rs" })

-- ~ Chars
local ui = GRIM.static.icon.ui
o.listchars = { tab = ui.angle_right_s .. " ", nbsp = ui.space, trail = ui.dot_s }
o.fillchars = {
  fold = ui.horizontal,
  foldopen = ui.arrow_down,
  foldclose = ui.arrow_right,
  foldsep = " ",
  diff = "╱",
  eob = " ",
}
