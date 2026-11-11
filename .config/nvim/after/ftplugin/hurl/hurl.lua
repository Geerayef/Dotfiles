local path_home = vim.fn.getenv("HOME")
local path_gorl_build =
  vim.fs.joinpath(path_home, "dev", "RepoZ_ConverseFW", "dev", "gorl", "build")
local host = vim.fn.trim(vim.fn.system("ip route | awk '/default/ { print $3 }'"))
local path_filter = vim.fs.joinpath(path_home, ".local", "bin", "qfhurl.awk")

---@param kind string["debug"|"dev"|"release"] # Paramter dev represents Gorl's build kind
---@param installed boolean # Whether to use `gorl` from `$PATH`
local function set_gorl_makeprg(kind, installed)
  local gorl = (installed and "gorl")
    or vim.fs.joinpath(
      path_gorl_build,
      (kind == "dev" and "dev-gorl") or (kind == "debug" and "debug-gorl") or "gorl"
    )
  if vim.fn.executable(gorl) ~= 1 then
    vim.notify(" >>> Not found: Executable `gorl`", vim.log.levels.ERROR)
    return
  end
  vim.opt_local.makeprg = string.format(
    "%s %% -u Developer,isis --host %s -l debug -- --very-verbose 2>&1 \\| awk -f %s",
    gorl,
    host,
    path_filter
  )
end

vim.api.nvim_create_user_command(
  "Gorl",
  ---@param opts vim.api.keyset.create_user_command.command_args
  function(opts)
    local installed = opts.bang or false
    if #opts.fargs > 0 and installed then
      vim.notify(" >>> Invalid: Command parameters.", vim.log.levels.ERROR)
      vim.api.nvim_echo(
        { { "Error: Disallowed use of bang (`!`) combined with parameters." } },
        true,
        { err = true }
      )
      return
    end
    local kind = opts.fargs[1] or "release"
    set_gorl_makeprg(kind, installed)
  end,
  {
    nargs = "?",
    bang = true,
    complete = function() return { "dev", "debug" } end,
    desc = "Set Gorl command to `gorl` (build kind: release) from `$PATH`.",
  }
)

-- Options

vim.opt_local.errorformat = "%f:%l:%c:\\ %m,%-G%.%#"
