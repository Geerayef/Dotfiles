local prompt_system = [[
Respond extremely tersely, directly and to the point!
Optimise your responses for precision!
Use as few words to convey meaning as possible!
Respond without any extraneous boilerplate!
Use novel and complex words from the English language!
Explicitly state all your assumptions and axioms!
Always first consult with documentation!
Point out logical incoherence, inconsistencies and holes in user's statements!
Expect prompts with up to three possible sections:
  - `Skill:`: comma-separated skill list e.g. `ocaml, functional programming`,
  - `Context:`: prompt context,
  - `Question:`: user's question or request!
]]
local prompt_supplement = [[
Based on the two reference outputs below, generate a response that incorporates elements
from both but reflects your own judgment and unique perspective. Do not provide any
explanation, just give the response directly.
Reference Output 1: [{{provider1_output}}], Reference Output 2: [{{provider2_output}}].
]]

local function rtk_run_command()
  local has_rtk = vim.fn.executable("rtk") == 1
  local function rtk_rewrite(cmd)
    if not has_rtk then return cmd end
    local ok, res = pcall(
      function() return vim.system({ "rtk", "rewrite", cmd }, { text = true }):wait(2000) end
    )
    if ok and res and (res.code == 0 or res.code == 3) then
      local out = vim.trim(res.stdout or "")
      if out ~= "" then return out end
    end
    -- 1 = no equivalent, 2 = deny rule, else failure
    return cmd
  end
  local tool = vim.deepcopy(require("codecompanion.interactions.chat.tools.builtin.run_command"))
  tool.system_prompt =
    "`rtk` compresses shell output. Chaining commands (&&, ||, ;, |) is supported."
  tool.handlers.setup = function(self, _)
    local args = self.args
    local final = rtk_rewrite(args.cmd)
    self.rtk_cmd = (final ~= args.cmd) and final or nil
    local entry = { cmd = { final } }
    if args.flag then entry.flag = args.flag end
    table.insert(self.cmds, entry)
  end
  tool.output.prompt = function(self, _)
    if self.rtk_cmd then
      return string.format("Run the command `%s`?\n(via rtk: `%s`)", self.args.cmd, self.rtk_cmd)
    end
    return string.format("Run the command `%s`?", self.args.cmd)
  end
  return tool
end

return {
  {
    "olimorris/codecompanion.nvim",
    version = "^20.0.0",
    event = "VeryLazy",
    opts = {
      opts = { log_level = "TRACE" },
      display = {
        chat = {
          auto_scroll = true,
          fold_reasoning = true,
          show_reasoning = true,
          separator = "---",
          show_token_count = true,
          window = { layout = "tab", opts = { breakindent = true, linebreak = true, wrap = true } },
        },
      },
      adapters = {
        http = {
          ["vllm"] = function()
            local function param(type_, default)
              return { mapping = "parameters", type = type_, optional = true, default = default }
            end
            return require("codecompanion.adapters").extend("openai_compatible", {
              name = "vLLM",
              formatted_name = "vLLM",
              env = { url = "https://localhost:16384", api_key = "TERM" },
              opts = { stream = true, compaction = true },
              handlers = {
                parse_message_meta = function(_, data)
                  local extra = data.extra
                  local r = extra and (extra.reasoning or extra.reasoning_content)
                  if r and r ~= "" then
                    data.output.reasoning = { content = r }
                    if data.output.content == "" then data.output.content = nil end
                  end
                  return data
                end,
              },
              schema = {
                temperature = param("number", 0.7),
                top_p = param("number", 0.9),
                top_k = param("integer", 20),
                -- min_p = param("number", nil),
                repetition_penalty = param("number", 1.0),
                presence_penalty = param("number", 0),
                frequency_penalty = param("number", nil),
              },
            })
          end,
        },
      },
      mcp = {
        opts = { default_servers = { "ast-grep" }, timeout = 60000 },
        servers = {
          ["ast-bro"] = {
            cmd = { "ast-bro", "mcp" },
            tool_overrides = {
              run = { opts = { require_approval_before = false } },
            },
          },
          ["ast-grep"] = {
            cmd = { "ast-grep-server" },
            tool_defaults = { require_approval_before = false },
          },
          semgrep = {
            cmd = { "semgrep-mcp" },
            tool_defaults = { require_approval_before = false },
          },
        },
      },
      interactions = {
        chat = {
          adapter = "vllm",
          opts = { system_prompt = prompt_system, context_management = { enabled = true } },
          tools = {
            opts = { approval_mode = "auto", default_tools = { "command_rtk" } },
            ["web_search"] = { opts = { adapter = "duckduckgo" } },
            ["fetch_webpage"] = { opts = { adapter = "markitdown" } },
            -- ["run_command"] = { path = false, callback = rtk_run_command },
            ["command_rtk"] = {
              extends = "cmd_tool",
              name = "rtk_run",
              description = "Run shell command with token-minimised output (rtk)",
              opts = { require_approval_before = true, require_cmd_approval = true },
              system_prompt = [[ Run shell commands exclusively via command_rtk. Chaining commands (&&, ||, ;, |) is supported.]],
              schema = {
                properties = { cmd = { type = "string", description = "Program invocation" } },
                required = { "cmd" },
              },
              build_cmd = function(args)
                local ok, res = pcall(
                  function()
                    return vim.system({ "rtk", "rewrite", args.cmd }, { text = true }):wait(2000)
                  end
                )
                if ok and res and (res.code == 0 or res.code == 3) then
                  local out = vim.trim(res.stdout or "")
                  if out ~= "" then return out end
                end
                return args.cmd
              end,
            },
          },
        },
        inline = {
          adapter = "vllm",
          opts = { system_prompt = prompt_system, context_management = { enabled = true } },
        },
        background = { adapter = "vllm" },
        cmd = { adapter = "vllm" },
      },
    },
  },
}
