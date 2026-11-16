--- ~ Lsp: the attachment of language servers ------------------------------------------------ ~ ---
---
---`on_attach(keymap)` makes the `on_attach` function of the LSP clients. The keymaps are a
---parameter, so this module does not depend on a global or on `core.keys`.
---
---```lua
---vim.lsp.config("*", { on_attach = GRIM.lsp.on_attach(require("core.keys").LSP) })
---```
---@class GRIM.lsp
local Lsp = {}

local F = require("grim.base.func")

-- Constants ---------------------------------------------------------------------------------------

---The servers that do not get code lenses.
local NO_CODELENS = F.immutable({ markdown_oxide = true })

---Make the `on_attach` function of the LSP clients. It sets the keymaps of the buffer with
---`keymap`, then enables code lenses (except for the servers in `NO_CODELENS`).
---@param keymap fun(client: vim.lsp.Client, bufid: integer)
---@return fun(client: vim.lsp.Client, bufid: integer)
function Lsp.on_attach(keymap)
  return function(client, bufid)
    keymap(client, bufid)
    if NO_CODELENS[client.name] then return end
    vim.lsp.codelens.enable(true, { bufnr = bufid })
  end
end

---@type GRIM.lsp
return F.immutable(Lsp)
