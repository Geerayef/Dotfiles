return {
  std = "LuaJIT",
  globals = { "vim", "GRIM" },
  allow_defined = true,
  files = { ["lua/grim"] = { max_comment_line_length = false } },
}
