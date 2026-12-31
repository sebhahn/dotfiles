local dir = vim.fn.expand("~/.config/fabric/patterns")
if vim.fn.isdirectory(dir) == 0 then
  return
end

local function load_patterns()
  local patterns = {}
  for _, name in ipairs(vim.fn.readdir(dir)) do
    if vim.fn.isdirectory(dir .. "/" .. name) == 1 then
      table.insert(patterns, name)
    end
  end
  table.sort(patterns)
  return patterns
end

local patterns = load_patterns()

local function fabric_selection()
  local start_line = vim.fn.line("v")
  local end_line = vim.fn.line(".")
  if start_line > end_line then
    start_line, end_line = end_line, start_line
  end

  vim.cmd("normal! \27")

  vim.ui.select(patterns, { prompt = "Fabric pattern" }, function(choice)
    if not choice then
      return
    end
    local lines = vim.api.nvim_buf_get_lines(0, start_line - 1, end_line, false)
    local result = vim.system({ "fabric", "--pattern", choice }, { stdin = lines, text = true }):wait()
    if result.code ~= 0 then
      vim.notify("fabric failed: " .. result.stderr, vim.log.levels.ERROR)
      return
    end
    local output = vim.split((result.stdout:gsub("\n$", "")), "\n")
    vim.api.nvim_buf_set_lines(0, start_line - 1, end_line, false, output)
  end)
end

vim.keymap.set("v", "<leader>if", fabric_selection, { desc = "Fabric: rewrite selection" })
