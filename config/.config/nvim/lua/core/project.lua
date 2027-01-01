-- Projectile-like commands. project.nvim keeps the cwd at the project root.
local M = {}

local commands = {} -- project root -> last compile command
local last_cmd

-- Run a shell command in the compile window.
---@param cmd string
function M.run(cmd)
  if vim.bo.buftype == "" and vim.api.nvim_buf_get_name(0) ~= "" then
    vim.cmd("silent update")
  end
  last_cmd = cmd
  local utils = require("code_runner.utils").new(require("code_runner.options").get())
  utils:runMode(cmd, "compile")
end

-- Close the compile window shortly after a successful run, toggled with
-- <leader>tq. Errors stay visible.
vim.api.nvim_create_autocmd("TermClose", {
  pattern = "*crunner_compile",
  callback = function(ev)
    if vim.v.event.status ~= 0 or vim.g.keep_compile_window then
      return
    end
    vim.notify("Compile finished")
    vim.defer_fn(function()
      -- a new run has replaced the buffer in the meantime
      if not vim.api.nvim_buf_is_valid(ev.buf) then
        return
      end
      for _, win in ipairs(vim.fn.win_findbuf(ev.buf)) do
        pcall(vim.api.nvim_win_close, win, false)
      end
    end, 1000)
  end,
})

-- Ask for the command, offering the project's last one.
function M.compile()
  local root = vim.fn.getcwd()
  local opts = { prompt = "Compile command: ", default = commands[root] or "", completion = "shellcmd" }
  vim.ui.input(opts, function(cmd)
    if cmd and cmd ~= "" then
      commands[root] = cmd
      M.run("cd " .. vim.fn.shellescape(root) .. " && " .. cmd)
    end
  end)
end

-- Run the last command again, where it was started.
function M.recompile()
  if last_cmd then
    M.run(last_cmd)
  else
    M.compile()
  end
end

-- Pick a tab by its project and current file.
function M.select_tab()
  -- build the labels now: once the picker is open, it is the tab's current window
  local labels = {}
  local tabs = vim.api.nvim_list_tabpages()
  for nr, tab in ipairs(tabs) do
    local buf = vim.api.nvim_win_get_buf(vim.api.nvim_tabpage_get_win(tab))
    local file = vim.fs.basename(vim.api.nvim_buf_get_name(buf))
    labels[tab] = ("%d %s: %s"):format(nr, vim.fs.basename(vim.fn.getcwd(-1, nr)), file ~= "" and file or "[No Name]")
  end
  vim.ui.select(tabs, {
    prompt = "Tabs",
    format_item = function(tab)
      return labels[tab]
    end,
  }, function(tab)
    if tab then
      vim.api.nvim_set_current_tabpage(tab)
    end
  end)
end

-- Close the project's file buffers; asks about unsaved ones.
function M.kill_buffers()
  local root = vim.fn.getcwd() .. "/"
  for _, buf in ipairs(vim.api.nvim_list_bufs()) do
    if vim.bo[buf].buflisted and vim.bo[buf].buftype == "" and vim.startswith(vim.api.nvim_buf_get_name(buf), root) then
      vim.cmd("confirm bdelete " .. buf)
    end
  end
end

return M
