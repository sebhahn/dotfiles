-- Projectile-like commands. project.nvim keeps the cwd at the project root.
local M = {}

local commands = {} -- project root -> last compile command
local last_root

local function run(root)
  if vim.bo.buftype == "" and vim.api.nvim_buf_get_name(0) ~= "" then
    vim.cmd("silent update")
  end
  last_root = root
  local utils = require("code_runner.utils").new(require("code_runner.options").get())
  utils:runMode("cd " .. vim.fn.shellescape(root) .. " && " .. commands[root], "compile")
end

-- Ask for the command, offering the project's last one.
function M.compile()
  local root = vim.fn.getcwd()
  local opts = { prompt = "Compile command: ", default = commands[root] or "", completion = "shellcmd" }
  vim.ui.input(opts, function(cmd)
    if cmd and cmd ~= "" then
      commands[root] = cmd
      run(root)
    end
  end)
end

-- Run the last command again, in the project it was started in.
function M.recompile()
  if last_root then
    run(last_root)
  else
    M.compile()
  end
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
