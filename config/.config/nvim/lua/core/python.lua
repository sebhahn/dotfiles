-- One place that decides which Python a file uses, following uv's order:
-- the nearest .venv, then an activated venv.
local M = {}

-- Directory of the current file, or the cwd for non-file buffers.
local function current_dir()
  local name = vim.api.nvim_buf_get_name(0)
  if vim.bo.buftype ~= "" or name == "" then
    return vim.fn.getcwd()
  end
  return vim.fs.dirname(name)
end

---@param dir string
---@return string? venv directory
function M.venv(dir)
  local root = vim.fs.root(dir, function(name, path)
    return name == ".venv" and vim.uv.fs_stat(path .. "/.venv/bin/python") ~= nil
  end)
  return root and root .. "/.venv" or vim.env.VIRTUAL_ENV
end

---@param dir string
---@return string? interpreter, nil when there is no venv
function M.python(dir)
  local venv = M.venv(dir)
  return venv and venv .. "/bin/python"
end

-- Interpreter uv would pick for a project without a venv (requires-python,
-- .python-version). Blocks briefly; never downloads.
---@param dir string
---@return string?
function M.uv_find(dir)
  if vim.fn.executable("uv") == 0 or not vim.fs.root(dir, { "pyproject.toml", ".python-version" }) then
    return
  end
  local result = vim.system({ "uv", "python", "find" }, { cwd = dir, text = true }):wait(2000)
  return result.code == 0 and vim.trim(result.stdout) or nil
end

-- The project's own ruff if it has one, otherwise the one on PATH (mason).
---@param dir string? defaults to the current file's directory
---@return string
function M.ruff(dir)
  local venv = M.venv(dir or current_dir())
  local ruff = venv and venv .. "/bin/ruff"
  return ruff and vim.uv.fs_stat(ruff) and ruff or "ruff"
end

-- Shell command running `args` through uv for the current file's project.
---@param args string
---@return string cmd, boolean in_project
function M.uv_run(args)
  local dir = current_dir()
  local project = vim.fs.root(dir, { "uv.lock", "pyproject.toml" })
  if project then
    return "uv run --project " .. vim.fn.shellescape(project) .. " " .. args, true
  end
  local venv = M.venv(dir)
  if venv then
    return "VIRTUAL_ENV=" .. vim.fn.shellescape(venv) .. " uv run --no-project " .. args, false
  end
  -- without a venv or a pinned version, use the system python3 instead of uv's newest
  local pin = vim.fs.root(dir, ".python-version") and "" or "--python " .. vim.fn.exepath("python3") .. " "
  return "uv run --no-project " .. pin .. args, false
end

return M
