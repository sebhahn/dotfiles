-- Compile, watch and preview Typst files.
local M = {}

-- The project's main file, from the same .dir-locals.el that Emacs uses:
-- ((typst-ts-mode . ((my-typst-main-file . "main.typ"))))
---@return string?
local function main_file()
  local root = vim.fs.root(0, ".dir-locals.el")
  if not root then
    return
  end
  local text = table.concat(vim.fn.readfile(root .. "/.dir-locals.el"), "\n")
  local main = text:match('my%-typst%-main%-file%s+%.%s+"([^"]+)"')
  return main and root .. "/" .. main
end

-- The main file if set, else the current file.
local function target()
  return main_file() or vim.api.nvim_buf_get_name(0)
end

local function open_pdf(file)
  local pdf = file:gsub("%.typ$", ".pdf")
  if not vim.uv.fs_stat(pdf) then
    vim.notify("Not compiled yet: " .. pdf, vim.log.levels.WARN)
    return
  end
  vim.system({ "evince", pdf }, { detach = true })
end

local function compile(file, on_success)
  vim.cmd("silent update")
  local dir = vim.fs.dirname(file)
  local cmd = { "typst", "compile", "--diagnostic-format", "short", vim.fs.basename(file) }
  vim.system(cmd, { cwd = dir, text = true }, vim.schedule_wrap(function(result)
    if result.code == 0 then
      vim.cmd("cclose")
      vim.notify("Compiled " .. vim.fs.basename(file))
      if on_success then
        on_success()
      end
      return
    end
    -- typst prints paths relative to its cwd
    local items = {}
    for line in vim.gsplit(result.stderr, "\n", { trimempty = true }) do
      local path, lnum, col, kind, msg = line:match("^(.-):(%d+):(%d+): (%a+): (.*)")
      if path then
        table.insert(items, {
          filename = vim.fs.normalize(vim.fs.joinpath(dir, path)),
          lnum = tonumber(lnum),
          col = tonumber(col),
          type = kind:sub(1, 1):upper(),
          text = msg,
        })
      else
        table.insert(items, { text = line })
      end
    end
    vim.fn.setqflist({}, " ", { title = "typst compile", items = items })
    vim.cmd("botright copen")
  end))
end

function M.compile()
  compile(vim.api.nvim_buf_get_name(0))
end

function M.compile_main()
  local main = main_file()
  if not main then
    vim.notify("my-typst-main-file is not set for this project", vim.log.levels.WARN)
    return
  end
  compile(main)
end

function M.compile_and_preview()
  local file = target()
  compile(file, function()
    open_pdf(file)
  end)
end

function M.preview()
  open_pdf(target())
end

local watchers = {}

function M.watch()
  local file = target()
  local name = vim.fs.basename(file)
  if watchers[file] then
    watchers[file]:kill("sigterm")
    return
  end
  -- errors show up as tinymist diagnostics
  watchers[file] = vim.system({ "typst", "watch", name }, { cwd = vim.fs.dirname(file) }, vim.schedule_wrap(function()
    watchers[file] = nil
    vim.notify("Stopped watching " .. name)
  end))
  vim.notify("Watching " .. name)
end

vim.api.nvim_create_autocmd("VimLeavePre", {
  callback = function()
    for _, watcher in pairs(watchers) do
      watcher:kill("sigterm")
    end
  end,
})

-- Pin tinymist to the main file, so included files see its bibliography and
-- bindings.
function M.pin_main()
  local main = main_file()
  local client = vim.lsp.get_clients({ bufnr = 0, name = "tinymist" })[1]
  if main and client then
    client:exec_cmd({ title = "Pin main", command = "tinymist.pinMain", arguments = { main } })
  end
end

return M
