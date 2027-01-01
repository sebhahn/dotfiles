-- Browse folders with telescope-file-browser.
local M = {}

local function browse(dir)
  require("telescope").extensions.file_browser.file_browser({
    path = dir,
    hidden = true,
    respect_gitignore = false,
    no_ignore = true,
    hide_parent_dir = true, -- <BS> goes up; keeps <Tab> off "../"
    attach_mappings = function(_, map)
      -- complete like spacemacs: enter folder, or fill in file name
      map("i", "<Tab>", function(prompt_bufnr)
        local state = require("telescope.actions.state")
        local entry = state.get_selected_entry()
        if not entry then
          return
        end
        if vim.fn.isdirectory(entry.value) == 1 then
          require("telescope").extensions.file_browser.actions.open_dir(prompt_bufnr)
        else
          state.get_current_picker(prompt_bufnr):set_prompt(vim.fs.basename(entry.value))
        end
      end)
      return true
    end,
  })
end

-- Start in the buffer's directory (also from oil), else in the cwd.
function M.files()
  local dir = vim.fn.expand("%:p:h"):gsub("^oil://", "")
  browse(vim.fn.isdirectory(dir) == 1 and dir or vim.fn.getcwd())
end

-- Pick a directory from zoxide, then browse it.
function M.recent_dirs()
  local result = vim.system({ "zoxide", "query", "--list" }, { text = true }):wait()
  local dirs = vim.split(result.stdout or "", "\n", { trimempty = true })
  vim.ui.select(dirs, { prompt = "Recent directories" }, function(dir)
    if dir then
      browse(dir)
    end
  end)
end

return M
