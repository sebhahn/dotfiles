-- Settings for prose, and the recorder for the writing-coach Claude skill.
local M = {}

local prose = { "text", "markdown", "quarto", "org", "typst", "tex" }

-- The coach records the paragraph at the cursor (one paragraph per line) to
-- <root>/.writing/trace.jsonl after a pause, and mirrors the whole buffer to
-- <root>/.writing/mirror/. <root> is the nearest parent with a .writing/ dir.
-- Same format as the my-writing-coach Spacemacs layer.
local idle_ms = 20000
local timer = assert(vim.uv.new_timer())
local edited = {} -- buffers changed since their last snapshot
local last_text = {}

local function coach_root(buf)
  local name = vim.api.nvim_buf_get_name(buf)
  return name ~= "" and vim.fs.root(name, ".writing") or nil
end

local function snapshot()
  local buf = vim.api.nvim_get_current_buf()
  local root = coach_root(buf)
  if not (vim.b[buf].writing_coach and root and edited[buf]) then
    return
  end
  local text = vim.trim(vim.api.nvim_get_current_line())
  if text == "" or text == last_text[buf] then
    return
  end
  edited[buf] = nil
  last_text[buf] = text

  local file = assert(vim.fs.relpath(root, vim.api.nvim_buf_get_name(buf)))
  -- unsaved buffer state, so the coach can read the whole section
  local mirror = vim.fs.joinpath(root, ".writing/mirror", file)
  vim.fn.mkdir(vim.fs.dirname(mirror), "p")
  vim.fn.writefile(vim.api.nvim_buf_get_lines(buf, 0, -1, false), mirror)

  local function json(value)
    return vim.json.encode(value, { escape_slash = false })
  end
  local entry = ('{"time":%s,"file":%s,"line":%d,"text":%s}'):format(
    json(os.date("%Y-%m-%dT%H:%M:%S")),
    json(file),
    vim.api.nvim_win_get_cursor(0)[1],
    json(text)
  )
  vim.fn.writefile({ entry }, root .. "/.writing/trace.jsonl", "a")
end

local group = vim.api.nvim_create_augroup("writing", { clear = true })

local function start_coach(buf)
  vim.b[buf].writing_coach = true
  vim.api.nvim_clear_autocmds({ group = group, buffer = buf })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP", "CursorMoved", "CursorMovedI" }, {
    group = group,
    buffer = buf,
    callback = function(ev)
      if vim.startswith(ev.event, "TextChanged") then
        edited[buf] = true
      end
      timer:start(idle_ms, 0, vim.schedule_wrap(snapshot))
    end,
  })
end

function M.toggle_coach()
  local buf = vim.api.nvim_get_current_buf()
  if vim.b[buf].writing_coach then
    vim.b[buf].writing_coach = false
    vim.api.nvim_clear_autocmds({ group = group, buffer = buf })
    vim.notify("Writing coach off")
  elseif coach_root(buf) then
    start_coach(buf)
    vim.notify("Writing coach on")
  else
    vim.notify("writing-coach: no .writing/ folder above this file", vim.log.levels.WARN)
  end
end

vim.api.nvim_create_autocmd("FileType", {
  group = group,
  pattern = prose,
  callback = function(ev)
    if vim.bo[ev.buf].buftype ~= "" then
      return -- LSP hover windows are markdown too
    end
    vim.opt_local.wrap = true
    vim.opt_local.linebreak = true
    vim.opt_local.breakindent = true
    vim.opt_local.spell = true
    vim.opt_local.spelllang = "en,de"

    -- move by screen line, but let counts like 5j use real lines
    for _, key in ipairs({ "j", "k" }) do
      vim.keymap.set({ "n", "x" }, key, function()
        return vim.v.count == 0 and "g" .. key or key
      end, { buffer = ev.buf, expr = true })
    end

    if coach_root(ev.buf) then
      start_coach(ev.buf)
    end
  end,
})

return M
