local function render(format)
  return function()
    require("core.project").run("quarto render " .. vim.fn.shellescape(vim.fn.expand("%:p")) .. " --to " .. format)
  end
end

vim.keymap.set("n", "<localleader>rp", render("pdf"), { buffer = true, desc = "Render PDF" })
vim.keymap.set("n", "<localleader>rh", render("html"), { buffer = true, desc = "Render HTML" })
