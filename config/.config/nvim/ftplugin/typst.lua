local function map(lhs, name, desc)
  vim.keymap.set("n", "<localleader>" .. lhs, function()
    require("core.typst")[name]()
  end, { buffer = true, desc = desc })
end

map("cc", "compile", "Compile file")
map("cm", "compile_main", "Compile main file")
map("cp", "compile_and_preview", "Compile and preview")
map("w", "watch", "Toggle watch")
map("p", "preview", "Preview PDF")
map("v", "preview", "Preview PDF")
map("P", "pin_main", "Pin main file")
