local function layout(width)
  return function()
    require("zen-mode").toggle({ window = { width = width } })
  end
end

return {
  "folke/zen-mode.nvim",
  opts = {
    window = {
      backdrop = 1, -- keep the background color
      options = {
        number = false,
        relativenumber = false,
        signcolumn = "no",
        cursorline = false,
      },
    },
  },
  keys = {
    { "<leader>wcw", layout(100), desc = "Wide (100 columns)" },
    { "<leader>wcW", layout(80), desc = "Narrow (80 columns)" },
  },
}
