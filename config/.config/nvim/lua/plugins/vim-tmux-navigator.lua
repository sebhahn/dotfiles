return {
  'christoomey/vim-tmux-navigator',
  init = function()
    -- the default mappings also take <C-\>, which toggleterm uses
    vim.g.tmux_navigator_no_mappings = 1
  end,
  keys = {
    { "<C-h>", "<cmd>TmuxNavigateLeft<CR>", desc = "Navigate left" },
    { "<C-j>", "<cmd>TmuxNavigateDown<CR>", desc = "Navigate down" },
    { "<C-k>", "<cmd>TmuxNavigateUp<CR>", desc = "Navigate up" },
    { "<C-l>", "<cmd>TmuxNavigateRight<CR>", desc = "Navigate right" },
  },
}
