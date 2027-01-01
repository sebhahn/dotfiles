return {
  "folke/which-key.nvim",
  event = "VeryLazy",
  dependencies = {
    "echasnovski/mini.icons",
  },
  init = function()
    vim.o.timeout = true
    vim.o.timeoutlen = 500
  end,

  config = function()
    local wk = require("which-key")

    wk.add({
      { "<leader><leader>", "<cmd>Telescope commands<CR>", desc = "Commands" },
      { "<leader><Tab>", "<cmd>buffer #<CR>", desc = "Last buffer" },
      { "<leader>/", "<cmd>Telescope live_grep<CR>", desc = "Search project" },
      { "<leader>*", "<cmd>Telescope grep_string<CR>", desc = "Search word in project", mode = { "n", "x" } },
      { "<leader>'", "<cmd>lua _SHELL_TOGGLE()<CR>", desc = "Shell" },

      { "<leader>a", group = "applications" },
      { "<leader>aa", "<cmd>Alpha<CR>", desc = "Alpha" },
      { "<leader>al", "<cmd>Lazy<CR>", desc = "Lazy" },
      { "<leader>am", "<cmd>Mason<CR>", desc = "Mason" },

      { "<leader>b", group = "buffer" },
      { "<leader>bb", "<cmd>Neotree buffers reveal float<CR>", desc = "Select buffer" },
      { "<leader>bd", "<cmd>bdelete<CR>", desc = "Kill buffer" },
      { "<leader>bf", "<cmd>Telescope buffers<CR>", desc = "Find buffers" },
      { "<leader>bn", "<cmd>bnext<CR>", desc = "Next buffer" },
      { "<leader>bp", "<cmd>bprevious<CR>", desc = "Previous buffer" },

      { "<leader>c", group = "compile/comment" },
      { "<leader>cc", "<cmd>lua require('core.project').compile()<CR>", desc = "Compile project" },
      { "<leader>cr", "<cmd>lua require('core.project').recompile()<CR>", desc = "Recompile" },

      { "<leader>e", group = "explorer" },
      { "<leader>ec", "<cmd>Neotree close<CR>", desc = "Neo-tree close" },
      { "<leader>ee", "<cmd>Neotree toggle<CR>", desc = "Neo-tree toggle" },
      { "<leader>ef", "<cmd>Neotree reveal<CR>", desc = "Neo-tree reveal file" },
      { "<leader>eg", "<cmd>Neotree git_status<CR>", desc = "Neo-tree git status" },

      { "<leader>f", group = "files" },
      {
        "<leader>fc",
        "<cmd>Telescope grep_string<CR>",
        desc = "Find string under cursor in cwd",
      },
      {
        "<leader>fd",
        "<cmd>lua require('telescope.builtin').find_files({ cwd = require('telescope.utils').buffer_dir() })<CR>",
        desc = "Find files in cwd",
      },
      {
        "<leader>ff",
        "<cmd>lua require('core.browse').files()<CR>",
        desc = "Browse files",
      },
      {
        "<leader>fg",
        "<cmd>Telescope live_grep<CR>",
        desc = "Find text pattern in files",
      },
      {
        "<leader>fh",
        "<cmd>lua require('telescope.builtin').help_tags()<CR>",
        desc = "Help tags",
      },

      { "<leader>fr", "<cmd>Telescope oldfiles<CR>", desc = "Recent files" },
      {
        "<leader>fy",
        '<cmd>let @+ = expand("%:t")<CR>',
        desc = "Yank filename",
      },
      {
        "<leader>fY",
        '<cmd>let @+ = expand("%:p")<CR>',
        desc = "Yank full path",
      },
      { "<leader>fs", "<cmd>w!<CR>", desc = "Save" },

      {
        "<leader>fz",
        "<cmd>Telescope find_files<CR>",
        desc = "Find files",
      },

      { "<leader>g", group = "git/version-control" },
      { "<leader>gb", desc = "Blame line (gitsigns)" },
      { "<leader>gB", desc = "Toggle line blame (gitsigns)" },
      { "<leader>gg", "<cmd>lua _LAZYGIT_TOGGLE()<CR>", desc = "lazygit" },
      { "<leader>gm", "<cmd>Telescope git_commits<CR>", desc = "git commits" },
      { "<leader>gt", "<cmd>Telescope git_status<CR>", desc = "git status" },

      { "<leader>h", group = "harpoon" },
      { "<leader>h1", "<cmd>lua require('harpoon.ui').nav_file(1)<CR>", desc = "file 1" },
      { "<leader>h2", "<cmd>lua require('harpoon.ui').nav_file(2)<CR>", desc = "file 2" },
      { "<leader>h3", "<cmd>lua require('harpoon.ui').nav_file(3)<CR>", desc = "file 3" },
      { "<leader>h4", "<cmd>lua require('harpoon.ui').nav_file(4)<CR>", desc = "file 4" },
      { "<leader>h5", "<cmd>lua require('harpoon.ui').nav_file(5)<CR>", desc = "file 5" },
      { "<leader>h6", "<cmd>lua require('harpoon.ui').nav_file(6)<CR>", desc = "file 6" },
      { "<leader>h7", "<cmd>lua require('harpoon.ui').nav_file(7)<CR>", desc = "file 7" },
      { "<leader>h8", "<cmd>lua require('harpoon.ui').nav_file(8)<CR>", desc = "file 8" },
      { "<leader>h9", "<cmd>lua require('harpoon.ui').nav_file(9)<CR>", desc = "file 9" },
      {
        "<leader>ha",
        "<cmd>lua require('harpoon.mark').add_file()<CR>",
        desc = "add file",
      },
      {
        "<leader>hh",
        "<cmd>lua require('harpoon.ui').toggle_quick_menu()<CR>",
        desc = "menu",
      },
      {
        "<leader>hj",
        "<cmd>lua require('harpoon.ui').nav_prev()<CR>",
        desc = "prev file",
      },
      {
        "<leader>hk",
        "<cmd>lua require('harpoon.ui').nav_next()<CR>",
        desc = "next file",
      },
      {
        "<leader>ht",
        "<cmd>lua require('harpoon.term').gotoTerminal(1)<CR>",
        desc = "term 1",
      },

      { "<leader>H", group = "help" },
      { "<leader>Hc", "<cmd>Telescope commands<CR>", desc = "Commands" },
      { "<leader>Hh", "<cmd>Telescope help_tags<CR>", desc = "Find help" },
      { "<leader>Hk", "<cmd>Telescope keymaps<CR>", desc = "Keymaps" },
      { "<leader>Hm", "<cmd>Telescope man_pages<CR>", desc = "Man pages" },
      { "<leader>Hr", "<cmd>Telescope registers<CR>", desc = "Registers" },

      { "<leader>j", group = "jump" },
      { "<leader>jd", "<cmd>lua require('core.browse').recent_dirs()<CR>", desc = "Recent directories" },

      { "<leader>l", group = "layouts (tabs)" },
      { "<leader>l1", "1gt", desc = "Tab 1" },
      { "<leader>l2", "2gt", desc = "Tab 2" },
      { "<leader>l3", "3gt", desc = "Tab 3" },
      { "<leader>l4", "4gt", desc = "Tab 4" },
      { "<leader>l5", "5gt", desc = "Tab 5" },
      { "<leader>l6", "6gt", desc = "Tab 6" },
      { "<leader>l7", "7gt", desc = "Tab 7" },
      { "<leader>l8", "8gt", desc = "Tab 8" },
      { "<leader>l9", "9gt", desc = "Tab 9" },
      { "<leader>ld", "<cmd>tabclose<CR>", desc = "Close tab" },
      { "<leader>ll", "<cmd>lua require('core.project').select_tab()<CR>", desc = "Select tab" },
      { "<leader>ln", "<cmd>tabnew<CR>", desc = "New tab" },

      { "<leader>m", group = "lsp" },
      { "<leader>ma", "<cmd>lua vim.lsp.buf.code_action()<cr>", desc = "code action" },
      { "<leader>md", "<cmd>lua vim.lsp.buf.definition()<cr>", desc = "definition" },
      { "<leader>mf", "<cmd>lua require('conform').format({ async = true, lsp_format = 'fallback' })<cr>", desc = "format" },
      { "<leader>mk", "<cmd>lua vim.lsp.buf.hover()<cr>", desc = "hover" },
      { "<leader>mr", "<cmd>lua vim.lsp.buf.references()<cr>", desc = "references" },
      { "<leader>mn", "<cmd>lua vim.lsp.buf.rename()<cr>", desc = "rename" },
      { "<leader>ms", "<cmd>Telescope lsp_document_symbols<cr>", desc = "document symbols" },
      { "<leader>mS", "<cmd>Telescope lsp_dynamic_workspace_symbols<cr>", desc = "workspace symbols" },
      { "<leader>mh", "<cmd>lua vim.lsp.buf.signature_help()<cr>", desc = "signature help" },

      { "<leader>n", group = "neotest" },
      { "<leader>nr", "<cmd>lua require('neotest').run.run()<CR>", desc = "run nearest" },
      { "<leader>nf", "<cmd>lua require('neotest').run.run(vim.fn.expand('%'))<CR>", desc = "run file" },
      { "<leader>nl", "<cmd>lua require('neotest').run.run_last()<CR>", desc = "run last" },
      { "<leader>ns", "<cmd>lua require('neotest').run.run({ suite = true })<CR>", desc = "run suite" },
      { "<leader>no", "<cmd>lua require('neotest').output.open({ enter = true })<CR>", desc = "output" },
      { "<leader>nS", "<cmd>lua require('neotest').summary.toggle()<CR>", desc = "summary" },
      { "<leader>nw", "<cmd>lua require('neotest').watch.toggle(vim.fn.expand('%'))<CR>", desc = "watch file" },

      { "<leader>o", group = "org" },
      {
        "<leader>oa",
        "<cmd>lua require('orgmode').action('agenda.prompt')<CR>",
        desc = "agenda",
      },
      {
        "<leader>oc",
        "<cmd>lua require('orgmode').action('capture.prompt')<CR>",
        desc = "capture",
      },
      {
        "<leader>oo",
        "<cmd>lua require('orgmode').action('agenda.prompt')<CR>",
        desc = "agenda",
      },

      { "<leader>p", group = "project" },
      { "<leader>pb", "<cmd>Telescope buffers cwd_only=true<CR>", desc = "Project buffers" },
      { "<leader>pc", "<cmd>lua require('core.project').compile()<CR>", desc = "Compile project" },
      { "<leader>pD", "<cmd>lua require('oil').open(vim.fn.getcwd())<CR>", desc = "Open project root" },
      { "<leader>pk", "<cmd>lua require('core.project').kill_buffers()<CR>", desc = "Kill project buffers" },
      { "<leader>pr", "<cmd>Telescope oldfiles cwd_only=true<CR>", desc = "Recent project files" },
      {
        "<leader>pf",
        "<cmd>Telescope find_files<CR>",
        desc = "Find files",
      },
      {
        "<leader>pp",
        "<cmd>lua require('telescope').extensions.projects.projects{}<CR>",
        desc = "display",
      },

      { "<leader>q", group = "quit" },
      { "<leader>qq", "<cmd>wqall!<cr>", desc = "quit" },

      { "<leader>Q", group = "quickfix" },
      { "<leader>Qc", "<cmd>cclose<CR>", desc = "Close quickfix list" },
      { "<leader>Qf", "<cmd>cfirst<CR>", desc = "Jump to first item" },
      { "<leader>Ql", "<cmd>clast<CR>", desc = "Jump to last item" },
      { "<leader>Qn", "<cmd>cnext<CR>", desc = "Jump to next item" },
      { "<leader>Qo", "<cmd>copen<CR>", desc = "Open quickfix list" },
      { "<leader>Qp", "<cmd>cprev<CR>", desc = "Jump to previous item" },

      { "<leader>r", group = "run" },
      { "<leader>rc", "<cmd>RunClose<CR>", desc = "Run close" },
      { "<leader>rf", "<cmd>RunFile<CR>", desc = "Run file" },
      { "<leader>rl", "<cmd>lua require('lint').try_lint()<CR>", desc = "Lint file" },
      { "<leader>rm", "<cmd>CRFiletype<CR>", desc = "CRFiletype" },
      { "<leader>rn", "<cmd>CRProjects<CR>", desc = "CRProjects" },
      { "<leader>rp", "<cmd>RunProject<CR>", desc = "Run project" },
      { "<leader>rr", "<cmd>RunCode<CR>", desc = "Run code" },
      { "<leader>rt", "<cmd>RunFile tab<CR>", desc = "Run file tab" },

      { "<leader>s", group = "search" },
      {
        "<leader>sb",
        "<cmd>Telescope current_buffer_fuzzy_find<CR>",
        desc = "Find in current buffer",
      },
      { "<leader>sl", "<cmd>Telescope resume<CR>", desc = "Resume last search" },
      { "<leader>sm", "<cmd>Telescope marks<CR>", desc = "Telescope bookmarks" },

      -- s = {
      --   name = "Search",
      --   b = { "<cmd>Telescope git_branches<cr>", "Checkout branch" },
      --   c = { "<cmd>Telescope colorscheme<cr>", "Colorscheme" },
      --   h = { "<cmd>Telescope help_tags<cr>", "Find Help" },
      --   M = { "<cmd>Telescope man_pages<cr>", "Man Pages" },
      --   r = { "<cmd>Telescope oldfiles<cr>", "Open Recent File" },
      --   R = { "<cmd>Telescope registers<cr>", "Registers" },
      --   k = { "<cmd>Telescope keymaps<cr>", "Keymaps" },
      --   C = { "<cmd>Telescope commands<cr>", "Commands" },
      -- },

      { "<leader>t", group = "terminal/toggle" },
      { "<leader>t.", "<cmd>lua require('core.writing').toggle_coach()<CR>", desc = "Toggle writing coach" },
      {
        "<leader>tq",
        function()
          vim.g.keep_compile_window = not vim.g.keep_compile_window
          vim.notify("Close compile window on success " .. (vim.g.keep_compile_window and "off" or "on"))
        end,
        desc = "Toggle compile auto-close",
      },
      { "<leader>tf", "<cmd>ToggleTerm direction=float<CR>", desc = "Float" },
      { "<leader>tc", "<cmd>lua _NCDU_TOGGLE()<CR>", desc = "ncdu" },
      { "<leader>ti", "<cmd>lua _IPYTHON_TOGGLE()<CR>", desc = "ipython" },
      { "<leader>tp", "<cmd>lua _PYTHON_TOGGLE()<CR>", desc = "Python" },
      { "<leader>ts", "<cmd>lua _SHELL_TOGGLE()<CR>", desc = "shell" },
      { "<leader>tg", "<cmd>lua _LAZYGIT_TOGGLE()<CR>", desc = "lazygit" },
      { "<leader>tt", "<cmd>lua _HTOP_TOGGLE()<CR>", desc = "btop" },
      {
        "<leader>th",
        "<cmd>ToggleTerm size=10 direction=horizontal<CR>",
        desc = "Horizontal",
      },
      {
        "<leader>tv",
        "<cmd>ToggleTerm size=80 direction=vertical<CR>",
        desc = "Vertical",
      },

      { "<leader>T", group = "toggle/themes" },
      { "<leader>Tc", "<cmd>Telescope colorscheme<CR>", desc = "colorscheme" },
      {
        "<leader>Tf",
        function()
          vim.g.disable_autoformat = not vim.g.disable_autoformat
          vim.notify("Format on save " .. (vim.g.disable_autoformat and "off" or "on"))
        end,
        desc = "toggle-format-on-save",
      },
      { "<leader>Tn", "<cmd>set nu!<CR>", desc = "toggle-line-number" },
      { "<leader>Tr", "<cmd>set rnu!<CR>", desc = "toggle-relative-number" },

      { "<leader>w", group = "windows" },
      {
        "<leader>w.",
        function()
          wk.show({ keys = "<leader>w", loop = true })
        end,
        desc = "Window mode (repeat keys, Esc ends)",
      },
      { "<leader>wc", group = "centered layout" },
      { "<leader>wR", "<C-w>r", desc = "Rotate window backward" },
      { "<leader>wd", "<cmd>close<CR>", desc = "Close current split" },
      { "<leader>we", "<C-w>=", desc = "Make splits equal size" },
      { "<leader>wh", "<C-w>h", desc = "Window left" },
      { "<leader>wj", "<C-w>j", desc = "Window down" },
      { "<leader>wk", "<C-w>k", desc = "Window up" },
      { "<leader>wl", "<C-w>l", desc = "Window right" },
      { "<leader>wH", "<cmd>vertical resize +5<CR>", desc = "Split windows width bigger" },
      { "<leader>wJ", "<C-w>+", desc = "Split windows height taller" },
      { "<leader>wK", "<C-w>-", desc = "Split windows height shorter" },
      { "<leader>wL", "<cmd>vertical resize -5<CR>", desc = "Split windows width smaller" },
      { "<leader>wm", "<cmd>MaximizerToggle<CR>", desc = "Maximize window" },
      { "<leader>wr", "<C-w><C-r>", desc = "Rotate window forward" },
      { "<leader>ws", "<C-w>s", desc = "Split window horizontally" },
      { "<leader>wv", "<C-w>v", desc = "Split window vertically" },
      { "<leader>w/", "<C-w>v", desc = "Split window vertically" },
      { "<leader>w-", "<C-w>s", desc = "Split window horizontally" },
      { "<leader>ww", "<C-w>w", desc = "Other window" },

      { "<leader>x", group = "trouble" },
      { "<leader>xx", "<cmd>Trouble diagnostics toggle<CR>", desc = "Open/close trouble list" },
      {
        "<leader>xd",
        "<cmd>Trouble diagnostics toggle filter.buf=0<CR>",
        desc = "Open trouble document diagnostics",
      },
      {
        "<leader>xq",
        "<cmd>Trouble qflist toggle<CR>",
        desc = "Open trouble quickfix list",
      },
      {
        "<leader>xl",
        "<cmd>Trouble loclist toggle<CR>",
        desc = "Open trouble location list",
      },
      { "<leader>xt", "<cmd>Trouble todo<CR>", desc = "Open todos in trouble" },
    })

    wk.setup({
      triggers = {
        { "<auto>", mode = "nxsot" }, -- default plus terminal mode
      },
    })
  end,
}
