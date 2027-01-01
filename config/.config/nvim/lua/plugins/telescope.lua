return {
	{ "nvim-telescope/telescope-ui-select.nvim" },
	{ "nvim-telescope/telescope-file-browser.nvim" },
	{
		"nvim-telescope/telescope.nvim",
		dependencies = {
      "nvim-lua/plenary.nvim",
      { "nvim-telescope/telescope-fzf-native.nvim", build = "make" },
      "nvim-tree/nvim-web-devicons",
      "ahmedkhalf/project.nvim",
    },
		config = function()

      -- project.nvim calls the deprecated vim.lsp.buf_get_clients();
      -- replace it with the documented equivalent to silence the warning.
      vim.lsp.buf_get_clients = function()
        return vim.lsp.get_clients({ bufnr = 0 })
      end

      require("project_nvim").setup({
        detection_methods = { "pattern", "lsp" },
        patterns = { ".git", ".projectile", "pyproject.toml", ".venv", "setup.py", "Makefile", ".svn", ".hg" },
        silent_chdir = true,
        scope_chdir = "tab", -- each tab has its own project
        show_hidden = true,
      })

      -- ~/.venv makes the home directory look like a project; ignore it
      local project = require("project_nvim.project")
      local get_project_root = project.get_project_root
      project.get_project_root = function()
        local root, method = get_project_root()
        if root ~= vim.env.HOME then
          return root, method
        end
      end

      local telescope = require("telescope")
      local actions = require("telescope.actions")

      telescope.setup({
          -- ivy: panel at the bottom, prompt above the list, best match first
          defaults = require("telescope.themes").get_ivy({
            path_display = {"smart"},
            preview = {
              treesitter = false,
            },
            mappings = {
              i = {
                ["<C-u>"] = false, -- clear the prompt instead of scrolling the preview
                ["<M-p>"] = require("telescope.actions.layout").toggle_preview,
                ["<Esc>"] = actions.close, -- skip telescope's normal mode
                ["<C-k>"] = actions.move_selection_previous,
                ["<C-j>"] = actions.move_selection_next,
                ["<C-q>"] = actions.send_selected_to_qflist + actions.open_qflist,
              },
            },
            -- telescope's defaults, plus hidden files and trimmed indentation
            vimgrep_arguments = {
              "rg",
              "--color=never",
              "--no-heading",
              "--with-filename",
              "--line-number",
              "--column",
              "--smart-case",
              "--hidden",
              "--glob=!.git",
              "--trim",
            },
          }),
          pickers = {
            buffers = {
              mappings = {
                i = { ["<C-d>"] = actions.delete_buffer },
              },
            },
            find_files = {
              find_command = { "rg", "--files", "--hidden", "-g", "!.git" },
            },
          },
      })

      telescope.load_extension("fzf")
      telescope.load_extension("ui-select")
      telescope.load_extension("projects")
      telescope.load_extension("file_browser")
    end,
	},
}
