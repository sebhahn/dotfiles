return {
	"akinsho/toggleterm.nvim",
	version = "*",
	config = function()
		local toggleterm = require("toggleterm")
		toggleterm.setup({
			size = 20,
			open_mapping = [[<c-\>]],
			hide_numbers = true,
			shade_filetypes = {},
			shade_terminals = true,
			shading_factor = 2,
			start_in_insert = true,
			insert_mappings = true,
			persist_size = true,
			direction = "float",
			close_on_exit = true,
			shell = "zsh",
			float_opts = {
				border = "curved",
				winblend = 0,
				highlights = {
					border = "Normal",
					background = "Normal",
				},
			},
		})

		function _G.set_terminal_keymaps()
			-- full-screen programs need these keys themselves
			local name = vim.api.nvim_buf_get_name(0)
			for _, cmd in ipairs({ "lazygit", "btop", "ncdu" }) do
				if name:match("//%d+:" .. cmd) then
					return
				end
			end
			local opts = { noremap = true }
			vim.api.nvim_buf_set_keymap(0, "t", "<esc>", [[<C-\><C-n>]], opts)
			vim.api.nvim_buf_set_keymap(0, "t", "jk", [[<C-\><C-n>]], opts)
			vim.api.nvim_buf_set_keymap(0, "t", "<C-h>", [[<C-\><C-n><C-W>h]], opts)
			vim.api.nvim_buf_set_keymap(0, "t", "<C-j>", [[<C-\><C-n><C-W>j]], opts)
			vim.api.nvim_buf_set_keymap(0, "t", "<C-k>", [[<C-\><C-n><C-W>k]], opts)
			vim.api.nvim_buf_set_keymap(0, "t", "<C-l>", [[<C-\><C-n><C-W>l]], opts)
		end

		vim.cmd("autocmd! TermOpen term://* lua set_terminal_keymaps()")
		local Terminal = require("toggleterm.terminal").Terminal

		-- One terminal per project, so each REPL runs that project's Python.
		local function repl(args, opts)
			local terms = {}
			local function get()
				local cmd = require("core.python").uv_run(args)
				terms[cmd] = terms[cmd] or Terminal:new(vim.tbl_extend("force", { cmd = cmd, hidden = true }, opts))
				return terms[cmd]
			end
			local function toggle()
				for _, term in pairs(terms) do
					if term:is_open() then
						return term:close()
					end
				end
				get():open()
			end
			return get, toggle
		end

		local _, toggle_python = repl("python3", {})

		function _PYTHON_TOGGLE()
			toggle_python()
		end

		local htop = Terminal:new({ cmd = "btop", hidden = true })

		function _HTOP_TOGGLE()
			htop:toggle()
		end

		local ncdu = Terminal:new({ cmd = "ncdu", hidden = true })

		function _NCDU_TOGGLE()
			ncdu:toggle()
		end

		local lazygit = Terminal:new({ cmd = "lazygit", hidden = true, direction = "float", dir = "git_dir" })

		function _LAZYGIT_TOGGLE()
			lazygit:toggle()
		end

		-- --with: use the project's Python even if ipython isn't one of its dependencies
		local get_ipython, toggle_ipython = repl("--with ipython ipython", { direction = "horizontal" })

		function _IPYTHON_TOGGLE()
			toggle_ipython()
		end

		-- Run the current file in the persistent ipython REPL (Spyder-style
		-- "Run File"), keeping the namespace alive between runs.
		function _RUN_FILE_IN_REPL()
			local file = vim.fn.expand("%:p")
			local ipython = get_ipython()
			local was_open = ipython:is_open()
			if not was_open then
				ipython:open()
			end
			ipython:send('%run "' .. file .. '"', was_open)
		end

		-- Send the selected lines to the same REPL, as one bracketed paste so
		-- ipython takes them as a single cell.
		local function send_selection()
			local first, last = vim.fn.line("v"), vim.fn.line(".")
			if first > last then
				first, last = last, first
			end
			local lines = vim.api.nvim_buf_get_lines(0, first - 1, last, false)
			vim.cmd("normal! \27")
			local text = vim.text.indent(0, table.concat(lines, "\n"))
			local ipython = get_ipython()
			if not ipython:is_open() then
				ipython:open()
			end
			-- the trailing newline closes an indented block
			ipython:send("\27[200~" .. text .. "\n\27[201~", true)
		end

		vim.api.nvim_create_autocmd("FileType", {
			pattern = "python",
			callback = function()
				vim.keymap.set("x", "<localleader>sr", send_selection, { buffer = true, desc = "Send lines to REPL" })
				vim.keymap.set("n", "<localleader>cr", "<cmd>lua _RUN_FILE_IN_REPL()<CR>", { buffer = true, desc = "Run file in REPL" })
			end,
		})

		local shell = Terminal:new({ cmd = "zsh", hidden = true, direction = "float" })

		function _SHELL_TOGGLE()
			shell:toggle()
		end

	-- 		["t"] = "+terminal",
	-- 		["tt"] = { "<cmd>lua _HTOP_TOGGLE()<cr>", "Htop" },
	-- 		["tp"] = { "<cmd>lua _PYTHON_TOGGLE()<cr>", "Python" },
	-- 		["tf"] = { "<cmd>ToggleTerm direction=float<cr>", "Float" },
	-- 		["th"] = { "<cmd>ToggleTerm size=10 direction=horizontal<cr>", "Horizontal" }, -- Horizontal Terminal,
	-- 		["tv"] = { "<cmd>ToggleTerm size=80 direction=vertical<cr>", "Vertical" }, -- Vertical Terminal

	end,
}
