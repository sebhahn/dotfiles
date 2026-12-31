return {
  "stevearc/conform.nvim",
  event = { "BufReadPre", "BufNewFile" },
  config = function()
    local conform = require("conform")
    local function ruff()
      return require("core.python").ruff()
    end

    conform.setup({
      formatters_by_ft = {
        javascript = { "prettier" },
        typescript = { "prettier" },
        javascriptreact = { "prettier" },
        typescriptreact = { "prettier" },
        svelte = { "prettier" },
        css = { "prettier" },
        html = { "prettier" },
        json = { "prettier" },
        yaml = { "prettier" },
        markdown = { "prettier" },
        graphql = { "prettier" },
        liquid = { "prettier" },
        lua = { "stylua" },
        python = { "ruff_organize_imports", "ruff_format" },
      },
      formatters = {
        ruff_format = { command = ruff },
        ruff_organize_imports = { command = ruff },
      },
      -- toggled with <leader>Tf
      format_on_save = function()
        if vim.g.disable_autoformat then
          return
        end
        return { lsp_format = "fallback", timeout_ms = 1000 }
      end,
    })

    local keymap = vim.keymap -- for conciseness

    keymap.set({ "n", "v" }, "<leader>lp", function()
      conform.format({
        lsp_format = "fallback",
        async = false,
        timeout_ms = 1000,
      })
    end, { desc = "Format code" })
  end,
}
