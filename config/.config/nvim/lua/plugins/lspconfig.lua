return {
  "neovim/nvim-lspconfig",
  event = { "BufReadPre", "BufNewFile" },

  config = function()
    -- keymaps applied to every LSP client on attach
    vim.api.nvim_create_autocmd("LspAttach", {
      callback = function(ev)
        local map = function(mode, lhs, rhs)
          -- nowait: don't pause gr for the built-in grr, grn, gra, ...
          vim.keymap.set(mode, lhs, rhs, { buffer = ev.buf, nowait = true })
        end
        map("n", "gd", vim.lsp.buf.definition)
        map("n", "gr", vim.lsp.buf.references)
        map("n", "K", vim.lsp.buf.hover)
        map("i", "<C-k>", vim.lsp.buf.signature_help)

        local client = vim.lsp.get_client_by_id(ev.data.client_id)
        if client and client.name == "tinymist" then
          vim.api.nvim_buf_call(ev.buf, require("core.typst").pin_main)
        end
      end,
    })

    -- global defaults shared by all servers
    vim.lsp.config("*", {
      capabilities = require("cmp_nvim_lsp").default_capabilities(),
    })

    -- nvim-lspconfig supplies cmd, filetypes and root markers; only overrides here
    vim.lsp.config("pyright", {
      -- nearest directory with any of these, so a bare .venv also counts as a project
      root_markers = {
        { "pyrightconfig.json", "pyproject.toml", ".venv", "setup.py", "setup.cfg", "requirements.txt", "Pipfile" },
        ".git",
      },
      -- With pull diagnostics, nvim can cancel the first request while pyright
      -- loads the project; pyright then only replies "unchanged" and errors
      -- never show. Pushed diagnostics don't have that race.
      init_options = { disablePullDiagnostics = true },
      before_init = function(_, config)
        local python = require("core.python")
        local dir = config.root_dir or vim.fn.getcwd()
        config.settings.python.pythonPath = python.python(dir) or python.uv_find(dir)
      end,
    })

    -- linting and quick fixes; formatting goes through conform
    vim.lsp.config("ruff", {
      cmd = function(dispatchers, config)
        return vim.lsp.rpc.start({ require("core.python").ruff(config.root_dir), "server" }, dispatchers)
      end,
      root_markers = { { "pyproject.toml", "ruff.toml", ".ruff.toml", ".venv" }, ".git" },
      on_attach = function(client)
        client.server_capabilities.hoverProvider = false -- leave K to pyright
      end,
    })

    vim.lsp.config("lua_ls", {
      settings = {
        Lua = {
          diagnostics = {
            globals = { "vim" },
          },
        },
      },
    })

    vim.lsp.enable({ "pyright", "ruff", "yamlls", "lua_ls", "tinymist" })
  end,
}
