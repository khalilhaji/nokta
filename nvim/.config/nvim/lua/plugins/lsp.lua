return {
  {
    "mason-org/mason.nvim",
    opts = {}
  },
  {
    "mason-org/mason-lspconfig.nvim",
    dependencies = {
      "mason-org/mason.nvim",
      "neovim/nvim-lspconfig",
    },
    opts = {
      ensure_installed = {
        "lua_ls",
        "gopls",
      },
      automatic_installation = true,
    },
    config = function(_, opts)
      vim.cmd[[set completeopt+=menuone,noinsert,popup,fuzzy]]
      vim.lsp.config("*", {
        on_attach = function(client, bufnr)
          if client:supports_method("textDocument/completion") then
            vim.keymap.set('i', '<CR>', function()
              if vim.fn.pumvisible() == 1 then
                return '<C-y>'
              else
                return '<CR>'
              end
            end, { expr = true })

            vim.keymap.set('i', '<M-Space>', vim.lsp.completion.get)
            vim.lsp.completion.enable(true, client.id, bufnr, { autotrigger = true })
          end
        end,
      })
      require("mason-lspconfig").setup(opts)
    end
  },
}
