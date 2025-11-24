return {
  {
    "ibhagwan/fzf-lua",
    dependencies = {
      "nvim-tree/nvim-web-devicons",
      "nvim-treesitter/nvim-treesitter",
    },
    keys = {
      { "<leader>fp", "<cmd>FzfLua git_files<cr>", desc = "git files" },
      { "<leader>ff", "<cmd>FzfLua files<cr>", desc = "all files" },
      { "<leader>fg", "<cmd>FzfLua live_grep<cr>", desc = "live grep" },
      { "<leader>fb", "<cmd>FzfLua buffers<cr>", desc = "buffers" },
      { "<leader>fo", "<cmd>FzfLua oldfiles<cr>", desc = "recent files" },
      { "<leader>fr", "<cmd>FzfLua lsp_references<cr>", desc = "symbol references" },
      { "<leader>fd", "<cmd>FzfLua diagnostics_workspace<cr>", desc = "file diagnostics" },
      { "<leader>/", "<cmd>FzfLua blines<cr>", desc = "search buffer" },
    },
    config = function()
      local fzf = require("fzf-lua")
      fzf.setup({
        winopts = {
          on_create = function()
            vim.keymap.set("t", "<C-r>", [[<C-\><C-N>pi]])
          end,
        },
        lsp = {
          formatter = "path.filename_first",
        },
      })
      fzf.register_ui_select()
    end
  }
}
