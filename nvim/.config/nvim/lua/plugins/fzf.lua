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
    },
    config = function()
      local fzf = require("fzf-lua")
      fzf.setup({
        "telescope",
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
