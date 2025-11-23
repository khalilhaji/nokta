return {
  {
    "rcarriga/nvim-notify",
    priority = 1000,
    opts = {
      background_colour = "#000000"
    },
  },
  {
    "folke/noice.nvim",
    event = "VeryLazy",
    opts = {
    },
    dependencies = {
      "MunifTanjim/nui.nvim",
      "rcarriga/nvim-notify",
    }
  },
}
