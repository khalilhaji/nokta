return {
  {
    "catppuccin/nvim",
    name = "catppuccin",
    priority = 1000,
    config = function()
      require('catppuccin').setup({
        transparent_background = true,
        auto_integrations = true,
        custom_highlights = function(colors)
          return {
            LineNr = { fg = colors.text },
            EndOfBuffer = { fg = colors.blue },
          }
        end
      })

      -- vim.o.background = "dark" -- or "light" for light mode
      vim.cmd([[colorscheme catppuccin]])
    end
  }
}
