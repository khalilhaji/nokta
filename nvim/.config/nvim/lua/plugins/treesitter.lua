return {
  {
    "nvim-treesitter/nvim-treesitter",
    branch = 'master',
    lazy = false,
    build = ":TSUpdate",
    opts = {
      ensure_installed = {
        "go",
      },
      auto_install = true,
      highlight = {
        enable = true,
      },
    },
    config = function(_, opts)
      require('nvim-treesitter.configs').setup(opts)
    end
  },
  {
    "romgrk/nvim-treesitter-context",
    opts = {
      enable=true
    },
  },
}
