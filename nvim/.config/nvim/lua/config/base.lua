vim.g.mapleader = ","
vim.keymap.set('i', 'jk', '<Esc>')
vim.o.ic = true
vim.o.hls = true

-- KEYMAP:
-- Clear highlighting
vim.keymap.set("n", "<leader><Space>", ":nohls<cr>", { silent = true })

-- Open config
vim.keymap.set("n", "<leader>cc", ":e ~/.config/nvim/init.lua<cr>", { silent = true })
vim.keymap.set("n", "<leader>sc", ":source ~/.config/nvim/init.lua<cr>", { silent = true })
vim.keymap.set('n', '<leader>e', ':Ex<cr>')

vim.keymap.set('n', '<leader>n', ':bnext<cr>')
vim.keymap.set('n', '<leader>p', ':bprev<cr>')

-- LINE NUMBERS:
-- Hybrid line numbering
vim.o.number = true
local numbertogglegroup = vim.api.nvim_create_augroup("numbertoggle", {})
vim.api.nvim_create_autocmd({"BufEnter", "FocusGained", "InsertLeave"},
	{
		pattern = '*.*',
        callback = function()
            vim.wo.relativenumber = true
        end,
        group = numbertogglegroup
})

vim.api.nvim_create_autocmd({"BufLeave", "FocusLost", "InsertEnter"},
	{
	pattern = '*.*',
        callback = function()
            vim.wo.relativenumber = false
        end,
	group = numbertogglegroup
})

-- SPACING:
vim.o.expandtab = true
vim.o.tabstop = 2
vim.o.shiftwidth = 2
vim.o.softtabstop = 2

-- MISC:
vim.opt.guicursor = "n-v-ve-c-sm:block,i-ci-ve:ver25,r-cr-o:hor20"

vim.opt.clipboard = "unnamedplus"
