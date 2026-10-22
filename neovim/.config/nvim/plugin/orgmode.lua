-- an org mode implementation for neovim
vim.pack.add({ 'https://github.com/nvim-orgmode/orgmode' })

-- Setup orgmode
require('orgmode').setup({
  org_agenda_files = '~/Documents/orgfiles/**/*',
  org_default_notes_file = '~/Documents/orgfiles/refile.org',
})

-- Experimental LSP support
vim.lsp.enable('org')
