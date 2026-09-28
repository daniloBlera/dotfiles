-- quick text motions
vim.pack.add({ 'https://codeberg.org/andyg/leap.nvim' })

-- for a description of how the jumps work, check:
--    https://codeberg.org/andyg/leap.nvim#how-to-use-it-tl-dr

-- s{char1}<enter>
-- s{char1}{char2}<label-or-command>
vim.keymap.set({ 'n', 'x', 'o' }, 's', '<Plug>(leap)', { desc = 'Leap on current window' })
vim.keymap.set('n', 'S', '<Plug>(leap-from-window)', { desc = 'Leap on other windows' })

-- Visit (jump - operate - jump back)
vim.keymap.set({ 'n', 'x', 'o' }, 'gs', '<Plug>(leap-visit)', { desc = 'Leap and activate selection' })
vim.keymap.set({ 'x', 'o' }, 'ar', '<Plug>(leap-visit-text-object)')
vim.keymap.set({ 'x', 'o' }, 'ir', '<Plug>(leap-visit-inner-text-object)')
