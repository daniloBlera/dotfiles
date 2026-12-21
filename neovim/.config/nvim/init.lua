-- Neovim's configuration file
-- written in lua

-- GENERAL OPTIONS
-- state and history
vim.o.undofile = false            -- do not create undo files
vim.o.shadafile = 'NONE'          -- disable reading or writing shada files

-- tabs and indentation
vim.o.tabstop = 8                 -- number of spaces a TAB counts for
vim.o.shiftwidth = 4              -- number of spaces to use for each step of (auto)indent.
vim.o.softtabstop = 4             -- number of spaces a TAB counts on edit operations
vim.o.expandtab = true            -- pressing tab inserts spaces
vim.o.shiftround = true           -- round indent to a multiple of 'shiftwidth'
vim.o.autoindent = true           -- copy the indent of the current line

-- line breaks and wrapping
vim.o.linebreak = true            -- wrap lines at breakat instead of exactly max column
vim.o.wrap = true                 -- enable visual line wrapping
vim.o.textwidth = 90              -- for "ninety-ish" columns hard wrapping
vim.o.colorcolumn = '90'          -- set an indicator at the wrapping column
vim.opt.formatoptions = {         -- disable automatic line breaking on
  t = false,                      -- text
  c = false,                      -- comments
}

-- search
vim.o.ignorecase = true           -- enable case-insensitive search
vim.o.smartcase = true            -- ... unless the pattern includes uppercase characters

-- visual and behaviour
vim.o.virtualedit = 'onemore'     -- allow the cursor to move past the end of the line
vim.o.clipboard = 'unnamedplus'   -- use system's clipboard for all selection operations
vim.o.splitbelow = true           -- new window splits will be placed below
vim.o.number = true               -- enable line numbering
vim.o.scrolloff = 10              -- minimum lines above and below the cursor
vim.o.sidescrolloff = 5           -- minimum columns to the left and right of the cursor
vim.o.showcmd = true              -- show partial commands on the status line
vim.o.list = true                 -- display special chars (spaces, tabs, newlines, etc)
vim.o.wrapscan = false            -- disable wrap around search
vim.o.cursorline = true           -- highlight the cursor's line
vim.o.cursorcolumn = false        -- highlight the cursor's column
vim.o.foldenable = false          -- folds start open
vim.o.foldmethod = 'marker'       -- enable folding regions between {{{ and }}} markers
vim.o.winborder = 'single'        -- single line border around floating windows 
vim.opt.whichwrap = 'b,s,<,>,[,]' -- movements allowed to jump to next/previous line

-- simple check for "fancy" (truecolor) terminals
local function usingFancyTerm()
  local term = os.getenv('TERM')
  return term and (
    term:match('256color')
    or term:match('st') 
    or term:match('alacritty')
    or term:match('foot')
    or term:match('truecolor') 
    or term:match('xterm') 
  )
end

-- setting colors and list mode chars based on truecolor and unicode support
if usingFancyTerm() then
  -- fancier chars and colors
  vim.o.termguicolors = true
  vim.cmd('set t_Co=256')
  vim.o.showbreak = '↳ '

  vim.opt.listchars = {
    eol = '¬',
    tab = '‹-',
    space = '•',
    multispace = '•••+',
    leadmultispace = '│•••',
    trail = '•',
    extends = '⟩',
    precedes = '⟨',
    nbsp = '^',
  }
else
  -- simpler chars and colours
  vim.o.termguicolors = false
  vim.cmd('set t_Co=8')
  vim.o.showbreak ='> '

  vim.opt.listchars = {
    eol = '$',
    tab = '-->',
    space = '.',
    multispace = '---+',
    leadmultispace = '|---',
    trail = '-',
    extends = '>',
    precedes = '<',
    nbsp = '^',
  }
end

-- KEYBINDINGS
-- use `<space>` as leader
vim.g.mapleader = ' '

-- Helpers
-- key mapping
local function map(mode, key, command, description)
  vim.keymap.set(mode, key, command, { desc = description })
end

local function nmap(key, command, description)
  map('n', key, command, description)
end

local function imap(key, command, description)
  map('i', key, command, description)
end

local function vmap(key, command, description)
  map('v', key, command, description)
end

-- disable moving to the next char when pressing `space`
nmap('<space>', '<nop>')

-- unbinding function keys
nmap('<F1>', '<nop>')
imap('<F1>', '<nop>')
imap('<F2>', '<nop>')
imap('<F3>', '<nop>')
imap('<F4>', '<nop>')
imap('<F5>', '<nop>')
imap('<F6>', '<nop>')
imap('<F7>', '<nop>')
imap('<F8>', '<nop>')
imap('<F9>', '<nop>')
imap('<F10>', '<nop>')
imap('<F11>', '<nop>')
imap('<F12>', '<nop>')

-- stop the cursor moving back one character when exiting insert mode
-- imap('<esc>', '<C-O>:stopinsert<cr>')

nmap('<esc>', '<cmd>nohlsearch<cr>', 'Clear search highlight')
nmap('<leader>l', 'vg_', 'Select from cursor to the end of the line') 
nmap('<leader>L', '^vg_', 'Select whole visible line')
nmap('yY', '^vg_y', 'Copy visible line')

-- tab commands
nmap('<leader>tn', '<cmd>tabnext<cr>', 'Next tab' )
nmap('<leader>tp', '<cmd>tabprevious<cr>', 'Previous tab' )
nmap('<leader>tc', '<cmd>tabnew<cr>', 'Create new tab' )
nmap('<leader>td', '<cmd>tabclose<cr>', 'Close current tab' )

-- buffer commands
nmap('<leader>bn', '<cmd>bnext<cr>', 'Open next buffer' )
nmap('<leader>bp', '<cmd>bprev<cr>', 'Open previous buffer' )
nmap('<leader>bi', '<cmd>buffers<cr>:buffer<space>', 'Select buffer' )
nmap('<leader>bd', '<cmd>bdelete<cr>', 'Close current buffer' )
nmap('<leader>bD', '<cmd>bdelete!<cr>', 'Close current buffer (force)' )
nmap('<leader>bs', '<cmd>w<cr>', 'Save buffer contents' )
nmap('<leader>bx', '<cmd>x<cr>', 'Save buffer contents and close it' )

-- window/split commands
nmap('<c-left>', '<cmd>wincmd h<cr>')
nmap('<c-down>', '<cmd>wincmd j<cr>')
nmap('<c-up>', '<cmd>wincmd k<cr>')
nmap('<c-right>', '<cmd>wincmd l<cr>')
nmap('<leader>w<left>', '<cmd>wincmd h<cr>', 'Move to left split' )
nmap('<leader>w<down>', '<cmd>wincmd j<cr>', 'Move to split below' )
nmap('<leader>w<up>', '<cmd>wincmd k<cr>', 'Move to split above' )
nmap('<leader>w<right>', '<cmd>wincmd l<cr>', 'Move to right split' )
nmap('<leader>w/', ':vsplit<space>', 'New split to the right' )
nmap('<leader>w-', ':split<space>', 'New split below' )
nmap('<leader>wd', '<cmd>close<cr>', 'Close window' )
nmap('<leader>wD', '<cmd>close!<cr>', 'Close window (force)' )
nmap('<leader>wq', '<cmd>qa<cr>', 'Quit' )
nmap('<leader>wQ', '<cmd>qa!<cr>', 'Quit (force)' )

-- center the screen on the cursor after a jump
nmap('G', 'Gzz')
nmap('n', 'nzz')
nmap('N', 'Nzz')

-- cursor moves through soft-wrapped lines
nmap('j', 'gj')
nmap('k', 'gk')
nmap('<down>', 'g<down>')
nmap('<up>', 'g<up>')

-- toggle visuals
nmap('<leader>vl', '<cmd>set list!<cr>', 'Toggle list mode' )
nmap('<leader>vw', '<cmd>set wrap!<cr>', 'Toggle soft line wrap' )
nmap('<leader>vh', '<cmd>set cursorline!<cr>', 'Toggle cursor line highlight' )

-- FILETYPE AND LANGUAGE SETTINGS
-- configure tab width in spaces
vim.api.nvim_create_autocmd('FileType', {
  pattern = { 'lua', 'markdown', 'org', 'haskell', 'xml', 'yaml' },
  callback = function()
    vim.o.tabstop = 2
    vim.o.softtabstop = 2
    vim.o.shiftwidth = 2
  end,
})

-- setting syntax for specific files
local bufmodes = { 'BufEnter', 'BufRead', 'BufNewFile' }

-- fennel
vim.api.nvim_create_autocmd(bufmodes, {
  pattern = { '*.fnl' },
  callback = function()
    vim.cmd('set syntax=lisp')
  end
})

-- history files
vim.api.nvim_create_autocmd(bufmodes, {
  pattern = { '.python_history', 'python_history' },
  callback = function()
    vim.cmd('set syntax=python')
  end
})

vim.api.nvim_create_autocmd(bufmodes, {
  pattern = { '.bash_history', 'bash_history' },
  callback = function()
    vim.cmd('set syntax=bash')
  end
})

vim.api.nvim_create_autocmd(bufmodes, {
  pattern = { '.sly-mrepl-history' },
  callback = function()
    vim.cmd('set syntax=lisp')
  end
})

-- prevent the ~2sec delay when opening a python file
if vim.fn.executable('python3') > 0 then
  vim.g.python3_host_prog = vim.fn.system('type python')
end
