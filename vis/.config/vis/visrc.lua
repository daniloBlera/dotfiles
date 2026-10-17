-- Configuration file for the `vis` editor

-- load standard vis module, providing parts of the Lua API
require('vis')

vis.events.subscribe(vis.events.INIT, function()
    -- Your global configuration options
end)

vis.events.subscribe(vis.events.WIN_OPEN, function(win) -- luacheck: no unused args
    vis:command('set autoindent on')
    vis:command('set cursorline on')
    vis:command('set expandtab on')
    vis:command('set ignorecase on')
    vis:command('set numbers on')
    vis:command('set showeof on')
    vis:command('set shownewlines on')
    vis:command('set showspaces on')
    vis:command('set showtabs on')
    vis:command('set tabwidth 4')
end)
