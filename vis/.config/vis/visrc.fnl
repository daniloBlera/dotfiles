;;; Configuration file for the `vis` editor
;; tested with vis v0.9
;;
;; (after installing fennel) to generate the lua config, run:
;;
;;      fennel --compile visrc.fnl > visrc.lua

;; load standard vis module, providing parts of the Lua API
(require :vis)

;;; Helpers
(fn nmap [key cmd]
  "Shorthand for normal mode maps."
  (vis:map vis.modes.NORMAL key cmd))

(fn vmap [key cmd]
  "Shorthand for visual mode maps."
  (vis:map vis.modes.VISUAL key cmd))

(fn imap [key cmd]
  "Shorthand for insert mode maps."
  (vis:map vis.modes.INSERT key cmd))

(fn set-filetype-config [window config]
  "Set filetype-specific settings."
  (let [commands (. config window.syntax)]
    (when (not= commands nil)
      (each [_ cmd (ipairs commands)]
        (vis:command cmd)))))

(fn set-filetype-syntax [window config]
  "Set the filetype syntax for specific file names."
  (let [syntax (. config window.file.name)]
    (when (not= syntax nil)
      (vis:command (string.format "set syntax %s" syntax)))))

;;; Global settings
(fn global-setup []
  (vis:command "set theme zenburn"))

(vis.events.subscribe vis.events.INIT global-setup)

;;; Settings on new windows
;; check `:help ":set command options"`
(fn window-setup [window]
  (vis:command "set autoindent on")
  (vis:command "set cursorline on")
  (vis:command "set expandtab on")
  (vis:command "set ignorecase on")
  (vis:command "set numbers on")
  (vis:command "set showeof on")
  (vis:command "set shownewlines on")
  (vis:command "set showspaces on")
  (vis:command "set showtabs on")
  (vis:command "set tabwidth 4")

  ;; key bindings
  ;; check `:help "Key binding actions"`

  ;; left-shift vim-keys (`hjkl` -> `jkl;`) in normal mode
  (vis:unmap vis.modes.NORMAL "h")
  (nmap "j" "<vis-motion-char-prev>")
  (nmap "k" "<vis-motion-screenline-down>")
  (nmap "l" "<vis-motion-screenline-up>")
  (nmap ";" "<vis-motion-char-next>")

  ;; visual-line up and down
  (nmap "<Down>" "<vis-motion-screenline-down>")
  (nmap "<Up>" "<vis-motion-screenline-up>")

  ;; jump to first and last lines in the buffer
  (nmap "<M-,>" "<vis-motion-line-first>")
  (nmap "<M-.>" "<vis-motion-line-last>")
  (nmap " n" "<vis-window-next>")
  (nmap " p" "<vis-window-prev>")

  ;; left-shift vim-keys in visual mode
  (vis:unmap vis.modes.VISUAL "h")
  (vmap "j" "<vis-motion-char-prev>")
  (vmap "k" "<vis-motion-screenline-down>")
  (vmap "l" "<vis-motion-screenline-up>")
  (vmap ";" "<vis-motion-char-next>")
  (set-filetype-config window {:haskell ["set tabwidth 2"]
                               :fennel ["set tabwidth 2"]
                               :lua ["set tabwidth 2"]
                               :go ["set expandtab off"]
                               :makefile ["set expandtab off"]})
  (set-filetype-syntax window {"python_history" "python"
                               "bash_history" "bash"
                               "zsh_history" "bash"}))

(vis.events.subscribe vis.events.WIN_OPEN window-setup)
