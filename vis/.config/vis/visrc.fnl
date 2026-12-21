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

(fn imap [key cmd]
  "Shorthand for insert mode maps."
  (vis:map vis.modes.INSERT key cmd))

(fn vmap [key cmd]
  "Shorthand for visual mode maps."
  (vis:map vis.modes.VISUAL key cmd))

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
  (vis:command "set numberwidth 5")
  (vis:command "set showeof on")
  (vis:command "set shownewlines on")
  (vis:command "set showspaces on")
  (vis:command "set showtabs on")
  (vis:command "set tabwidth 4")

  ;; key bindings
  ;; check `:help "Key binding actions"`

  ;; left-shift vim-keys (`hjkl` -> `jkl;`) in normal and visual modes
  (let [modes [vis.modes.NORMAL vis.modes.VISUAL]]
     (each [_ mode (ipairs modes)]
        (vis:unmap mode "h")
        (vis:map mode "j" "<vis-motion-char-prev>")
        (vis:map mode "k" "<vis-motion-screenline-down>")
        (vis:map mode "l" "<vis-motion-screenline-up>")
        (vis:map mode ";" "<vis-motion-char-next>")))

  ;; vertical cursor movements respect visual line breaks
  (nmap "<Down>" "<vis-motion-screenline-down>")
  (nmap "<Up>" "<vis-motion-screenline-up>")
  (vmap "<Down>" "<vis-motion-screenline-down>")
  (vmap "<Up>" "<vis-motion-screenline-up>")

  ;; jump to the beginning of the first and last lines in the buffer
  (nmap "<M-,>" "<vis-motion-line-first>")
  (nmap "<M-.>" "<vis-motion-line-last>")

  ;; focus the next and previous window
  (nmap " n" "<vis-window-next>")
  (nmap " p" "<vis-window-prev>")

  ;; create new selections -- up and down remapped to k and l, respectively
  (vis:unmap vis.modes.NORMAL "<C-j>")
  (nmap "<C-k>" "<vis-selection-new-lines-below-last>")
  (nmap "<C-l>" "<vis-selection-new-lines-above-first>")

  ;; filetype-specific setings
  (set-filetype-config window {:haskell ["set tabwidth 2"]
                               :fennel ["set tabwidth 2"]
                               :lua ["set tabwidth 2"]
                               :go ["set expandtab off"]
                               :makefile ["set expandtab off"]})
  (set-filetype-syntax window {"python_history" "python"
                               "bash_history" "bash"
                               "zsh_history" "bash"}))

(vis.events.subscribe vis.events.WIN_OPEN window-setup)
