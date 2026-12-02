(source tuna (git "https://github.com/jaybonthius/tuna"))
(import (tuna) (tables))

;;; Core
(use-plugin jobs)
(use-plugin document)
(use-plugin commands)
(use-plugin buffers)
(use-plugin web)
(use-plugin keys)
(use-plugin faces)
(use-plugin views)
(use-plugin modes)
(use-plugin processes)
(use-plugin files)

;;; Display
(use-plugin design-tokens)
(use-plugin modus)
(use-plugin ui)
(use-plugin layout)
(use-plugin layout-split)
(use-plugin layout-tabs)
(use-plugin layout-scroll)
(use-plugin layout-float)
(use-plugin echo-area)
(use-plugin status-line)
(use-plugin repeat)
(use-plugin transient)
(use-plugin browse-url)

;;; Editing
(use-plugin kill-ring)
(use-plugin undo)
(use-plugin undo-log)
(use-plugin syntax)
(use-plugin indentation)
(use-plugin jump-history)
(use-plugin editing)
(use-plugin clipboard)
(use-plugin scratch)
(use-plugin command-line)

;;; Completion
(use-plugin minibuffer)
(use-plugin completion)
(use-plugin completion-list)
(use-plugin completion-popup)
(use-plugin completion-annotations)
(use-plugin file-picker)
(use-plugin buffer-picker)
(use-plugin command-picker)
(use-plugin dabbrev)
(use-plugin actions)

;;; Search
(use-plugin isearch)
(use-plugin replace)
(use-plugin occur)
(use-plugin line-picker)
(use-plugin grep)

;;; Navigation
(use-plugin recent-views)
(use-plugin flash)
(use-plugin outline-picker)
(use-plugin outline-list)
(use-plugin breadcrumb
  (config
    (tables:set! status-line:segments breadcrumb:path (status-line:left 40))))

;;; Files
(use-plugin auto-mode)
(use-plugin auto-revert)
(use-plugin save-place)
(use-plugin persist-text-scale)
(use-plugin editorconfig)
(use-plugin dired)

;;; Keyboard
(use-plugin keyboard)
(use-plugin keyboard-us)

;;; Processes
(use-plugin ansi-colors)
(use-plugin runs)
(use-plugin shell-commands)
(use-plugin terminal)
(use-plugin project-commands)
(use-plugin server)
(use-plugin proced)

;;; Programming
(use-plugin prog)
(use-plugin treesit)
(use-plugin show-paren)
(use-plugin electric-pair)
(use-plugin strict-balance)
(use-plugin rainbow-delimiters)

;;; Languages
(use-plugin treesit-install)
(use-plugin c)
(use-plugin clojure)
(use-plugin cpp)
(use-plugin css)
(use-plugin dockerfile)
(use-plugin dotenv)
(use-plugin gitattributes)
(use-plugin gitignore)
(use-plugin go)
(use-plugin hcl)
(use-plugin html)
(use-plugin ini)
(use-plugin javascript)
(use-plugin json-language)
(use-plugin kdl)
(use-plugin lua)
(use-plugin makefile)
(use-plugin markdown)
(use-plugin nix)
(use-plugin python)
(use-plugin rust)
(use-plugin sql)
(use-plugin ssh-config)
(use-plugin templ)
(use-plugin toml)
(use-plugin typescript)
(use-plugin typst)
(use-plugin xml)
(use-plugin yaml)

;;; Scheme
(use-plugin chez-scheme)
(use-plugin chez-scheme-completion)
(use-plugin eval)

;;; Help
(use-plugin lossage)
(use-plugin help)
(use-plugin which-key)
(use-plugin exit-errors)
(use-plugin plugin-commands)

;;; Code tools
(use-plugin docs-at-point)
(use-plugin docs-at-point-display)
(use-plugin diagnostics)
(use-plugin diagnostics-list)
(use-plugin diagnostic-picker)
(use-plugin xref)
(use-plugin xref-picker)
(use-plugin lsp)

;;; Git
(use-plugin git-status)
(use-plugin git-commit)
(use-plugin git-remotes)
(use-plugin git-blame)
(use-plugin git-dired)
(use-plugin git-sequence)
(use-plugin git-stash)
(use-plugin git-tags)
(use-plugin git-notes)
(use-plugin git-patches)
(use-plugin difftastic)
(use-plugin askpass)

;;; Chats
(use-plugin pi)
(use-plugin chat)
(use-plugin pi-chat)
(use-plugin pi-picker)
(use-plugin chat-picker)
(use-plugin pi-menu)
(use-plugin acp)
(use-plugin acp-chat)
(use-plugin acp-picker)
(use-plugin acp-menu)

;;; Voice
(use-plugin voice)
(use-plugin voice-dictation)
