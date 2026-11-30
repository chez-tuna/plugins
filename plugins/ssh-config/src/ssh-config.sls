#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in SSH configuration buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on ssh-config:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "SSH Config")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar ssh_config
  (git "https://github.com/tree-sitter-grammars/tree-sitter-ssh-config" "0c35b243392268f48fd096607da192d76c843398"))

(languages:define-language "ssh_config"
  (mode mode)
  (file-names ".ssh/config" "ssh_config" ".ssh/config.d/*.conf" "ssh_config.d/*.conf")
  (grammar ssh_config)
  (line-comments ("#"))
  (strings ("\"" "\"" line-bound))
  (symbol-characters "-_.*?%"))
