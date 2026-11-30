#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in INI buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on ini:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "INI")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar ini
  (git "https://github.com/justinmk/tree-sitter-ini" "e4018b5176132b4f3c5d6e61cea383f42288d0f5"))

(languages:define-language "ini"
  (mode mode)
  (file-names "ini" "cfg" "desktop" ".editorconfig" "mimeapps.list" "hgrc" ".hgrc" ".aws/config" ".aws/credentials")
  (grammar ini)
  (line-comments ("#") (";"))
  (strings ("\"" "\"" line-bound))
  (brackets ("[" "]"))
  (symbol-characters "-_."))
