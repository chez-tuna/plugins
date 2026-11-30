#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in gitignore buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on gitignore:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Gitignore")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar gitignore
  (git "https://github.com/shunsambongi/tree-sitter-gitignore" "f4685bf11ac466dd278449bcfe5fd014e94aa504"))

(languages:define-language "gitignore"
  (mode mode)
  (file-names ".gitignore" ".git/info/exclude" "git/ignore")
  (grammar gitignore)
  (line-comments ("#"))
  (brackets ("[" "]"))
  (symbol-characters "-_./*?!"))
