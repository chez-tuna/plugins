#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in gitattributes buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on gitattributes:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Gitattributes")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar gitattributes
  (git "https://github.com/tree-sitter-grammars/tree-sitter-gitattributes" "1b7af09d45b579f9f288453b95ad555f1f431645"))

(languages:define-language "gitattributes"
  (mode mode)
  (file-names ".gitattributes" ".git/info/attributes" "git/attributes")
  (grammar gitattributes)
  (line-comments ("#"))
  (strings ("\"" "\"" (escape #\\) line-bound))
  (brackets ("[" "]"))
  (symbol-characters "-_./*?!"))
