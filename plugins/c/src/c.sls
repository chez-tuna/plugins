#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in C buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on c:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "C")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar c
  (git "https://github.com/tree-sitter-grammars/tree-sitter-c" "f3202ac4f1041e0b0a2b908147d5dd0e951da7b1"))

(languages:define-language "c"
  (mode mode)
  (file-names "c" "h")
  (grammar c)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))
