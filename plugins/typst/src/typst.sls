#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Typst buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on typst:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Typst")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar typst
  (git "https://github.com/uben0/tree-sitter-typst" "46cf4ded12ee974a70bf8457263b67ad7ee0379d"))

(languages:define-language "typst"
  (mode mode)
  (file-names "typ")
  (grammar typst)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_-"))
