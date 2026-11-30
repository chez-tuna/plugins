#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in JavaScript buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on javascript:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "JavaScript")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar javascript
  (git "https://github.com/tree-sitter/tree-sitter-javascript" "58404d8cf191d69f2674a8fd507bd5776f46cb11"))

;; An apostrophe in JSX text, as in don't, follows a letter, where a
;; string never does.
(languages:define-language "javascript"
  (mode mode)
  (file-names "js" "mjs" "cjs" "jsx")
  (interpreters "node" "nodejs" "gjs")
  (grammar javascript)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) word-start line-bound) ("`" "`" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_$"))
