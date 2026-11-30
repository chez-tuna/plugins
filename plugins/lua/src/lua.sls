#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Lua buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on lua:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Lua")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar lua
  (git "https://github.com/tree-sitter-grammars/tree-sitter-lua" "10fe0054734eec83049514ea2e718b2a56acd0c9"))

(languages:define-language "lua"
  (mode mode)
  (file-names "lua" "rockspec")
  (interpreters "lua" "luajit")
  (grammar lua)
  (line-comments ("--"))
  (block-comments ("--[[" "]]"))
  (strings ("[[" "]]") ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))
