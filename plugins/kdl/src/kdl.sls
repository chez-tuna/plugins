#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in KDL buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on kdl:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "KDL")
  (keymap keymap)
  (hook mode-hook))

;; nvim-treesitter pins the tag v2.0.0, which names this commit.
(languages:define-grammar kdl
  (git "https://github.com/tree-sitter-grammars/tree-sitter-kdl" "e8ff98a113e175b84b92ec2096820517c1e10a66"))

(languages:define-language "kdl"
  (mode mode)
  (file-names "kdl")
  (grammar kdl)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"\"\"" "\"\"\"" (escape #\\)) ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("{" "}"))
  (symbol-characters "-_.:"))
