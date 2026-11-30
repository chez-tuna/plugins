#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Rust buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on rust:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Rust")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar rust
  (git "https://github.com/tree-sitter/tree-sitter-rust" "77a3747266f4d621d0757825e6b11edcbf991ca5"))

;; ' starts a lifetime as often as a character, so it is no string
;; delimiter.
(languages:define-language "rust"
  (mode mode)
  (file-names "rs")
  (grammar rust)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))
