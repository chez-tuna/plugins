#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Nix buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on nix:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Nix")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar nix
  (git "https://github.com/nix-community/tree-sitter-nix" "64d4f7827dc1a8c7c88108ffdb47b961a729df05"))

(languages:define-language "nix"
  (mode mode)
  (file-names "nix")
  (grammar nix)
  (line-comments ("#"))
  (block-comments ("/*" "*/"))
  (strings ("''" "''") ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_-'"))
