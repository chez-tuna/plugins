#!tuna
(import (languages) (modes) (prog) (indentation) (hooks) (options) (tables))

(tables:define-table keymap "Keys in templ buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on templ:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Templ")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar templ
  (git "https://github.com/vrischmann/tree-sitter-templ" "a9f01903f715432c289065fd608806f53523ec3e"))

;; An apostrophe in a component's text, as in don't, follows a letter,
;; where a Go rune's never does.
(languages:define-language "templ"
  (mode mode)
  (file-names "templ")
  (grammar templ)
  (line-comments ("//"))
  (block-comments ("/*" "*/") ("<!--" "-->"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) word-start line-bound) ("`" "`"))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))

;; templ fmt indents with tabs, as gofmt does the Go it holds.
(hooks:add! mode-hook (lambda () (options:set-local! indentation:use-tabs? #t)))
