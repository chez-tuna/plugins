#!tuna
(import (languages) (modes) (prog) (indentation) (hooks) (options) (tables))

(tables:define-table keymap "Keys in Go buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on go:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Go")
  (keymap keymap)
  (hook mode-hook))

(tables:define-table mod-keymap "Keys in go.mod buffers.")

(hooks:define-hook mod-mode-hook "Called in each buffer that turns on go:mod-mode.")

(modes:define-major-mode mod-mode
  (parent prog:mode)
  (lighter "Go Mod")
  (keymap mod-keymap)
  (hook mod-mode-hook))

(tables:define-table work-keymap "Keys in go.work buffers.")

(hooks:define-hook work-mode-hook "Called in each buffer that turns on go:work-mode.")

(modes:define-major-mode work-mode
  (parent prog:mode)
  (lighter "Go Work")
  (keymap work-keymap)
  (hook work-mode-hook))

(languages:define-grammar go
  (git "https://github.com/tree-sitter/tree-sitter-go" "2346a3ab1bb3857b48b29d779a1ef9799a248cd7"))

(languages:define-grammar gomod
  (git "https://github.com/camdencheek/tree-sitter-go-mod" "2e886870578eeba1927a2dc4bd2e2b3f598c5f9a"))

(languages:define-grammar gowork
  (git "https://github.com/omertuc/tree-sitter-go-work" "949a8a470559543857a62102c84700d291fc984c"))

(languages:define-language "go"
  (mode mode)
  (file-names "go")
  (grammar go)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) line-bound) ("`" "`"))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))

(languages:define-language "go.mod"
  (mode mod-mode)
  (file-names "go.mod")
  (grammar gomod)
  (line-comments ("//"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("`" "`"))
  (brackets ("(" ")"))
  (symbol-characters "_-./"))

(languages:define-language "go.work"
  (mode work-mode)
  (file-names "go.work")
  (grammar gowork)
  (line-comments ("//"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("`" "`"))
  (brackets ("(" ")"))
  (symbol-characters "_-./"))

;; gofmt indents with tabs, and go.mod and go.work files are written by
;; the go command the same way.
(define (%use-tabs) (options:set-local! indentation:use-tabs? #t))

(hooks:add! mode-hook %use-tabs)
(hooks:add! mod-mode-hook %use-tabs)
(hooks:add! work-mode-hook %use-tabs)
