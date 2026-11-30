#!tuna
(import (languages) (modes) (prog) (indentation) (editing) (hooks) (keys) (options) (tables))

(tables:define-table keymap "Keys in Makefile buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on makefile:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Makefile")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar make
  (git "https://github.com/tree-sitter-grammars/tree-sitter-make" "70613f3d812cbabbd7f38d104d60a409c4008b43"))

(languages:define-language "makefile"
  (mode mode)
  (file-names "Makefile" "makefile" "GNUmakefile" "mk" "mak" "make")
  (interpreters "make" "gmake")
  (grammar make)
  (line-comments ("#"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" line-bound))
  (brackets ("(" ")") ("{" "}")))

;; A recipe line must start with a tab, which no rule of indentation
;; computes.
(define (indenter buffer start) #f)

(tables:set! indentation:indenters mode indenter)
(keys:bind! keymap "TAB" editing:insert-tab)
(hooks:add! mode-hook (lambda () (options:set-local! indentation:use-tabs? #t)))
