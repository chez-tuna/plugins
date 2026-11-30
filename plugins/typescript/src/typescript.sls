#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in TypeScript buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on typescript:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "TypeScript")
  (keymap keymap)
  (hook mode-hook))

(tables:define-table tsx-keymap "Keys in TSX buffers.")

(hooks:define-hook tsx-mode-hook "Called in each buffer that turns on typescript:tsx-mode.")

(modes:define-major-mode tsx-mode
  (parent mode)
  (lighter "TSX")
  (keymap tsx-keymap)
  (hook tsx-mode-hook))

(languages:define-grammar typescript
  (git "https://github.com/tree-sitter/tree-sitter-typescript" "75b3874edb2dc714fb1fd77a32013d0f8699989f" "typescript"))

(languages:define-grammar tsx
  (git "https://github.com/tree-sitter/tree-sitter-typescript" "75b3874edb2dc714fb1fd77a32013d0f8699989f" "tsx"))

;; An apostrophe in TSX text, as in don't, follows a letter, where a
;; string never does.
(languages:define-language "typescript"
  (mode mode)
  (file-names "ts" "mts" "cts")
  (interpreters "deno" "bun" "ts-node")
  (grammar typescript)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) word-start line-bound) ("`" "`" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_$"))

(languages:define-language "typescriptreact"
  (mode tsx-mode)
  (file-names "tsx")
  (grammar tsx)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) word-start line-bound) ("`" "`" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_$"))
